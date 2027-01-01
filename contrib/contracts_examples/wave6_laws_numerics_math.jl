# This file is a part of Julia. License is MIT: https://julialang.org/license

# Wave 6D Formalization: Multi-Function Mathematical, Arithmetic, Promotion,
# Parse/Print Roundtrip & Special-Math Relational Laws in `Base`
#
# Expresses multi-function laws as plain named Julia helper functions + out-of-line
# `@contract` / `@axiom` specifications (`Base.Experimental.Contracts`), combining:
#   - Domain 1: Division, Remainder, Rounding & Number-Theory Identities
#               (`div`/`rem`/`divrem`/`fld`/`mod`/`fldmod`/`fld1`/`mod1`/`fldmod1`,
#                `gcd`/`lcm`/`gcdx`, `Base.Checked`, `powermod`/`invmod`/`isqrt`/
#                `binomial`/`factorial`/`prevpow`/`nextpow`/bit operations)
#   - Domain 2: Representation, Conversion, Promotion & Parse/Print Roundtrip Laws
#               (`digits`/`evalpoly`/`ndigits`, `parse`/`tryparse`/`string`,
#                `ldexp`/`frexp`/`significand`/`exponent`, `nextfloat`/`prevfloat`,
#                `promote_type`, `round(...; digits, sigdigits, base)`,
#                `isequal`/`==`/`<`/`isless`/`cmp`/`hash`)
#   - Domain 3: Special Math Inverse, Consistency & Parity Laws
#               (`sincos`/`sincospi`/`sincosd`, odd/even parity, degree trig,
#                `exp`/`log`/`expm1`/`log1p`/`exp2`/`log2`/`exp10`/`log10`,
#                hyperbolic inverses, `hypot`, `fma`/`muladd`, `cbrt`/`sqrt`,
#                `mod2pi`/`rem2pi`, Complex Schwarz reflection)
#   - Domain 4: Stage 1 Static Verification of Multi-Function Integer/Range/Index
#               & Disjoint-Buffer Relational Contracts (`verify`, `@modifies`,
#               `Contracts.disjoint`, `@old`, `ContractsPass` dual-CI handoff)
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave6_laws_numerics_math.jl

using Test
using InteractiveUtils: @activate

include(joinpath(@__DIR__, "..", "..", "Compiler", "test", "setup_Compiler.jl"))

if !isdefined(Base.Experimental, :Contracts)
    Base.include(Base.Experimental, joinpath(@__DIR__, "..", "..", "base", "contracts.jl"))
end
using Base.Experimental.Contracts
using .Compiler.ContractsPass

const CHECK_BOUNDS_YES = Base.JLOptions().check_bounds == 1

function invoked_targets(ir::Compiler.IRCode)
    out = Tuple{Symbol, Any}[]
    for i in 1:length(ir.stmts)
        st = ir.stmts.stmt[i]
        if Meta.isexpr(st, :invoke) && !isempty(st.args) && st.args[1] isa Core.CodeInstance
            ci = st.args[1]::Core.CodeInstance
            mi = Compiler.get_ci_mi(ci)
            if mi.def isa Method
                push!(out, (mi.def.name, ci.owner))
            end
        end
    end
    return out
end

function count_statuses(rep)
    proved  = count(o -> o.status === :proved, rep.obligations)
    needs   = count(o -> o.status === :needs_precondition, rep.obligations)
    failed  = count(o -> o.status === :failed, rep.obligations)
    skipped = count(o -> o.status === :skipped, rep.obligations)
    return (; total=length(rep.obligations), proved, needs, failed, skipped)
end

same_val(a::AbstractFloat, b::AbstractFloat) =
    typeof(a) === typeof(b) && isequal(a, b) && (isnan(a) || signbit(a) == signbit(b))
same_val(a::Complex, b::Complex) = same_val(real(a), real(b)) && same_val(imag(a), imag(b))
same_val(a, b) = typeof(a) === typeof(b) && isequal(a, b)
same_tup(a::Tuple, b::Tuple) = length(a) == length(b) && all(same_val(x, y) for (x, y) in zip(a, b))

# ============================================================================
# Part 1: Division, Remainder, Rounding & Number-Theory Laws (Plain Helpers + @contract)
# ============================================================================

function law_euclidean_div_rem(x::Integer, y::Integer, r::RoundingMode)
    q = div(x, y, r)
    rm = rem(x, y, r)
    return BigInt(x) == BigInt(y) * BigInt(q) + BigInt(rm)
end
@contract law_euclidean_div_rem(x::Integer, y::Integer, r::RoundingMode) begin
    @requires y != 0
    @ensures ok -> ok
end

function law_euclidean_div_rem_rat(x::Rational, y::Rational, r::RoundingMode)
    q = div(x, y, r)
    rm = rem(x, y, r)
    bx = Rational{BigInt}(numerator(x), denominator(x))
    by = Rational{BigInt}(numerator(y), denominator(y))
    brm = Rational{BigInt}(numerator(rm), denominator(rm))
    return bx == by * BigInt(q) + brm
end
@contract law_euclidean_div_rem_rat(x::Rational, y::Rational, r::RoundingMode) begin
    @requires y != 0
    @ensures ok -> ok
end

function law_rational_gcd_lcm(a::Rational{T}, b::Rational{T}) where {T<:Integer}
    g = gcd(a, b)
    l = lcm(a, b)
    return same_val(g, gcd(b, a)) && same_val(l, lcm(b, a)) && g >= 0 && l >= 0 && (g * l == abs(a * b))
end
@contract law_rational_gcd_lcm(a::Rational{T}, b::Rational{T}) where {T<:Integer} begin
    @requires isfinite(a) && isfinite(b)
    @ensures ok -> ok
end

function law_divrem_matches_pair(x, y, r::RoundingMode)
    return same_tup(divrem(x, y, r), (div(x, y, r), rem(x, y, r)))
end
@contract law_divrem_matches_pair(x::Any, y::Any, r::RoundingMode) begin
    @requires y != 0
    @ensures ok -> ok
end

function law_fldmod_matches_pair(x, y)
    return same_tup(fldmod(x, y), (fld(x, y), mod(x, y)))
end
@contract law_fldmod_matches_pair(x::Any, y::Any) begin
    @requires y != 0
    @ensures ok -> ok
end

function law_fldmod1_matches_pair(x, y)
    return same_tup(fldmod1(x, y), (fld1(x, y), mod1(x, y)))
end
@contract law_fldmod1_matches_pair(x::Any, y::Any) begin
    @requires y != 0
    @ensures ok -> ok
end

function law_gcd_comm_nonneg(a::Integer, b::Integer)
    g1 = gcd(a, b)
    g2 = gcd(b, a)
    return same_val(g1, g2) && g1 >= 0 && BigInt(g1) == gcd(BigInt(a), BigInt(b))
end
@contract law_gcd_comm_nonneg(a::Integer, b::Integer) begin
    @ensures ok -> ok
end

function law_gcdx_bezout(a::Signed, b::Signed)
    d, u, v = gcdx(a, b)
    return d == gcd(a, b) && BigInt(d) == BigInt(a) * BigInt(u) + BigInt(b) * BigInt(v)
end
@contract law_gcdx_bezout(a::Signed, b::Signed) begin
    @ensures ok -> ok
end

function law_gcd_lcm_product(a::Integer, b::Integer)
    g = gcd(a, b)
    l = lcm(a, b)
    return BigInt(g) * BigInt(l) == abs(BigInt(a) * BigInt(b))
end
@contract law_gcd_lcm_product(a::Integer, b::Integer) begin
    @ensures ok -> ok
end

# (Gaussian integers do not define Base.gcd/gcdx; Rational{T} gcd/lcm is formalized above)

function law_checked_binary_vs_bigint(cf, bf, x::T, y::T) where {T<:Base.BitInteger}
    exact = bf(BigInt(x), BigInt(y))
    fits = typemin(T) <= exact <= typemax(T)
    try
        r = cf(x, y)
        return fits && r isa T && BigInt(r) == exact
    catch e
        return !fits && (e isa OverflowError || e isa DivideError)
    end
end
@contract law_checked_binary_vs_bigint(cf::Any, bf::Any, x::T, y::T) where {T<:Base.BitInteger} begin
    @ensures ok -> ok
end

function law_checked_unary_vs_bigint(cf, bf, x::T) where {T<:Base.BitInteger}
    exact = bf(BigInt(x))
    fits = typemin(T) <= exact <= typemax(T)
    try
        r = cf(x)
        return fits && r isa T && BigInt(r) == exact
    catch e
        return !fits && e isa OverflowError
    end
end
@contract law_checked_unary_vs_bigint(cf::Any, bf::Any, x::T) where {T<:Base.BitInteger} begin
    @ensures ok -> ok
end

function law_isqrt_bounds(x::Integer)
    s = isqrt(x)
    bs = BigInt(s)
    bx = BigInt(x)
    return s >= 0 && bs^2 <= bx < (bs + 1)^2
end
@contract law_isqrt_bounds(x::Integer) begin
    @requires x >= 0
    @ensures ok -> ok
end

function law_powermod_invmod(x::Integer, m::Integer)
    iv = invmod(x, m)
    pm = powermod(x, -1, m)
    return BigInt(iv) == BigInt(pm) && mod(BigInt(x) * BigInt(iv), abs(BigInt(m))) == mod(BigInt(1), abs(BigInt(m)))
end
@contract law_powermod_invmod(x::Integer, m::Integer) begin
    @requires m > 0
    @requires gcd(x, m) == 1
    @ensures ok -> ok
end

function law_binomial_pascal(n::Integer, k::Integer)
    return binomial(n, k) == binomial(n - 1, k - 1) + binomial(n - 1, k)
end
@contract law_binomial_pascal(n::Integer, k::Integer) begin
    @requires n >= 1
    @requires 1 <= k <= n - 1
    @ensures ok -> ok
end

function law_prevpow_nextpow_sandwich(a::Integer, x::Integer)
    p = prevpow(a, x)
    q = nextpow(a, x)
    return p <= x <= q && (p == q ? p == x : q == a * p)
end
@contract law_prevpow_nextpow_sandwich(a::Integer, x::Integer) begin
    @requires a >= 2
    @requires x >= 1
    @ensures ok -> ok
end

function law_bit_identities(x::T, k::Int) where {T<:Base.BitInteger}
    w = 8 * sizeof(T)
    br_ok = bitreverse(bitreverse(x)) === x
    rot_ok = bitrotate(bitrotate(x, k), -k) === x
    cnt_ok = count_ones(x) + count_zeros(x) == w
    z_ok = x == 0 ? (leading_zeros(x) == w && trailing_zeros(x) == w) : (leading_zeros(x) + trailing_zeros(x) < w)
    return br_ok && rot_ok && cnt_ok && z_ok
end
@contract law_bit_identities(x::T, k::Int) where {T<:Base.BitInteger} begin
    @ensures ok -> ok
end

# ============================================================================
# Part 2: Representation, Conversion, Promotion & Parse/Print Roundtrip Laws
# ============================================================================

function law_digits_evalpoly(x::Integer, base::Int)
    d = digits(x; base=base)
    reconstructed = evalpoly(BigInt(base), BigInt.(d))
    len_ok = base >= 2 ? (length(d) == ndigits(x; base=base)) : true
    return reconstructed == BigInt(x) && len_ok
end
@contract law_digits_evalpoly(x::Integer, base::Int) begin
    @requires abs(base) >= 2
    @ensures ok -> ok
end

function law_string_parse_roundtrip(::Type{T}, x::T; base::Union{Nothing, Int}=nothing) where {T}
    s = base === nothing ? string(x) : string(x; base=base)
    p = base === nothing ? parse(T, s) : parse(T, s; base=base)
    tp = base === nothing ? tryparse(T, s) : tryparse(T, s; base=base)
    return tp !== nothing && same_val(p, x) && same_val(tp, x)
end
@contract law_string_parse_roundtrip(::Type{T}, x::T) where {T} begin
    @ensures ok -> ok
end

function law_frexp_ldexp(x::T) where {T<:AbstractFloat}
    f, e = frexp(x)
    r = ldexp(f, e)
    sig_ok = if isfinite(x) && x != 0
        same_val(ldexp(significand(x), exponent(x)), x)
    else
        true
    end
    return same_val(r, x) && sig_ok
end
@contract law_frexp_ldexp(x::T) where {T<:AbstractFloat} begin
    @ensures ok -> ok
end

function law_nextfloat_prevfloat_inv(x::T) where {T<:AbstractFloat}
    pn = prevfloat(nextfloat(x))
    np = nextfloat(prevfloat(x))
    if x == 0
        return pn == x && np == x
    end
    return same_val(pn, x) && same_val(np, x)
end
@contract law_nextfloat_prevfloat_inv(x::T) where {T<:AbstractFloat} begin
    @requires isfinite(x)
    @ensures ok -> ok
end

function law_promote_comm(T::Type, S::Type)
    p1 = promote_type(T, S)
    p2 = promote_type(S, T)
    return p1 == p2 && (T <: p1 || T <: Number) && (S <: p1 || S <: Number)
end
@contract law_promote_comm(T::Type, S::Type) begin
    @ensures ok -> ok
end

function law_promote_assoc(A::Type, B::Type, C::Type)
    return promote_type(promote_type(A, B), C) == promote_type(A, promote_type(B, C))
end
@contract law_promote_assoc(A::Type, B::Type, C::Type) begin
    @ensures ok -> ok
end

function law_round_monotone_idempotent(x::T, y::T, d::Int, b::Int) where {T<:AbstractFloat}
    rx = round(x; digits=d, base=b)
    ry = round(y; digits=d, base=b)
    rrx = round(rx; digits=d, base=b)
    rry = round(ry; digits=d, base=b)
    return rx <= ry && isequal(rrx, rx) && isequal(rry, ry)
end
@contract law_round_monotone_idempotent(x::T, y::T, d::Int, b::Int) where {T<:AbstractFloat} begin
    @requires isfinite(x) && isfinite(y) && x <= y
    @requires b >= 2
    @ensures ok -> ok
end

function law_round_sigdigits_idempotent(x::T, s::Int, b::Int) where {T<:AbstractFloat}
    rx = round(x; sigdigits=s, base=b)
    rrx = round(rx; sigdigits=s, base=b)
    return isequal(rrx, rx)
end
@contract law_round_sigdigits_idempotent(x::T, s::Int, b::Int) where {T<:AbstractFloat} begin
    @requires isfinite(x)
    @requires s >= 1
    @requires b >= 2
    @ensures ok -> ok
end

function law_eq_hash_order_consistency(a, b)
    eq_symm = (a == b) === (b == a)
    ieq1 = isequal(a, b)
    ieq2 = isequal(b, a)
    ieq_symm = ieq1 === ieq2
    hash_ok = !ieq1 || (hash(a) === hash(b))
    ord_ok = if a isa Real && b isa Real
        il1 = isless(a, b)
        il2 = isless(b, a)
        c1 = cmp(a, b)
        c2 = cmp(b, a)
        trich = ((il1 ? 1 : 0) + (il2 ? 1 : 0) + (ieq1 ? 1 : 0)) == 1
        anti = (c1 == -c2)
        cmp_match = if !(isnan(a) || isnan(b)) && !(a == 0 && b == 0)
            c1 == (il1 ? -1 : (il2 ? 1 : 0))
        else
            true
        end
        lt_trich = if !(isnan(a) || isnan(b))
            (((a < b) ? 1 : 0) + ((b < a) ? 1 : 0) + ((a == b) ? 1 : 0)) == 1
        else
            true
        end
        trich && anti && cmp_match && lt_trich
    else
        true
    end
    return eq_symm && ieq_symm && hash_ok && ord_ok
end
@contract law_eq_hash_order_consistency(a::Any, b::Any) begin
    @ensures ok -> ok
end

# ============================================================================
# Part 3: Special Math Inverse, Consistency & Parity Laws
# ============================================================================

function law_sincos_pair(x)
    return same_tup(sincos(x), (sin(x), cos(x)))
end
@contract law_sincos_pair(x::Any) begin
    @ensures ok -> ok
end

function law_sincospi_pair(x)
    return same_tup(sincospi(x), (sinpi(x), cospi(x)))
end
@contract law_sincospi_pair(x::Any) begin
    @ensures ok -> ok
end

function law_sincosd_pair(x)
    return same_tup(sincosd(x), (sind(x), cosd(x)))
end
@contract law_sincosd_pair(x::Any) begin
    @ensures ok -> ok
end

function law_odd_parity(f, x)
    return same_val(f(-x), -f(x))
end
@contract law_odd_parity(f::Any, x::Any) begin
    @ensures ok -> ok
end

function law_even_parity(f, x)
    return same_val(f(-x), f(x))
end
@contract law_even_parity(f::Any, x::Any) begin
    @ensures ok -> ok
end

function law_tan_ratio(x::T) where {T<:AbstractFloat}
    t = tan(x)
    r = sin(x) / cos(x)
    return abs(t - r) <= 16 * eps(T(max(1, abs(t))))
end
@contract law_tan_ratio(x::T) where {T<:AbstractFloat} begin
    @requires isfinite(x) && abs(cos(x)) > 0.1
    @ensures ok -> ok
end

function law_deg_vs_pi(deg::T) where {T<:AbstractFloat}
    q = deg / T(180)
    tol = 16 * eps(T)
    return abs(sind(deg) - sinpi(q)) <= tol && abs(cosd(deg) - cospi(q)) <= tol
end
@contract law_deg_vs_pi(deg::T) where {T<:AbstractFloat} begin
    @requires isfinite(deg)
    @ensures ok -> ok
end

function law_exp_log_inverses(x::T) where {T<:AbstractFloat}
    tol = 32 * eps(T(max(1, abs(x))))
    ok1 = abs(exp(log(x)) - x) <= tol
    ok2 = abs(exp2(log2(x)) - x) <= tol
    ok3 = abs(exp10(log10(x)) - x) <= tol
    ok4 = abs(expm1(log1p(x)) - x) <= tol
    return ok1 && ok2 && ok3 && ok4
end
@contract law_exp_log_inverses(x::T) where {T<:AbstractFloat} begin
    @requires isfinite(x) && x > 0
    @ensures ok -> ok
end

function law_hyperbolic_inverses(x::T) where {T<:AbstractFloat}
    tol = 64 * eps(T(max(1, abs(x))))
    ok_sh = abs(sinh(asinh(x)) - x) <= tol
    ok_ch = x >= 1 ? abs(cosh(acosh(x)) - x) <= tol : true
    ok_th = abs(x) < 1 ? abs(tanh(atanh(x)) - x) <= tol : true
    return ok_sh && ok_ch && ok_th
end
@contract law_hyperbolic_inverses(x::T) where {T<:AbstractFloat} begin
    @requires isfinite(x)
    @ensures ok -> ok
end

function law_hypot_symm(x::T, y::T) where {T<:AbstractFloat}
    h1 = hypot(x, y)
    h2 = hypot(y, x)
    h3 = hypot(-x, y)
    h4 = hypot(x, -y)
    return same_val(h1, h2) && same_val(h1, h3) && same_val(h1, h4) && (isnan(h1) || h1 >= 0)
end
@contract law_hypot_symm(x::T, y::T) where {T<:AbstractFloat} begin
    @ensures ok -> ok
end

function law_fma_exact(a::T, b::T, c::T) where {T<:Union{Float16, Float32, Float64}}
    r = fma(a, b, c)
    exact = T(BigFloat(a; precision=256) * BigFloat(b; precision=256) + BigFloat(c; precision=256))
    return same_val(r, exact)
end
@contract law_fma_exact(a::T, b::T, c::T) where {T<:Union{Float16, Float32, Float64}} begin
    @requires isfinite(a) && isfinite(b) && isfinite(c)
    @ensures ok -> ok
end

function law_cbrt_sqrt_inverses(x::T) where {T<:AbstractFloat}
    tol = 32 * eps(T(max(1, abs(x))))
    ok_c = abs(cbrt(x)^3 - x) <= tol * max(one(T), abs(x))
    ok_s = x >= 0 ? abs(sqrt(x)^2 - x) <= tol * max(one(T), abs(x)) : true
    return ok_c && ok_s
end
@contract law_cbrt_sqrt_inverses(x::T) where {T<:AbstractFloat} begin
    @requires isfinite(x) && abs(x) < 1e4
    @ensures ok -> ok
end

function law_mod2pi_rem2pi(x::T) where {T<:Union{Float16, Float32, Float64}}
    m = mod2pi(x)
    r_down = rem2pi(x, RoundDown)
    r_near = rem2pi(x, RoundNearest)
    return same_val(m, r_down) && T(0) <= m <= T(2 * pi) && abs(r_near) <= T(pi) + eps(T(pi))
end
@contract law_mod2pi_rem2pi(x::T) where {T<:Union{Float16, Float32, Float64}} begin
    @requires isfinite(x)
    @ensures ok -> ok
end

function law_complex_schwarz_reflection(f, z::Complex{T}) where {T<:AbstractFloat}
    r1 = f(conj(z))
    r2 = conj(f(z))
    if isfinite(r1) && isfinite(r2)
        tol = max(abs(r1), abs(r2), one(T)) * 128 * eps(T)
        return abs(r1 - r2) <= tol
    end
    return isnan(r1) == isnan(r2) && isinf(r1) == isinf(r2)
end
@contract law_complex_schwarz_reflection(f::Any, z::Complex{T}) where {T<:AbstractFloat} begin
    @requires imag(z) != 0
    @ensures ok -> ok
end

# ============================================================================
# Part 4: Stage 1 Static Verification — Multi-Function Integer/Range/Index &
#         Disjoint-Buffer Relational Contracts (`@contract`, `@axiom`, `@modifies`,
#         `Contracts.disjoint`, `@old`, `verify`, `ContractsPass`)
# ============================================================================

# (a) Multi-function relational integer/range index pipeline (statically proved!)
function w6_clamp_positive_bound(n::Int)
    n >= 1 || throw(ArgumentError("n must be >= 1"))
    return n
end
@contract w6_clamp_positive_bound(n::Int) begin
    @requires n >= 1
    @ensures r -> r >= 1
end

function w6_range_step_index(i::Int, n::Int)
    (1 <= i <= n) || throw(BoundsError(1:n, i))
    return i
end
@contract w6_range_step_index(i::Int, n::Int) begin
    @requires n >= 1
    @requires 1 <= i <= n
    @ensures r -> 1 <= r <= n
end

function w6_checked_slice_endpoints(lo::Int, hi::Int, n::Int)
    b = w6_clamp_positive_bound(n)
    a = w6_range_step_index(lo, b)
    c = w6_range_step_index(hi, b)
    return c - a + 1
end
@contract w6_checked_slice_endpoints(lo::Int, hi::Int, n::Int) begin
    @requires n >= 1
    @requires 1 <= lo <= hi
    @requires hi <= n
    @ensures len -> len >= 1
end

# Proved vs unproved caller of `w6_clamp_positive_bound` -> dual-CI handoff!
function w6_proved_bound_caller(n::Int)
    if n >= 1
        return w6_clamp_positive_bound(n)
    end
    return 1
end

function w6_unproved_bound_caller(n::Int)
    return w6_clamp_positive_bound(n)
end

# (b) Modular `@modifies` + `@old` + `Contracts.disjoint` relational buffer laws
@noinline function w6_append_sample!(buf::Vector{Int}, x::Int)
    push!(buf, x)
    return nothing
end
@contract w6_append_sample!(buf::Vector{Int}, x::Int) begin
    @modifies buf
    @ensures length(buf) == @old(length(buf)) + 1
    @ensures !isempty(buf)
end

@noinline function w6_pop_sample!(buf::Vector{Int})
    return pop!(buf)
end
@axiom w6_pop_sample!(buf::Vector{Int}) begin
    @requires !isempty(buf)
    @modifies buf
    @ensures length(buf) == @old(length(buf)) - 1
end

# Relational length-conservation law across two disjoint numeric buffers:
# pushing to `acc` and `hist` independently preserves `acc` non-emptiness across `hist`'s mutation!
function w6_record_and_commit!(acc::Vector{Int}, hist::Vector{Int}, x::Int, y::Int)
    w6_append_sample!(acc, x)
    w6_append_sample!(hist, y)
    return w6_pop_sample!(acc)
end
@contract w6_record_and_commit!(acc::Vector{Int}, hist::Vector{Int}, x::Int, y::Int) begin
    @requires disjoint(acc, hist)
    @ensures length(acc) == @old(length(acc))
    @ensures length(hist) == @old(length(hist)) + 1
end

# Negative soundness counterpart WITHOUT `disjoint(acc, hist)`: framing MUST NOT prove!
function w6_record_and_commit_aliased!(acc::Vector{Int}, hist::Vector{Int}, x::Int, y::Int)
    w6_append_sample!(acc, x)
    w6_append_sample!(hist, y)
    return w6_pop_sample!(acc)
end

# Negative soundness counterpart violating `@modifies acc` by mutating `hist`: MUST fail!
function w6_bad_modifies_pair!(acc::Vector{Int}, hist::Vector{Int}, x::Int)
    w6_append_sample!(hist, x)
    return nothing
end
@contract w6_bad_modifies_pair!(acc::Vector{Int}, hist::Vector{Int}, x::Int) begin
    @modifies acc
end

# (c) Zero-`@inbounds` numerical lookup & Horner-like polynomial/table kernels for `ContractsPass`
function w6_eval_table_gather!(out::Vector{Float64}, lut::Vector{Float64}, idx::Vector{Int})
    for i in eachindex(out, idx)
        out[i] = lut[idx[i]]
    end
    return out
end
@contract w6_eval_table_gather!(out::Vector{Float64}, lut::Vector{Float64}, idx::Vector{Int}) begin
    @requires checkbounds(Bool, lut, idx)
end

function w6_guarded_table_gather!(out::Vector{Float64}, lut::Vector{Float64}, idx::Vector{Int})
    checkbounds(Bool, lut, idx) || throw(BoundsError(lut, idx))
    return w6_eval_table_gather!(out, lut, idx)
end

# Forward unit-range polynomial evaluation (descending-degree coefficients: c[1]*x^(n-1) + ... + c[n])
function w6_eval_horner_vec(coeffs::Vector{Float64}, x::Float64)
    n = length(coeffs)
    n == 0 && return 0.0
    acc = coeffs[1]
    for i in 2:n
        acc = muladd(acc, x, coeffs[i])
    end
    return acc
end

# ============================================================================
# Executable Verification & Relational Law Test Suite
# ============================================================================

@testset "Wave 6D: Multi-Function Mathematical, Arithmetic, Promotion & Parse/Print Laws" begin

    @testset "1. Division, Remainder, Rounding & Number-Theory Identities" begin
        all_modes = (RoundToZero, RoundDown, RoundUp, RoundNearest, RoundNearestTiesAway, RoundNearestTiesUp, RoundFromZero)
        # Signed & BigInt exact Euclidean division + divrem/fldmod/fldmod1
        for T in (Int8, Int16, Int32, Int64, Int128, BigInt)
            vals = T === BigInt ? BigInt[-10^20, -17, -3, -1, 0, 1, 3, 17, 10^20] :
                                  T[T(-17), T(-3), T(-1), T(0), T(1), T(3), T(17), typemax(T)]
            for r in all_modes, x in vals, y in vals
                y == 0 && continue
                @test law_euclidean_div_rem(x, y, r)
                @test law_divrem_matches_pair(x, y, r)
            end
            for x in vals, y in vals
                y == 0 && continue
                @test law_fldmod_matches_pair(x, y)
                @test law_fldmod1_matches_pair(x, y)
            end
        end

        # Unsigned integers on modes whose remainder is non-negative (RoundToZero, RoundDown)
        for T in (UInt8, UInt16, UInt32, UInt64, UInt128)
            for x in (T(0), T(1), T(7), typemax(T)), y in (T(1), T(2), T(7), typemax(T))
                for r in (RoundToZero, RoundDown)
                    @test law_euclidean_div_rem(x, y, r)
                    @test law_divrem_matches_pair(x, y, r)
                end
                @test law_fldmod_matches_pair(x, y)
                @test law_fldmod1_matches_pair(x, y)
            end
        end

        # Rationals on the 5 modes where rem is defined (RoundNearestTiesAway/Up are a Wave 6D bug below)
        rat_modes = (RoundToZero, RoundDown, RoundUp, RoundNearest, RoundFromZero)
        for x in (-7//3, -1//2, 0//1, 3//2, 11//4, big(17)//big(5)),
            y in (-5//3, -1//2, 1//2, 2//3, big(3)//big(4))
            for r in rat_modes
                @test law_euclidean_div_rem_rat(x, y, r)
                @test law_divrem_matches_pair(x, y, r)
            end
            @test law_fldmod_matches_pair(x, y)
            @test law_fldmod1_matches_pair(x, y)
        end

        # Rationals gcd / lcm across Int64 & BigInt
        for a in (-3//4, 0//1, 2//3, 5//6), b in (-1//2, 0//1, 3//4, 4//9)
            @test law_rational_gcd_lcm(a, b)
            @test law_rational_gcd_lcm(big(a), big(b))
        end

        # Floats divrem / fldmod / fldmod1 (excluding BigFloat RoundToZero known bug #326)
        for T in (Float16, Float32, Float64)
            fvals = T[T(0.0), T(-0.0), T(1.0), T(-1.0), T(2.5), T(-2.5), T(7.0), T(-7.0)]
            for r in all_modes, x in fvals, y in fvals
                y == 0 && continue
                @test law_divrem_matches_pair(x, y, r)
            end
            for x in fvals, y in fvals
                y == 0 && continue
                @test law_fldmod_matches_pair(x, y)
                @test law_fldmod1_matches_pair(x, y)
            end
        end

        # gcd / lcm / gcdx across integers, BigInt, Rational
        for T in (Int8, Int64, Int128, BigInt)
            vals = T === BigInt ? BigInt[-10^15, -12, -7, 0, 1, 7, 12, 10^15] :
                                  T[T(-12), T(-7), T(0), T(1), T(7), T(12)]
            for a in vals, b in vals
                @test law_gcd_comm_nonneg(a, b)
                @test law_gcdx_bezout(a, b)
                @test law_gcd_lcm_product(a, b)
            end
        end

        # Base.Checked vs BigInt exact arithmetic
        for T in (Int8, UInt8, Int16, UInt16, Int32, UInt32, Int64, UInt64, Int128, UInt128)
            vals = T <: Signed ? T[typemin(T), T(-7), T(-1), T(0), T(1), T(7), typemax(T)] :
                                 T[T(0), T(1), T(7), typemax(T)]
            for x in vals
                @test law_checked_unary_vs_bigint(Base.checked_neg, -, x)
                @test law_checked_unary_vs_bigint(Base.checked_abs, abs, x)
                for y in vals
                    @test law_checked_binary_vs_bigint(Base.checked_add, +, x, y)
                    @test law_checked_binary_vs_bigint(Base.checked_sub, -, x, y)
                    @test law_checked_binary_vs_bigint(Base.checked_mul, *, x, y)
                    if y != 0
                        @test law_checked_binary_vs_bigint(Base.checked_div, div, x, y)
                        @test law_checked_binary_vs_bigint(Base.checked_rem, rem, x, y)
                        @test law_checked_binary_vs_bigint(Base.checked_fld, fld, x, y)
                        @test law_checked_binary_vs_bigint(Base.checked_cld, cld, x, y)
                        @test law_checked_binary_vs_bigint(Base.checked_mod, mod, x, y)
                    end
                end
            end
        end

        # Number theory & bit identities
        for x in (0, 1, 2, 15, 16, 17, typemax(Int64), typemax(UInt64), typemax(Int128), typemax(UInt128), big(10)^40)
            @test law_isqrt_bounds(x)
        end
        for (x, m) in ((3, 7), (5, 12), (-3, 11), (17, 1000000007), (big(10)^20 + 3, big(10)^20 + 7))
            @test law_powermod_invmod(x, m)
        end
        for n in 2:12, k in 1:(n - 1)
            @test law_binomial_pascal(n, k)
            @test law_binomial_pascal(BigInt(n), BigInt(k))
        end
        for n in 1:20
            @test factorial(n) == n * factorial(n - 1)
        end
        for a in (2, 3, 10), x in (1, 2, 3, 7, 8, 9, 100, 1000)
            @test law_prevpow_nextpow_sandwich(a, x)
        end
        for T in (Int8, UInt8, Int16, UInt16, Int32, UInt32, Int64, UInt64, Int128, UInt128)
            for x in (T(0), T(1), T(0x13), typemax(T)), k in (-13, -1, 0, 1, 7, 65)
                @test law_bit_identities(x, k)
            end
        end
    end

    @testset "2. Representation, Conversion, Promotion & Parse/Print Roundtrip Laws" begin
        # digits <-> evalpoly & ndigits
        for x in (Int8(-128), Int8(0), Int8(127), UInt8(255), Int64(-123456), Int64(0), typemax(Int64), typemax(UInt64), Int128(-999999999999), big(10)^25)
            for b in (2, 8, 10, 16, 36)
                @test law_digits_evalpoly(x, b)
            end
        end

        # parse / tryparse / string roundtrip across IEEE floats, BigFloat, integers, ComplexF64, Complex{Int}
        for T in (Float16, Float32, Float64, BigFloat)
            for x in (T(0.0), T(-0.0), T(1.0), T(-1.0), T(0.1), T(1/3),
                      floatmin(T), -floatmin(T), nextfloat(T(0.0)), prevfloat(T(0.0)),
                      floatmax(T), -floatmax(T), T(Inf), T(-Inf), T(NaN))
                @test law_string_parse_roundtrip(T, x)
            end
        end
        for T in (Bool, Int8, UInt8, Int16, UInt16, Int32, UInt32, Int64, UInt64, Int128, UInt128, BigInt)
            vals = T === Bool ? [false, true] :
                   T === BigInt ? BigInt[-10^25, -1, 0, 1, 10^25] :
                   T <: Unsigned ? T[T(0), T(1), typemax(T)] :
                   T[typemin(T), T(-1), T(0), T(1), typemax(T)]
            for x in vals, b in (2, 8, 10, 16, 36)
                @test law_string_parse_roundtrip(T, x; base=b)
            end
        end
        for z in (1 + 2im, -3 - 4im, 0 + 0im, 1.5 - 2.5im, -0.0 - 0.0im, big(1.5) - big(2.5)im)
            @test law_string_parse_roundtrip(typeof(z), z)
        end

        # ldexp/frexp, significand/exponent, prevfloat/nextfloat
        for T in (Float16, Float32, Float64, BigFloat)
            for x in (T(0.0), T(-0.0), T(1.0), T(-2.5), floatmin(T), nextfloat(T(0.0)), prevfloat(floatmin(T)), floatmax(T), -floatmax(T), T(Inf), T(-Inf), T(NaN))
                @test law_frexp_ldexp(x)
                if isfinite(x)
                    @test law_nextfloat_prevfloat_inv(x)
                end
            end
        end

        # promote_type commutativity (all types) & associativity (non-Irrational numeric lattice)
        all_types = [Bool, Int8, UInt8, Int16, UInt16, Int32, UInt32, Int64, UInt64, Int128, UInt128, BigInt,
                     Float16, Float32, Float64, BigFloat,
                     Rational{Int64}, Rational{UInt64}, Rational{BigInt},
                     Complex{Int64}, Complex{Float64}, Complex{BigFloat}, Complex{Rational{Int64}},
                     Irrational{:π}, Irrational{:ℯ}]
        for i in eachindex(all_types), j in i:length(all_types)
            @test law_promote_comm(all_types[i], all_types[j])
        end
        # Note: Irrational is intentionally non-associative with (Int, Float16/32) so that Float32 + π stays Float32
        assoc_types = [Bool, Int8, UInt8, Int64, UInt64, Int128, UInt128, BigInt,
                       Float16, Float32, Float64, BigFloat,
                       Rational{Int64}, Rational{BigInt}, Complex{Int64}, Complex{Float64}]
        for A in assoc_types, B in assoc_types, C in assoc_types
            @test law_promote_assoc(A, B, C)
        end

        # round(x; digits, base) & round(x; sigdigits, base) monotonicity & idempotence
        for T in (Float16, Float32, Float64, BigFloat)
            xs = sort(T[T(-100.5), T(-1.55), T(-0.5), T(-0.0), T(0.0), T(0.15), T(1.5), T(1.55), T(100.5)])
            for b in (2, 10)
                for d in (-2, 0, 1, 3), i in 2:length(xs)
                    @test law_round_monotone_idempotent(xs[i - 1], xs[i], d, b)
                end
                for s in (1, 2, 4), x in xs
                    @test law_round_sigdigits_idempotent(x, s, b)
                end
            end
        end

        # isequal / == / < / isless / cmp / hash consistency across ALL numeric type pairs
        # (excluding Rational{Bool} vs Float known bug #327)
        eq_vals = Any[
            false, true, Int8(-128), Int8(0), Int8(1), UInt8(0), UInt8(1), UInt8(255),
            Int64(0), Int64(1), typemin(Int64), Int64(2)^53, Int64(2)^53 + 1,
            UInt64(0), UInt64(1), typemax(UInt64), UInt64(2)^53,
            Int128(2)^64, UInt128(2)^64, big(0), big(1), big(2)^53, big(2)^100,
            Float16(0.0), Float16(-0.0), Float16(1.0), Float16(Inf), Float16(NaN),
            Float32(0.0), Float32(-0.0), Float32(1.0), Float32(Inf), Float32(NaN),
            Float64(0.0), Float64(-0.0), Float64(1.0), Float64(2)^53, Float64(typemin(Int64)), Float64(Inf), Float64(-Inf), Float64(NaN),
            BigFloat(0.0), BigFloat(-0.0), BigFloat(1.0), BigFloat(2)^53, BigFloat(2)^100, BigFloat(Inf), BigFloat(NaN),
            0//1, 1//1, -1//1, 1//2, 1//0, -1//0, (big(2)^100)//big(1),
            Complex(0, 0), Complex(1, 0), Complex(0.0, 0.0), Complex(1.0, 0.0), Complex(1//1, 0//1), Complex(Inf, 0.0), Complex(NaN, 0.0),
            π, ℯ, Base.MathConstants.γ, Base.MathConstants.catalan
        ]
        for i in eachindex(eq_vals), j in i:length(eq_vals)
            @test law_eq_hash_order_consistency(eq_vals[i], eq_vals[j])
        end
    end

    @testset "3. Special Math Inverse, Consistency & Parity Laws" begin
        for T in (Float16, Float32, Float64, BigFloat)
            # Exclude floatmax(BigFloat) for sin/cos/sincos (triggers Wave 6D Bug #1 SIGSEGV in libmpfr)
            # Exclude BigFloat(±Inf) for sincos (triggers Wave 6D Bug #2 DomainError mismatch)
            vals = T[T(0.0), T(-0.0), T(0.25), T(-0.25), T(0.5), T(-0.5), T(1.0), T(-1.0), T(30.0), T(90.0), T(180.0), floatmin(T), nextfloat(T(0.0))]
            for x in vals
                @test law_sincos_pair(x)
                @test law_sincospi_pair(x)
                @test law_sincosd_pair(x)
                @test law_deg_vs_pi(x)
                @test law_hyperbolic_inverses(x)
                @test law_cbrt_sqrt_inverses(x)
                if x > 0
                    @test law_exp_log_inverses(x)
                end
                if abs(cos(x)) > 0.1
                    @test law_tan_ratio(x)
                end
                if T !== BigFloat
                    @test law_mod2pi_rem2pi(x)
                end
            end
            for f in (sin, tan, sinh, tanh, asinh, sinpi, sind, tand, cbrt, cosc)
                for x in (T(0.0), T(0.25), T(0.5), T(1.0), T(30.0))
                    @test law_odd_parity(f, x)
                end
            end
            for f in (cos, cosh, cospi, cosd, sech, sinc)
                for x in (T(0.0), T(0.25), T(0.5), T(1.0), T(30.0))
                    @test law_even_parity(f, x)
                end
            end
            for x in (T(0.0), T(3.0), floatmin(T), floatmax(T), T(Inf), T(NaN)),
                y in (T(0.0), T(4.0), floatmin(T), floatmax(T), T(Inf), T(NaN))
                @test law_hypot_symm(x, y)
            end
            if T !== BigFloat
                e = eps(T)
                @test law_fma_exact(T(1) + e, T(1) - e, T(-1))
                @test law_fma_exact(floatmax(T), T(2), -floatmax(T))
            end
            # Complex sincos/sincospi/sincosd + Schwarz reflection
            for z in (Complex(T(0.5), T(0.25)), Complex(T(-1.25), T(0.5)), Complex(T(2.0), T(3.0)))
                @test law_sincos_pair(z)
                @test law_sincospi_pair(z)
                @test law_sincosd_pair(z)
                for f in (sin, cos, tan, sinh, cosh, tanh, exp, log, sqrt, asin, acos, atan, asinh, acosh, atanh, sinpi, cospi, sind, cosd)
                    @test law_complex_schwarz_reflection(f, z)
                end
            end
        end
    end

    @testset "4. Stage 1 Static Verification: Modular Relational Contracts, @modifies, disjoint & @old" begin
        # 4a. Multi-function integer/range/index relational contracts (all obligations statically proved!)
        st_bound = count_statuses(verify(w6_clamp_positive_bound, (Int,)))
        @test st_bound.total >= 1 && st_bound.proved == st_bound.total && st_bound.failed == 0

        st_step = count_statuses(verify(w6_range_step_index, (Int, Int)))
        @test st_step.total >= 1 && st_step.proved == st_step.total && st_step.failed == 0

        st_slice = count_statuses(verify(w6_checked_slice_endpoints, (Int, Int, Int)))
        @test st_slice.total >= 1 && st_slice.proved == st_slice.total && st_slice.failed == 0

        # Dual-CI handoff on `w6_clamp_positive_bound`
        interp_p = ContractVerifyingInterpreter()
        ir_p, _ = code_ircode_verified(w6_proved_bound_caller, (Int,); interp=interp_p)
        @test any(t -> t[1] === :w6_clamp_positive_bound && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_p))
        @test interp_p.stats.dual_entry_handoffs >= 1
        eff_p = infer_effects_verified(w6_proved_bound_caller, (Int,); interp=ContractVerifyingInterpreter())
        @test Compiler.is_noub(eff_p) && Compiler.is_foldable(eff_p)

        interp_u = ContractVerifyingInterpreter()
        ir_u, _ = code_ircode_verified(w6_unproved_bound_caller, (Int,); interp=interp_u)
        @test any(t -> t[1] === :w6_clamp_positive_bound && t[2] === ContractsCacheOwner(), invoked_targets(ir_u))
        @test interp_u.stats.dual_entry_handoffs == 0

        # 4b. Modular `@modifies` + `@old` + `Contracts.disjoint` framing across numeric buffers
        r_app = verify(w6_append_sample!, (Vector{Int}, Int))
        @test length(r_app.obligations) == 3 && all(o -> o.status === :proved, r_app.obligations)

        r_rec = verify(w6_record_and_commit!, (Vector{Int}, Vector{Int}, Int, Int))
        @test !isempty(r_rec.obligations) && all(o -> o.status === :proved, r_rec.obligations)

        # Negative soundness checks: without `disjoint(acc, hist)` framing MUST NOT prove;
        # mutating `hist` under `@modifies acc` MUST fail!
        r_alias = verify(w6_record_and_commit_aliased!, (Vector{Int}, Vector{Int}, Int, Int))
        @test any(o -> o.kind === :callee_requires && o.status !== :proved, r_alias.obligations)

        r_bad = verify(w6_bad_modifies_pair!, (Vector{Int}, Vector{Int}, Int))
        @test any(o -> o.kind === :modifies && o.status === :failed, r_bad.obligations)

        # Runtime check of `Contracts.disjoint`
        let a = Int[], b = Int[]
            @test disjoint(a, b)
            @test !disjoint(a, a)
        end

        # 4c. Zero-`@inbounds` ContractsPass folding on numerical lookup & Horner kernels
        tt_lut = (Vector{Float64}, Vector{Float64}, Vector{Int})
        pub_lut, _ = code_ircode_verified(w6_eval_table_gather!, tt_lut; interp=ContractVerifyingInterpreter())
        unchk_lut, _ = code_ircode_unchecked(w6_eval_table_gather!, tt_lut)
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(pub_lut).bc_true == 1
            @test count_boundschecks(unchk_lut).bc_true == 0
            @test count_boundschecks(unchk_lut).bc_false == 3
            comp_ulut = compile_unchecked(w6_eval_table_gather!, tt_lut)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_ulut.mi, comp_ulut.src)))
        end
        interp_glut = ContractVerifyingInterpreter()
        ir_glut, _ = code_ircode_verified(w6_guarded_table_gather!, tt_lut; interp=interp_glut)
        @test any(t -> t[1] === :w6_eval_table_gather! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_glut))
        comp_glut = compile_verified(w6_guarded_table_gather!, tt_lut; interp=ContractVerifyingInterpreter())
        out_lut = zeros(3)
        @test invoke(w6_guarded_table_gather!, comp_glut.ci, out_lut, [10.0, 20.0, 30.0], [3, 1, 2]) == [30.0, 10.0, 20.0]
        @test_throws BoundsError invoke(w6_guarded_table_gather!, comp_glut.ci, out_lut, [10.0, 20.0], [1, 2, 99])

        ir_horner, _ = code_ircode_verified(w6_eval_horner_vec, (Vector{Float64}, Float64); interp=ContractVerifyingInterpreter())
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(ir_horner).bc_true == 0
            @test count_boundschecks(ir_horner).bc_false == 2
        end
        comp_horner = compile_verified(w6_eval_horner_vec, (Vector{Float64}, Float64); interp=ContractVerifyingInterpreter())
        @test invoke(w6_eval_horner_vec, comp_horner.ci, [3.0, 2.0, 1.0], 2.0) == 17.0
        @test invoke(w6_eval_horner_vec, comp_horner.ci, Float64[], 2.0) == 0.0
    end

    @testset "5. Live-Verified Wave 6D Bug Witnesses (Non-Crashing)" begin
        # Note: Wave 6D Bug #1 (`sin(floatmax(BigFloat))` / `sincos(floatmax(BigFloat))` SIGSEGV in libmpfr)
        # is intentionally NOT invoked inline here so this test script exits 0.

        # Wave 6D Bug #2: sincos(BigFloat(±Inf)) returns (NaN, NaN) while sin/cos throw DomainError
        @test all(isnan, sincos(BigFloat(Inf)))
        @test_throws DomainError sin(BigFloat(Inf))
        @test_throws DomainError cos(BigFloat(Inf))

        # Wave 6D Bug #3: prevpow(2, true) / nextpow(2, true) crash with internal bitcast ErrorException
        @test_throws ErrorException prevpow(2, true)
        @test_throws ErrorException nextpow(2, true)

        # Wave 6D Bug #4: isapprox(::Rational, ::Unsigned) asymmetry & spurious OverflowError/InexactError
        @test_throws OverflowError isapprox(1//1, UInt(2))
        @test isapprox(UInt(2), 1//1) === false
        @test_throws InexactError isapprox(-1//1, UInt(1))
        @test_throws OverflowError isapprox(1//1, typemin(Int64))

        # Wave 6D Bug #5: parse(Complex{T}, ...) silent unsigned wrap, typemin imag OverflowError, hex float real failure
        @test parse(Complex{UInt8}, "1 - 2im") === Complex(0x01, 0xfe)
        @test_throws OverflowError parse(Complex{Int64}, string(Complex(0, typemin(Int64))))
        @test tryparse(Complex{Int64}, string(Complex(0, typemin(Int64)))) === nothing
        @test_throws ArgumentError parse(ComplexF64, "0x1p-1 + 2.0im")
        @test parse(ComplexF64, "1.0 + 0x1p-1im") === 1.0 + 0.5im

        # Wave 6D Bug #6: rem/divrem(::Rational, ::Rational, RoundNearestTiesAway/Up) throw MethodError
        @test div(3//2, 1//1, RoundNearestTiesAway) === 2
        @test_throws MethodError rem(3//2, 1//1, RoundNearestTiesAway)
        @test_throws MethodError divrem(3//2, 1//1, RoundNearestTiesUp)

        # Wave 6D Bug #7: divrem/fldmod(::Bool, ::Bool) return Tuple{Bool, Int} instead of Tuple{Bool, Bool}
        @test divrem(false, true) === (false, 0)
        @test (div(false, true), rem(false, true)) === (false, false)
        @test fldmod(false, true) === (false, 0)

        # Wave 6D Bug #8: inverse reciprocal trig/hyperbolic functions throw OverflowError on typemin(T)//1
        for f in (acot, asec, acsc, acotd, asecd, acscd, acoth, asech, acsch)
            @test_throws OverflowError f(typemin(Int8)//Int8(1))
        end

        # Wave 6D Bug #9: Rational(::Float16) throws MethodError (unlike Float32/Float64/BigFloat)
        @test_throws MethodError Rational(Float16(1.5))
        @test Rational(Float32(1.5)) === 3//2

        # Wave 6D Bug #10: rem2pi / mod2pi throw MethodError on Rational and AbstractIrrational
        @test_throws MethodError mod2pi(1//2)
        @test_throws MethodError rem2pi(1//2, RoundNearest)
        @test_throws MethodError mod2pi(π)
        @test_throws MethodError rem2pi(π, RoundNearest)
    end

end

println("\nWave 6D numerics & math relational laws suite completed successfully.")
