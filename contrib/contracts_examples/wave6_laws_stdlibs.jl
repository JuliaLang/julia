# This file is a part of Julia. License is MIT: https://julialang.org/license

# Wave 6E Formalization Example: Multi-Function Algebraic, Factorization,
# Homomorphism & Roundtrip Laws Across Julia Stdlibs
#
# Expresses multi-function relational laws as plain named Julia helper functions
# with out-of-line `@contract` / `@axiom` specifications (`Base.Experimental.Contracts`),
# covering:
#   1. LinearAlgebra: factorization reconstruction & solve consistency (`lu`, `qr`, `lq`,
#      `cholesky`, `bunchkaufman`, `ldlt`, `svd`, `eigen`, `schur`, `hessenberg`),
#      structured-matrix homomorphism laws (`op(S) ≈ op(Matrix(S))`), matrix function
#      identities, and aliasing checks on `mul!` / `ldiv!` / `rdiv!`.
#   2. SparseArrays & SuiteSparse: dense-equivalence homomorphism laws across CSC/SV
#      operations, structural zeros, `Complex`, `Bool`, `Int32`/`UInt32` index types,
#      and sparse factorizations (`lu`, `qr`, `cholesky`, `ldlt`).
#   3. Dates: algebraic period/TimeType laws, `CompoundPeriod` commutativity &
#      `canonicalize` idempotence, `format`/`parse` roundtrips, `floor`/`ceil`/`trunc`
#      ordering & consistency, calendar boundaries, and adjusters.
#   4. Encoding, Serialization, Crypto, Stats, Unicode & Random: `Serialization`
#      roundtrips, `Base64`, `TOML`, `DelimitedFiles`, `Tar`, `SHA`/`CRC32c` streaming
#      consistency, `Unicode` normalization & graphemes, `Statistics` algebraic
#      identities, and `Random` RNG determinism & permutation invariants.
#   5. Stage 1 Static Verification: multi-function stdlib kernels statically proved
#      with `@contract`, `@axiom`, `@modifies`, `@old`, `Contracts.disjoint`, plus
#      `Compiler.ContractsPass` `@boundscheck` folding, LLVM `boundserror` elimination,
#      and dual-CodeInstance handoff.
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave6_laws_stdlibs.jl

using Test
using InteractiveUtils: @activate

include(joinpath(@__DIR__, "..", "..", "Compiler", "test", "setup_Compiler.jl"))

if !isdefined(Base.Experimental, :Contracts)
    Base.include(Base.Experimental, joinpath(@__DIR__, "..", "..", "base", "contracts.jl"))
end
using Base.Experimental.Contracts
using .Compiler.ContractsPass

using LinearAlgebra
using SparseArrays
using SuiteSparse
using Dates
using Serialization
using Base64
using TOML
using DelimitedFiles
using Tar
using SHA
using CRC32c
using Unicode
using Statistics
using Random
using StyledStrings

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

function all_proved(rep)
    return !isempty(rep.obligations) && all(o -> o.status === :proved, rep.obligations)
end

# ============================================================================
# Part 1: LinearAlgebra Multi-Function Relational Law Helpers + `@contract`
# ============================================================================

function law_lu_reconstruction_and_solve(A::AbstractMatrix, b::AbstractVector; tol::Real=1e-7)
    F = lu(A)
    M = Matrix(A)
    rec_ok = isapprox(F.L * F.U, M[F.p, :]; atol=tol, rtol=tol) &&
             isapprox(Matrix(F), M; atol=tol, rtol=tol)
    if size(A, 1) == size(A, 2) && size(A, 1) > 0
        solve_ok = isapprox(F \ b, M \ b; atol=tol, rtol=tol)
        det_ok = isapprox(det(F), det(M); atol=tol, rtol=tol)
        inv_ok = isapprox(inv(F), inv(M); atol=tol, rtol=tol)
        laF = logabsdet(F); laM = logabsdet(M)
        lad_ok = isapprox(laF[1], laM[1]; atol=tol, rtol=tol) &&
                 isapprox(laF[2], laM[2]; atol=tol, rtol=tol)
        return rec_ok && solve_ok && det_ok && inv_ok && lad_ok
    end
    return rec_ok
end
@contract law_lu_reconstruction_and_solve(A::AbstractMatrix, b::AbstractVector) begin
    @requires size(A, 1) == length(b)
    @ensures r -> r == true
end

function law_qr_lq_reconstruction_and_solve(A::AbstractMatrix, b::AbstractVector; tol::Real=1e-7)
    M = Matrix(A)
    Fqr = qr(A)
    Flq = lq(A)
    qr_ok = isapprox(Matrix(Fqr.Q) * Fqr.R, M; atol=tol, rtol=tol) &&
            isapprox(Matrix(Fqr), M; atol=tol, rtol=tol)
    lq_ok = isapprox(Flq.L * Matrix(Flq.Q), M; atol=tol, rtol=tol) &&
            isapprox(Matrix(Flq), M; atol=tol, rtol=tol)
    if size(A, 1) >= size(A, 2) && size(A, 2) > 0
        qr_ok &= isapprox(Fqr \ b, M \ b; atol=tol, rtol=tol)
    end
    if size(A, 1) == size(A, 2) && size(A, 1) > 0
        lq_ok &= isapprox(Flq \ b, M \ b; atol=tol, rtol=tol)
    end
    return qr_ok && lq_ok
end
@contract law_qr_lq_reconstruction_and_solve(A::AbstractMatrix, b::AbstractVector) begin
    @requires size(A, 1) == length(b)
    @ensures r -> r == true
end

function law_cholesky_reconstruction_and_solve(A::AbstractMatrix, b::AbstractVector; tol::Real=1e-7)
    M = Matrix(Hermitian(A))
    F = cholesky(Hermitian(A))
    rec_ok = isapprox(F.U' * F.U, M; atol=tol, rtol=tol) &&
             isapprox(F.L * F.L', M; atol=tol, rtol=tol)
    solve_ok = isapprox(F \ b, M \ b; atol=tol, rtol=tol)
    det_ok = isapprox(det(F), det(M); atol=tol, rtol=tol)
    ld_ok = isapprox(logdet(F), logdet(M); atol=tol, rtol=tol)
    inv_ok = isapprox(inv(F), inv(M); atol=tol, rtol=tol)
    return rec_ok && solve_ok && det_ok && ld_ok && inv_ok
end
@contract law_cholesky_reconstruction_and_solve(A::AbstractMatrix, b::AbstractVector) begin
    @requires size(A, 1) == size(A, 2) == length(b)
    @ensures r -> r == true
end

function law_bunchkaufman_and_ldlt_consistency(S::SymTridiagonal, b::AbstractVector; tol::Real=1e-7)
    M = Matrix(S)
    Fbk = bunchkaufman(Symmetric(M))
    Fld = ldlt(S)
    bk_ok = isapprox(Fbk \ b, M \ b; atol=tol, rtol=tol) &&
            isapprox(det(Fbk), det(M); atol=tol, rtol=tol) &&
            isapprox(inv(Fbk), inv(M); atol=tol, rtol=tol)
    ld_ok = isapprox(Fld \ b, M \ b; atol=tol, rtol=tol) &&
            isapprox(det(Fld), det(M); atol=tol, rtol=tol)
    return bk_ok && ld_ok
end
@contract law_bunchkaufman_and_ldlt_consistency(S::SymTridiagonal, b::AbstractVector) begin
    @requires size(S, 1) == length(b)
    @ensures r -> r == true
end

function law_svd_eigen_schur_hessenberg(A::AbstractMatrix; tol::Real=1e-7)
    M = Matrix(A)
    Fsvd = svd(M)
    svd_ok = isapprox(Fsvd.U * Diagonal(Fsvd.S) * Fsvd.Vt, M; atol=tol, rtol=tol)
    Feig = eigen(M)
    eig_ok = isapprox(M * Feig.vectors, Feig.vectors * Diagonal(Feig.values); atol=tol, rtol=tol)
    Fsch = schur(M)
    sch_ok = isapprox(Fsch.Z * Fsch.T * Fsch.Z', M; atol=tol, rtol=tol)
    Fhes = hessenberg(M)
    hes_ok = isapprox(Matrix(Fhes.Q) * Fhes.H * Matrix(Fhes.Q)', M; atol=tol, rtol=tol) &&
             isapprox(det(Fhes), det(M); atol=tol, rtol=tol)
    return svd_ok && eig_ok && sch_ok && hes_ok
end
@contract law_svd_eigen_schur_hessenberg(A::AbstractMatrix) begin
    @requires size(A, 1) == size(A, 2)
    @ensures r -> r == true
end

function law_structured_unary_homomorphism(op, S::AbstractMatrix; tol::Real=1e-6)
    rS = op(S)
    rM = op(Matrix(S))
    if rS isa Number && rM isa Number
        return isapprox(rS, rM; atol=tol, rtol=tol)
    elseif rS isa Bool && rM isa Bool
        return rS == rM
    else
        return size(rS) == size(rM) && isapprox(collect(rS), collect(rM); atol=tol, rtol=tol)
    end
end
@contract law_structured_unary_homomorphism(op, S::AbstractMatrix) begin
    @ensures r -> r == true
end

function law_structured_binary_homomorphism(op, S1::AbstractMatrix, S2::AbstractMatrix; tol::Real=1e-6)
    rS = op(S1, S2)
    rM = op(Matrix(S1), Matrix(S2))
    return size(rS) == size(rM) && isapprox(Matrix(rS), Matrix(rM); atol=tol, rtol=tol)
end
@contract law_structured_binary_homomorphism(op, S1::AbstractMatrix, S2::AbstractMatrix) begin
    @ensures r -> r == true
end

function law_matrix_function_identities(A::AbstractMatrix; tol::Real=1e-6)
    n = size(A, 1)
    In = Matrix{eltype(A)}(I, n, n)
    ok_exp_log = isapprox(exp(log(A)), A; atol=tol, rtol=tol)
    ok_sqrt = isapprox(sqrt(A)^2, A; atol=tol, rtol=tol)
    ok_pow0 = (A^0 == In)
    ok_powm1 = isapprox(A^(-1), inv(A); atol=tol, rtol=tol)
    ok_pow_add = isapprox(A^3, A^1 * A^2; atol=tol, rtol=tol)
    ok_cis = isapprox(cis(A), exp(im * A); atol=tol, rtol=tol)
    ok_trig = isapprox(sin(A)^2 + cos(A)^2, In; atol=tol, rtol=tol)
    ok_pinv = isapprox(A * pinv(A) * A, A; atol=tol, rtol=tol)
    ok_cond = isapprox(cond(A, 2), opnorm(A, 2) * opnorm(inv(A), 2); atol=tol, rtol=tol)
    ok_tr = isapprox(tr(A), sum(eigvals(A)); atol=tol, rtol=tol)
    ok_det = isapprox(det(A), prod(eigvals(A)); atol=tol, rtol=tol)
    ok_rank = (rank(A) == n)
    return ok_exp_log && ok_sqrt && ok_pow0 && ok_powm1 && ok_pow_add &&
           ok_cis && ok_trig && ok_pinv && ok_cond && ok_tr && ok_det && ok_rank
end
@contract law_matrix_function_identities(A::AbstractMatrix) begin
    @requires size(A, 1) == size(A, 2)
    @ensures r -> r == true
end

function law_dot_cross_kron_identities(u::AbstractVector, v::AbstractVector, A::AbstractMatrix, B::AbstractMatrix; tol::Real=1e-7)
    ok_dot = isapprox(dot(u, v), conj(dot(v, u)); atol=tol, rtol=tol) &&
             isapprox(real(dot(u, u)), norm(u)^2; atol=tol, rtol=tol)
    ok_cross = (length(u) == 3 && length(v) == 3) ?
               (isapprox(cross(u, v), -cross(v, u); atol=tol, rtol=tol) &&
                isapprox(dot(conj(u), cross(u, v)), 0.0; atol=tol, rtol=tol)) : true
    ok_kron = isapprox(tr(kron(A, B)), tr(A) * tr(B); atol=tol, rtol=tol) &&
              isapprox(det(kron(A, B)), det(A)^size(B, 1) * det(B)^size(A, 1); atol=tol, rtol=tol)
    return ok_dot && ok_cross && ok_kron
end
@contract law_dot_cross_kron_identities(u::AbstractVector, v::AbstractVector, A::AbstractMatrix, B::AbstractMatrix) begin
    @requires length(u) == length(v)
    @requires size(A, 1) == size(A, 2) && size(B, 1) == size(B, 2)
    @ensures r -> r == true
end

function law_aliasing_mul_ldiv_rdiv(A::Matrix{Float64}, B::Matrix{Float64}; tol::Real=1e-7)
    # In-place `mul!`, `ldiv!`, and `rdiv!` must either compute the exact result
    # or safely reject aliased operands with `ArgumentError` (never silently corrupt).
    mul1_ok = try
        A1 = copy(A); mul!(A1, A1, B); isapprox(A1, A * B; atol=tol)
    catch e
        e isa ArgumentError
    end
    mul2_ok = try
        A2 = copy(A); mul!(A2, B, A2); isapprox(A2, B * A; atol=tol)
    catch e
        e isa ArgumentError
    end
    ldiv_ok = try
        A3 = copy(A); ldiv!(UpperTriangular(A3), A3); isapprox(A3, UpperTriangular(A) \ A; atol=tol)
    catch e
        e isa ArgumentError
    end
    rdiv_ok = try
        A4 = copy(A); rdiv!(A4, UpperTriangular(A4)); isapprox(A4, A / UpperTriangular(A); atol=tol)
    catch e
        e isa ArgumentError
    end
    return mul1_ok && mul2_ok && ldiv_ok && rdiv_ok
end
@contract law_aliasing_mul_ldiv_rdiv(A::Matrix{Float64}, B::Matrix{Float64}) begin
    @requires size(A, 1) == size(A, 2) == size(B, 1) == size(B, 2)
    @ensures r -> r == true
end

# ============================================================================
# Part 2: SparseArrays & SuiteSparse Homomorphism Law Helpers + `@contract`
# ============================================================================

function law_sparse_unary_homomorphism(op, S::AbstractArray; tol::Real=1e-7)
    rS = op(S)
    rM = op(collect(S))
    if rS isa Number && rM isa Number
        return isequal(rS, rM) || isapprox(rS, rM; atol=tol, rtol=tol)
    elseif rS isa Bool && rM isa Bool
        return rS == rM
    else
        return size(rS) == size(rM) && isapprox(collect(rS), collect(rM); atol=tol, rtol=tol)
    end
end
@contract law_sparse_unary_homomorphism(op, S::AbstractArray) begin
    @ensures r -> r == true
end

function law_sparse_binary_homomorphism(op, S1::AbstractArray, S2::AbstractArray; tol::Real=1e-7)
    rS = op(S1, S2)
    rM = op(collect(S1), collect(S2))
    if rS isa Number && rM isa Number
        return isapprox(rS, rM; atol=tol, rtol=tol)
    else
        return size(rS) == size(rM) && isapprox(collect(rS), collect(rM); atol=tol, rtol=tol)
    end
end
@contract law_sparse_binary_homomorphism(op, S1::AbstractArray, S2::AbstractArray) begin
    @ensures r -> r == true
end

function law_sparse_findnz_dropzeros_roundtrip(S::SparseMatrixCSC)
    I, J, V = findnz(S)
    S_rec = sparse(I, J, V, size(S)...)
    S_dz = dropzeros(S)
    S_dz_ip = dropzeros!(copy(S))
    return Matrix(S_rec) == Matrix(S) &&
           Matrix(S_dz) == Matrix(S) &&
           Matrix(S_dz_ip) == Matrix(S) &&
           nnz(S_dz) == nnz(S_dz_ip) &&
           all(!iszero, nonzeros(S_dz))
end
@contract law_sparse_findnz_dropzeros_roundtrip(S::SparseMatrixCSC) begin
    @ensures r -> r == true
end

function law_suitesparse_factorizations(S::SparseMatrixCSC, b::AbstractVector; tol::Real=1e-7)
    M = Matrix(S)
    x_ref = M \ b
    Flu = lu(S)
    Fqr = qr(S)
    Fch = cholesky(S)
    Fld = ldlt(S)
    return isapprox(Flu \ b, x_ref; atol=tol) &&
           isapprox(Fqr \ b, x_ref; atol=tol) &&
           isapprox(Fch \ b, x_ref; atol=tol) &&
           isapprox(Fld \ b, x_ref; atol=tol) &&
           isapprox(det(Flu), det(M); atol=tol) &&
           isapprox(det(Fch), det(M); atol=tol) &&
           isapprox(det(Fld), det(M); atol=tol) &&
           isapprox(logdet(Fch), logdet(M); atol=tol) &&
           isapprox(logdet(Fld), logdet(M); atol=tol)
end
@contract law_suitesparse_factorizations(S::SparseMatrixCSC, b::AbstractVector) begin
    @requires size(S, 1) == size(S, 2) == length(b)
    @ensures r -> r == true
end

# ============================================================================
# Part 3: Dates Algebraic, Calendar & Roundtrip Law Helpers + `@contract`
# ============================================================================

function law_dates_arithmetic_inverse(d::Dates.TimeType, p::Dates.Period)
    return (d + p) - p == d
end
@contract law_dates_arithmetic_inverse(d::Dates.TimeType, p::Dates.Period) begin
    @ensures r -> r == true
end

function law_dates_difference_identity(d1::Dates.TimeType, d2::Dates.TimeType)
    return d1 + (d2 - d1) == d2
end
@contract law_dates_difference_identity(d1::Dates.TimeType, d2::Dates.TimeType) begin
    @ensures r -> r == true
end

function law_dates_compound_comm_and_canon(p1::Dates.Period, p2::Dates.Period, dt::DateTime)
    cp1 = p1 + p2
    cp2 = p2 + p1
    c1 = Dates.canonicalize(cp1)
    c2 = Dates.canonicalize(c1)
    return cp1 == cp2 && c1 == c2 && (dt + cp1 == dt + c1)
end
@contract law_dates_compound_comm_and_canon(p1::Dates.Period, p2::Dates.Period, dt::DateTime) begin
    @ensures r -> r == true
end

function law_dates_format_parse_roundtrip(x::Dates.TimeType, df::DateFormat)
    s = Dates.format(x, df)
    return parse(typeof(x), s, df) == x
end
@contract law_dates_format_parse_roundtrip(x::Dates.TimeType, df::DateFormat) begin
    @ensures r -> r == true
end

function law_dates_floor_ceil_trunc_ordering(x::Dates.TimeType, p::Dates.Period, P::Type)
    fl = floor(x, p)
    cl = ceil(x, p)
    rd = round(x, p)
    tr = trunc(x, P)
    return fl <= x <= cl && fl <= rd <= cl && floor(fl, p) == fl && ceil(cl, p) == cl &&
           tr == floor(x, P(1))
end
@contract law_dates_floor_ceil_trunc_ordering(x::Dates.TimeType, p::Dates.Period, P::Type) begin
    @ensures r -> r == true
end

function law_dates_calendar_boundaries(d::Date)
    pairs = (
        (firstdayofweek, lastdayofweek),
        (firstdayofmonth, lastdayofmonth),
        (firstdayofquarter, lastdayofquarter),
        (firstdayofyear, lastdayofyear),
    )
    for (ffn, lfn) in pairs
        f = ffn(d); l = lfn(d)
        (f <= d <= l && ffn(f) == f && lfn(l) == l && ffn(l) == f && lfn(f) == l) || return false
    end
    return true
end
@contract law_dates_calendar_boundaries(d::Date) begin
    @ensures r -> r == true
end

function law_dates_adjusters_consistency(d::Date, dow::Int)
    n_excl = tonext(d, dow; same=false)
    n_incl = tonext(d, dow; same=true)
    p_excl = toprev(d, dow; same=false)
    p_incl = toprev(d, dow; same=true)
    tf = tofirst(d, dow; of=Month)
    tl = tolast(d, dow; of=Month)
    return n_excl > d && dayofweek(n_excl) == dow &&
           n_incl >= d && dayofweek(n_incl) == dow &&
           p_excl < d && dayofweek(p_excl) == dow &&
           p_incl <= d && dayofweek(p_incl) == dow &&
           firstdayofmonth(d) <= tf <= tl <= lastdayofmonth(d) &&
           dayofweek(tf) == dow && dayofweek(tl) == dow
end
@contract law_dates_adjusters_consistency(d::Date, dow::Int) begin
    @requires 1 <= dow <= 7
    @ensures r -> r == true
end

# ============================================================================
# Part 4: Encoding, Serialization, Crypto, Unicode, Stats & Random Law Helpers
# ============================================================================

function law_serialization_roundtrip(x)
    io = IOBuffer()
    serialize(io, x)
    seekstart(io)
    y = deserialize(io)
    return typeof(y) == typeof(x) && isequal(y, x)
end
@contract law_serialization_roundtrip(x) begin
    @ensures r -> r == true
end

function law_base64_oneshot_and_streaming(data::Vector{UInt8})
    enc = base64encode(data)
    dec = base64decode(enc)
    io = IOBuffer()
    ep = Base64EncodePipe(io)
    for i in 1:7:length(data)
        write(ep, data[i:min(i + 6, length(data))])
    end
    close(ep)
    enc_s = String(take!(io))
    dec_s = read(Base64DecodePipe(IOBuffer(enc_s)))
    return dec == data && enc_s == enc && dec_s == data
end
@contract law_base64_oneshot_and_streaming(data::Vector{UInt8}) begin
    @ensures r -> r == true
end

function law_toml_roundtrip(d::Dict)
    s = sprint(TOML.print, d)
    d2 = TOML.parse(s)
    return isequal(d2, d)
end
@contract law_toml_roundtrip(d::Dict) begin
    @ensures r -> r == true
end

function law_delimitedfiles_roundtrip(A::AbstractMatrix, delim::Char)
    s = sprint(io -> writedlm(io, A, delim))
    B = readdlm(IOBuffer(s), delim, eltype(A))
    return size(B) == size(A) && isequal(B, A)
end
@contract law_delimitedfiles_roundtrip(A::AbstractMatrix, delim::Char) begin
    @requires !isempty(A)
    @ensures r -> r == true
end

function law_sha_streaming_vs_oneshot(oneshot, CTX::Type, data::Vector{UInt8}, chunk::Int)
    ref = oneshot(data)
    ctx = CTX()
    for i in 1:chunk:length(data)
        SHA.update!(ctx, data[i:min(i + chunk - 1, length(data))])
    end
    return SHA.digest!(ctx) == ref
end
@contract law_sha_streaming_vs_oneshot(oneshot, CTX::Type, data::Vector{UInt8}, chunk::Int) begin
    @requires chunk >= 1
    @ensures r -> r == true
end

function law_hmac_rfc2104_consistency(hfn, sfn, blk::Int, key::Vector{UInt8}, msg::Vector{UInt8})
    got = hfn(key, msg)
    k = length(key) > blk ? sfn(key) : copy(key)
    append!(k, zeros(UInt8, blk - length(k)))
    expected = sfn(vcat(k .⊻ 0x5c, sfn(vcat(k .⊻ 0x36, msg))))
    return got == expected
end
@contract law_hmac_rfc2104_consistency(hfn, sfn, blk::Int, key::Vector{UInt8}, msg::Vector{UInt8}) begin
    @requires blk >= 1
    @ensures r -> r == true
end

function law_crc32c_streaming_composition(a::Vector{UInt8}, b::Vector{UInt8})
    return crc32c(vcat(a, b)) == crc32c(b, crc32c(a))
end
@contract law_crc32c_streaming_composition(a::Vector{UInt8}, b::Vector{UInt8}) begin
    @ensures r -> r == true
end

function law_unicode_normalize_and_graphemes(s::AbstractString)
    norm_ok = all(form -> begin
        n1 = Unicode.normalize(s, form)
        Unicode.normalize(n1, form) == n1
    end, (:NFC, :NFD, :NFKC, :NFKD))
    gs = collect(Unicode.graphemes(s))
    graph_ok = (join(gs) == s) && (length(Unicode.graphemes(s)) == length(gs))
    tw_ok = all(c -> !isprint(c) || textwidth(c) >= 0, s)
    return norm_ok && graph_ok && tw_ok
end
@contract law_unicode_normalize_and_graphemes(s::AbstractString) begin
    @ensures r -> r == true
end

function law_statistics_algebraic_identities(x::AbstractVector{Float64}, y::AbstractVector{Float64}, a::Float64, b::Float64; tol::Real=1e-9)
    ok_std_var = isapprox(std(x)^2, var(x); atol=tol, rtol=tol)
    ok_var_cov = isapprox(var(x), cov(x, x); atol=tol, rtol=tol)
    ok_cor = isapprox(cor(x, y), cov(x, y) / (std(x) * std(y)); atol=tol, rtol=tol)
    ok_med = isapprox(quantile(x, 0.5), median(x); atol=tol, rtol=tol)
    ok_mono = issorted(quantile(x, [0.0, 0.25, 0.5, 0.75, 1.0]))
    z = a .* x .+ b
    ok_aff_mean = isapprox(mean(z), a * mean(x) + b; atol=tol, rtol=tol)
    ok_aff_var = isapprox(var(z), a^2 * var(x); atol=tol, rtol=tol)
    return ok_std_var && ok_var_cov && ok_cor && ok_med && ok_mono && ok_aff_mean && ok_aff_var
end
@contract law_statistics_algebraic_identities(x::AbstractVector{Float64}, y::AbstractVector{Float64}, a::Float64, b::Float64) begin
    @requires length(x) == length(y) && length(x) >= 2
    @ensures r -> r == true
end

function law_random_determinism_and_perms(mk_rng, n::Int)
    r1 = mk_rng(); r2 = copy(r1); r3 = deepcopy(r1)
    a1 = rand(r1, Float64, n); a2 = rand(r2, Float64, n); a3 = rand(r3, Float64, n)
    det_ok = (a1 == a2 == a3)
    ra = mk_rng(); rb = copy(ra)
    v1 = rand(ra, Float64, n)
    v2 = Vector{Float64}(undef, n)
    rand!(rb, v2)
    randip_ok = (v1 == v2)
    p = randperm(r1, n)
    c = randcycle(r1, n)
    v = collect(1:n)
    sv = shuffle(r1, v)
    perm_ok = isperm(p) && length(p) == n && isperm(c) && length(c) == n && sort(sv) == v
    return det_ok && randip_ok && perm_ok
end
@contract law_random_determinism_and_perms(mk_rng, n::Int) begin
    @requires n >= 0
    @ensures r -> r == true
end

# ============================================================================
# Part 5: Stage 1 Statically Verified Multi-Function Stdlib Kernels
# (`@contract`, `@axiom`, `@modifies`, `@old`, `Contracts.disjoint`, `ContractsPass`)
# ============================================================================

# --- 5A. Multi-function LinearAlgebra / SparseArrays / Streaming container framing ---

@noinline function la_push_pivot!(pivots::Vector{Int}, k::Int)
    push!(pivots, k)
    return nothing
end
@contract la_push_pivot!(pivots::Vector{Int}, k::Int) begin
    @modifies pivots
    @ensures length(pivots) == @old(length(pivots)) + 1
    @ensures !isempty(pivots)
end

@noinline function la_pop_pivot!(pivots::Vector{Int})
    return pop!(pivots)
end
@axiom la_pop_pivot!(pivots::Vector{Int}) begin
    @requires !isempty(pivots)
    @modifies pivots
    @ensures length(pivots) == @old(length(pivots)) - 1
end

# Composed pivot-stack roundtrip: push then pop preserves length
function la_pivot_roundtrip(pivots::Vector{Int}, k::Int)
    la_push_pivot!(pivots, k)
    return la_pop_pivot!(pivots)
end
@contract la_pivot_roundtrip(pivots::Vector{Int}, k::Int) begin
    @ensures length(pivots) == @old(length(pivots))
end

# Disjoint row/col pivot buffers (e.g. LU row/col permutation stacks):
# modifying `col_piv` preserves `row_piv` non-emptiness via `Contracts.disjoint`!
function la_disjoint_pivot_pair(row_piv::Vector{Int}, col_piv::Vector{Int}, r::Int, c::Int)
    la_push_pivot!(row_piv, r)
    la_push_pivot!(col_piv, c)
    return la_pop_pivot!(row_piv)
end
@contract la_disjoint_pivot_pair(row_piv::Vector{Int}, col_piv::Vector{Int}, r::Int, c::Int) begin
    @requires disjoint(row_piv, col_piv)
    @ensures length(row_piv) == @old(length(row_piv))
    @ensures length(col_piv) == @old(length(col_piv)) + 1
end

# Negative soundness counterpart: without `disjoint(row_piv, col_piv)`, framing MUST NOT prove!
function la_aliased_pivot_pair(row_piv::Vector{Int}, col_piv::Vector{Int}, r::Int, c::Int)
    la_push_pivot!(row_piv, r)
    la_push_pivot!(col_piv, c)
    return la_pop_pivot!(row_piv)
end

# Negative soundness counterpart: bogus `@modifies row_piv` while mutating `col_piv` MUST fail!
function la_bogus_modifies!(row_piv::Vector{Int}, col_piv::Vector{Int}, c::Int)
    la_push_pivot!(col_piv, c)
    return nothing
end
@contract la_bogus_modifies!(row_piv::Vector{Int}, col_piv::Vector{Int}, c::Int) begin
    @modifies row_piv
end

# Multi-function SparseArrays CSC paired `(rowval, nzval)` builder with `Contracts.disjoint`!
@noinline function sp_push_row!(rowval::Vector{Int}, r::Int)
    push!(rowval, r)
    return nothing
end
@contract sp_push_row!(rowval::Vector{Int}, r::Int) begin
    @modifies rowval
    @ensures length(rowval) == @old(length(rowval)) + 1
    @ensures !isempty(rowval)
end

@noinline function sp_push_val!(nzval::Vector{Float64}, v::Float64)
    push!(nzval, v)
    return nothing
end
@contract sp_push_val!(nzval::Vector{Float64}, v::Float64) begin
    @modifies nzval
    @ensures length(nzval) == @old(length(nzval)) + 1
    @ensures !isempty(nzval)
end

function sp_append_two_entries!(rowval::Vector{Int}, nzval::Vector{Float64}, r1::Int, v1::Float64, r2::Int, v2::Float64)
    sp_push_row!(rowval, r1)
    sp_push_val!(nzval, v1)
    sp_push_row!(rowval, r2)
    sp_push_val!(nzval, v2)
    return nothing
end
@contract sp_append_two_entries!(rowval::Vector{Int}, nzval::Vector{Float64}, r1::Int, v1::Float64, r2::Int, v2::Float64) begin
    @requires disjoint(rowval, nzval)
    @ensures length(rowval) == @old(length(rowval)) + 2
    @ensures length(nzval) == @old(length(nzval)) + 2
end

# Multi-function Crypto/Encoding streaming byte buffer pipeline with `@modifies`, `@old`, `disjoint`!
@noinline function buf_write_byte!(buf::Vector{UInt8}, b::UInt8)
    push!(buf, b)
    return nothing
end
@contract buf_write_byte!(buf::Vector{UInt8}, b::UInt8) begin
    @modifies buf
    @ensures length(buf) == @old(length(buf)) + 1
    @ensures !isempty(buf)
end

@noinline function buf_pop_byte!(buf::Vector{UInt8})
    return pop!(buf)
end
@axiom buf_pop_byte!(buf::Vector{UInt8}) begin
    @requires !isempty(buf)
    @modifies buf
    @ensures length(buf) == @old(length(buf)) - 1
end

function buf_stream_roundtrip_pair!(enc::Vector{UInt8}, dec::Vector{UInt8}, b1::UInt8, b2::UInt8)
    buf_write_byte!(enc, b1)
    buf_write_byte!(enc, b2)
    x = buf_pop_byte!(enc)
    buf_write_byte!(dec, x)
    y = buf_pop_byte!(enc)
    buf_write_byte!(dec, y)
    return nothing
end
@contract buf_stream_roundtrip_pair!(enc::Vector{UInt8}, dec::Vector{UInt8}, b1::UInt8, b2::UInt8) begin
    @requires disjoint(enc, dec)
    @ensures length(enc) == @old(length(enc))
    @ensures length(dec) == @old(length(dec)) + 2
end

# --- 5B. Zero-`@inbounds` Stdlib Domain Kernels for `ContractsPass` ---

# LinearAlgebra Tridiagonal matvec `y = T * x` for `n >= 2` — ZERO `@inbounds`!
function wave6_tridiag_mul!(y::Vector{Float64}, dl::Vector{Float64}, d::Vector{Float64}, du::Vector{Float64}, x::Vector{Float64})
    n = length(d)
    y[1] = d[1] * x[1] + du[1] * x[2]
    for i in 2:(n - 1)
        y[i] = dl[i - 1] * x[i - 1] + d[i] * x[i] + du[i] * x[i + 1]
    end
    y[n] = dl[n - 1] * x[n - 1] + d[n] * x[n]
    return y
end
@contract wave6_tridiag_mul!(y::Vector{Float64}, dl::Vector{Float64}, d::Vector{Float64}, du::Vector{Float64}, x::Vector{Float64}) begin
    @requires length(d) >= 2
    @requires length(y) == length(d)
    @requires length(x) == length(d)
    @requires length(dl) == length(d) - 1
    @requires length(du) == length(d) - 1
end

function wave6_guarded_tridiag_mul!(y::Vector{Float64}, dl::Vector{Float64}, d::Vector{Float64}, du::Vector{Float64}, x::Vector{Float64})
    n = length(d)
    n >= 2 || throw(ArgumentError("tridiagonal dimension must be >= 2"))
    length(y) == n || throw(DimensionMismatch("y mismatch"))
    length(x) == n || throw(DimensionMismatch("x mismatch"))
    length(dl) == n - 1 || throw(DimensionMismatch("dl mismatch"))
    length(du) == n - 1 || throw(DimensionMismatch("du mismatch"))
    return wave6_tridiag_mul!(y, dl, d, du, x)
end

# SparseArrays CSC gather-add kernel `y[rowval[k]] += alpha * nzval[k]` — ZERO `@inbounds`!
function wave6_sp_scatter_axpy!(y::Vector{Float64}, rowval::Vector{Int}, nzval::Vector{Float64}, alpha::Float64)
    for k in eachindex(rowval, nzval)
        y[rowval[k]] += alpha * nzval[k]
    end
    return y
end
@contract wave6_sp_scatter_axpy!(y::Vector{Float64}, rowval::Vector{Int}, nzval::Vector{Float64}, alpha::Float64) begin
    @requires checkbounds(Bool, y, rowval)
end

function wave6_guarded_sp_scatter_axpy!(y::Vector{Float64}, rowval::Vector{Int}, nzval::Vector{Float64}, alpha::Float64)
    checkbounds(Bool, y, rowval) || throw(BoundsError(y, rowval))
    return wave6_sp_scatter_axpy!(y, rowval, nzval, alpha)
end

# ============================================================================
# Part 6: Executable Test Suite
# ============================================================================

@testset "Wave 6E: Stdlib Multi-Function Relational Laws & Static Contracts" begin

    @testset "1. LinearAlgebra: Factorizations, Structured Homomorphisms, Matrix Functions & Aliasing" begin
        A_spd = [4.0 1.0 0.5; 1.0 5.0 1.0; 0.5 1.0 6.0]
        A_ns  = [1.0 2.0 3.0; 4.0 5.0 6.0; 7.0 8.0 10.0]
        A_c   = ComplexF64[4.0 1.0+im 0.5-0.2im; 1.0-im 5.0 1.0+0.3im; 0.5+0.2im 1.0-0.3im 6.0]
        A_rat = Rational{Int}[2 1 1//2; 1 3 1; 1//2 1 4]
        A_bf  = BigFloat[4 1 0.5; 1 5 1; 0.5 1 6]
        A_f16 = Float16[4 1 0.5; 1 5 1; 0.5 1 6]
        A_32  = [1.0 2.0; 3.0 4.0; 5.0 7.0]
        b3 = [1.0, 2.0, 3.0]
        bc3 = ComplexF64[1+im, 2-im, 3+0.5im]

        # Factorization laws across real, complex, rational, BigFloat, Float16, rectangular
        @test law_lu_reconstruction_and_solve(A_spd, b3)
        @test law_lu_reconstruction_and_solve(A_ns, b3)
        @test law_lu_reconstruction_and_solve(A_c, bc3)
        @test law_lu_reconstruction_and_solve(A_rat, Rational{Int}[1, 2, 3])
        @test law_lu_reconstruction_and_solve(A_bf, BigFloat[1, 2, 3])
        @test law_lu_reconstruction_and_solve(A_f16, Float16[1, 2, 3]; tol=5e-2)
        @test law_lu_reconstruction_and_solve(A_32, b3)

        @test law_qr_lq_reconstruction_and_solve(A_spd, b3)
        @test law_qr_lq_reconstruction_and_solve(A_ns, b3)
        @test law_qr_lq_reconstruction_and_solve(A_c, bc3)
        @test law_qr_lq_reconstruction_and_solve(A_bf, BigFloat[1, 2, 3])
        @test law_qr_lq_reconstruction_and_solve(A_32, b3)

        @test law_cholesky_reconstruction_and_solve(A_spd, b3)
        @test law_cholesky_reconstruction_and_solve(A_c, bc3)
        @test law_bunchkaufman_and_ldlt_consistency(SymTridiagonal([4.0, 5.0, 6.0], [1.0, 0.5]), b3)
        @test law_svd_eigen_schur_hessenberg(A_spd)
        @test law_svd_eigen_schur_hessenberg(A_ns)
        @test law_svd_eigen_schur_hessenberg(A_c)

        # Structured-matrix unary & binary homomorphisms
        d = [4.0, 5.0, 6.0]; du = [0.5, 0.7]; dl = [0.3, 0.4]
        structured = [
            Diagonal(d),
            Bidiagonal(d, du, :U),
            Bidiagonal(d, dl, :L),
            Tridiagonal(dl, d, du),
            SymTridiagonal(d, du),
            UpperTriangular(copy(A_spd)),
            LowerTriangular(copy(A_spd)),
            UnitUpperTriangular(copy(A_spd)),
            UnitLowerTriangular(copy(A_spd)),
            Symmetric(copy(A_spd)),
            Hermitian(copy(A_c)),
            UpperHessenberg(copy(A_spd)),
            adjoint(copy(A_ns)),
            transpose(copy(A_ns)),
        ]
        for S in structured
            for op in (det, tr, inv, norm, x -> opnorm(x, 1), x -> opnorm(x, Inf),
                       exp, issymmetric, ishermitian, istriu, istril, isdiag)
                @test law_structured_unary_homomorphism(op, S)
            end
            @test law_structured_binary_homomorphism(*, S, S)
            @test law_structured_binary_homomorphism(\, S, S)
            @test law_structured_binary_homomorphism(/, S, S)
        end
        @test law_structured_binary_homomorphism(kron, Diagonal([2.0, 3.0]), Bidiagonal([1.0, 2.0], [0.5], :U))
        @test law_structured_binary_homomorphism(kron, Diagonal([2.0, 3.0]), Tridiagonal([0.2], [1.0, 2.0], [0.5]))

        # Matrix function, dot/cross/kron, and aliasing laws
        @test law_matrix_function_identities(A_spd)
        @test law_matrix_function_identities(A_c)
        @test law_dot_cross_kron_identities([1.0, 2.0, 3.0], [4.0, -5.0, 6.0], A_spd, A_ns)
        @test law_dot_cross_kron_identities(bc3, ComplexF64[2-im, 1+2im, -1+im], A_c, A_c)
        @test law_aliasing_mul_ldiv_rdiv(A_spd, A_ns)

        # Documented Wave 6E LinearAlgebra bug regressions (live-verified bugs)
        @test_throws ArgumentError Symmetric([2.0 1.0; 1.0 3.0]) \ (2.0I)
        @test_throws ArgumentError (2.0I) / Symmetric([2.0 1.0; 1.0 3.0])
        @test_throws ArgumentError UnitUpperTriangular([1.0 2.0; 0.0 1.0]) \ (2.0I)
        @test_throws DimensionMismatch Matrix(svd(zeros(0, 3)))
        @test_throws BoundsError rank(svd(zeros(0, 0)))
        @test !isperm(qr(zeros(Float64, 0, 3), ColumnNorm()).p)
        @test_throws BoundsError kron(Diagonal([2.0]), Bidiagonal([3.0], Float64[], :U))
        @test_throws ArgumentError sin(UnitUpperTriangular([1.0;;]))
        @test_throws ArgumentError tril(Diagonal(Float64[]))
        @test_throws ArgumentError triu(Diagonal(Float64[]))
    end

    @testset "2. SparseArrays & SuiteSparse: Homomorphism & Factorization Laws" begin
        S_sz = sparse([1, 2, 3, 1, 2], [1, 2, 3, 2, 1], [4.0, 5.0, 6.0, 0.0, -0.0], 3, 3)
        S_spd = sparse([4.0 1.0 0.0; 1.0 5.0 1.0; 0.0 1.0 6.0])
        S_c = sparse(ComplexF64[4.0 1.0+im 0.0; 1.0-im 5.0 1.0; 0.0 1.0 6.0])
        S_bool = sparse([1, 2, 3, 1], [1, 2, 3, 2], [true, false, true, false], 3, 3)
        S_i32 = SparseMatrixCSC{Float64, Int32}(S_spd)
        S_u32 = SparseMatrixCSC{Float64, UInt32}(S_spd)
        sv = SparseVector(5, [1, 3, 5], [2.0, 0.0, -3.5])

        for S in (S_sz, S_spd, S_c, S_i32, S_u32)
            @test law_sparse_findnz_dropzeros_roundtrip(S)
            for op in (permutedims, transpose, adjoint, tril, triu, diag,
                       sum, x -> sum(x, dims=1), x -> sum(x, dims=2),
                       norm, x -> opnorm(x, 1), x -> opnorm(x, Inf),
                       x -> map(z -> 2z, x), x -> x .* 3.0)
                @test law_sparse_unary_homomorphism(op, S)
            end
            @test Matrix(permute(S, [3, 1, 2], [2, 3, 1])) == Matrix(S)[[3, 1, 2], [2, 3, 1]]
            @test law_sparse_binary_homomorphism(+, S, S)
            @test law_sparse_binary_homomorphism(*, S, S)
            @test law_sparse_binary_homomorphism(vcat, S, S)
            @test law_sparse_binary_homomorphism(hcat, S, S)
            @test law_sparse_binary_homomorphism(kron, S, S)
            @test Matrix([S S; S S]) == [Matrix(S) Matrix(S); Matrix(S) Matrix(S)]
        end

        for op in (sum, maximum, minimum, x -> x .| false, x -> x .& true)
            @test law_sparse_unary_homomorphism(op, S_bool)
        end
        @test Vector(dropzeros(sv)) == Vector(sv) && all(!iszero, nonzeros(dropzeros(sv)))
        for op in (sum, maximum, minimum, norm, x -> 2.0 .* x)
            @test law_sparse_unary_homomorphism(op, sv)
        end
        @test law_sparse_binary_homomorphism(+, sv, sv)
        @test law_sparse_binary_homomorphism(dot, sv, sv)

        # In-place mul! and ldiv! consistency
        x = [1.0, 2.0, 3.0]
        y = zeros(3)
        mul!(y, S_spd, x)
        @test isapprox(y, Matrix(S_spd) * x; atol=1e-12)
        y2 = copy(x)
        ldiv!(lu(S_spd), y2)
        @test isapprox(y2, Matrix(S_spd) \ x; atol=1e-12)

        # SuiteSparse factorizations
        @test law_suitesparse_factorizations(S_spd, x)
        @test law_suitesparse_factorizations(S_c, ComplexF64[1+im, 2-im, 3+0im])
        @test law_suitesparse_factorizations(S_i32, x)
    end

    @testset "3. Dates: Algebraic, CompoundPeriod, Calendar & Format/Parse Laws" begin
        for d in (Date(2024, 2, 29), Date(2000, 1, 1), Date(-44, 3, 15))
            for p in (Day(1), Day(-7), Week(5))
                @test law_dates_arithmetic_inverse(d, p)
            end
            @test law_dates_calendar_boundaries(d)
            for dow in 1:7
                @test law_dates_adjusters_consistency(d, dow)
            end
        end
        for dt in (DateTime(2024, 2, 29, 23, 59, 59, 999), DateTime(-100, 6, 15, 12, 30, 45, 500))
            for p in (Millisecond(1), Second(37), Minute(90), Hour(25), Day(7))
                @test law_dates_arithmetic_inverse(dt, p)
            end
        end
        for t in (Time(0, 0, 0), Time(12, 34, 56, 789, 123, 456))
            for p in (Nanosecond(1), Microsecond(500), Millisecond(250), Second(30))
                @test law_dates_arithmetic_inverse(t, p)
            end
        end

        @test law_dates_difference_identity(Date(-100, 5, 1), Date(2024, 2, 29))
        @test law_dates_difference_identity(DateTime(2000, 1, 1, 0, 0), DateTime(2024, 2, 29, 23, 59, 59, 999))
        @test law_dates_difference_identity(Time(1, 2, 3), Time(23, 59, 59, 999, 999, 999))

        dt_ref = DateTime(2024, 3, 15, 12, 0, 0)
        @test law_dates_compound_comm_and_canon(Year(1), Month(14), dt_ref)
        @test law_dates_compound_comm_and_canon(Day(10), Hour(-25), dt_ref)
        @test law_dates_compound_comm_and_canon(Hour(1), Minute(-90), dt_ref)

        # Format / parse roundtrips
        @test law_dates_format_parse_roundtrip(Date(2024, 2, 29), dateformat"yyyy-mm-dd")
        @test law_dates_format_parse_roundtrip(Date(2024, 2, 29), dateformat"e, dd U yyyy")
        @test law_dates_format_parse_roundtrip(Date(-44, 3, 15), dateformat"YYYY-mm-dd")
        @test law_dates_format_parse_roundtrip(DateTime(2024, 6, 15, 13, 45, 59, 123), dateformat"yyyy-mm-ddTHH:MM:SS.sss")
        @test law_dates_format_parse_roundtrip(DateTime(2024, 6, 15, 13, 45, 59, 123), dateformat"yyyy-mm-dd II:MM:SS.sss p")
        @test law_dates_format_parse_roundtrip(Time(13, 5, 9, 123), dateformat"HH:MM:SS.sss")

        # floor / ceil / round / trunc consistency
        @test law_dates_floor_ceil_trunc_ordering(Date(2024, 7, 15), Month(1), Month)
        @test law_dates_floor_ceil_trunc_ordering(Date(2024, 7, 15), Year(1), Year)
        @test law_dates_floor_ceil_trunc_ordering(Date(-10, 7, 15), Day(1), Day)
        @test law_dates_floor_ceil_trunc_ordering(Date(-10, 7, 15), Quarter(1), Quarter)
        @test law_dates_floor_ceil_trunc_ordering(DateTime(2024, 7, 15, 14, 35, 22, 500), Hour(1), Hour)
        @test law_dates_floor_ceil_trunc_ordering(Time(12, 34, 56, 789, 123, 456), Minute(1), Minute)

        # Documented Wave 6E Dates bug regression (`Quarter` missing from `coarserperiod`)
        @test Quarter(1) == Month(3)
        @test Year(1) == Quarter(4)
        @test (Year(1) - Quarter(4) == Year(0)) == false
        @test (Quarter(2) - Month(6) == Month(0)) == false
    end

    @testset "4. Serialization, Base64, TOML, DelimitedFiles, Tar, SHA/CRC32c, Unicode, Stats & Random" begin
        # Serialization roundtrips (non-segfaulting objects; OpaqueClosure & cyclic WeakKeyDict
        # are live-verified SIGSEGV bugs documented in the Wave 6E bug report)
        A_mat = collect(reshape(1:24, 4, 6))
        for obj in Any[
            view(A_mat, 2:3, 1:2:5),
            reinterpret(Float32, Int32[1, 2, 3, 4]),
            BitMatrix([true false; false true]),
            r"foo\d+"im,
            v"1.2.3-alpha.1+build.42",
            styled"{red:hello} {bold:world}",
            Memory{Int}([10, 20, 30]),
            big(10)^80,
        ]
            @test law_serialization_roundtrip(obj)
        end
        # Cyclic Vector, Cyclic Dict, IdDict, non-cyclic WeakKeyDict
        let
            cv = Any[]; push!(cv, cv)
            io = IOBuffer(); serialize(io, cv); seekstart(io); cv2 = deserialize(io)
            @test cv2[1] === cv2

            idd = IdDict{Any, Any}(); idd[idd] = :self
            io2 = IOBuffer(); serialize(io2, idd); seekstart(io2); idd2 = deserialize(io2)
            @test idd2[idd2] === :self

            k = [1, 2, 3]; wkd = WeakKeyDict(k => "val")
            io3 = IOBuffer(); serialize(io3, (k, wkd)); seekstart(io3)
            (k2, wkd2) = deserialize(io3)
            @test wkd2 isa WeakKeyDict && wkd2[k2] == "val"
        end

        # Base64
        for data in (UInt8[], UInt8[0x41], UInt8[1, 2, 3, 4, 5], collect(0x00:0xff))
            @test law_base64_oneshot_and_streaming(data)
        end

        # TOML
        @test law_toml_roundtrip(Dict("a" => 1, "b" => 2.5, "c" => "hello\nworld", "d" => true,
                                      "arr" => [Dict("x" => 1), Dict("x" => 2)],
                                      "dt" => DateTime(2024, 2, 29, 12, 34, 56, 789)))
        @test law_toml_roundtrip(Dict("nan" => NaN, "inf" => Inf, "ninf" => -Inf))

        # DelimitedFiles
        @test law_delimitedfiles_roundtrip([1.0 2.5 -0.0; NaN Inf -Inf], ',')
        @test law_delimitedfiles_roundtrip(["a,b" "c\"d"; "e\nf" "g"], ',')
        @test law_delimitedfiles_roundtrip([1 2 3; 4 5 6], '\t')

        # Tar create -> list -> extract -> tree_hash -> rewrite roundtrip
        mktempdir() do dir
            src = joinpath(dir, "src"); mkdir(src)
            write(joinpath(src, "hello.txt"), "hello world\n")
            mkdir(joinpath(src, "sub"))
            write(joinpath(src, "sub", "data.bin"), UInt8[1, 2, 3, 4])
            symlink("hello.txt", joinpath(src, "link.txt"))
            t1 = joinpath(dir, "t1.tar"); t2 = joinpath(dir, "t2.tar"); t3 = joinpath(dir, "t3.tar")
            Tar.create(src, t1)
            hdrs = Tar.list(t1)
            @test length(hdrs) >= 3
            h1 = Tar.tree_hash(t1)
            dst = joinpath(dir, "dst")
            Tar.extract(t1, dst)
            Tar.create(dst, t2)
            @test Tar.tree_hash(t2) == h1
            Tar.rewrite(t1, t3)
            @test Tar.tree_hash(t3) == h1
        end

        # SHA & CRC32c streaming consistency + HMAC RFC 2104
        payload = Vector{UInt8}(codeunits("Wave 6E streaming hash verification payload! "^15))
        for (oneshot, CTX) in ((sha1, SHA.SHA1_CTX), (sha256, SHA.SHA2_256_CTX),
                               (sha512, SHA.SHA2_512_CTX), (sha3_256, SHA.SHA3_256_CTX))
            for chunk in (1, 17, 64, 137)
                @test law_sha_streaming_vs_oneshot(oneshot, CTX, payload, chunk)
            end
        end
        @test law_hmac_rfc2104_consistency(hmac_sha1, sha1, 64, Vector{UInt8}(codeunits("secret")), payload)
        @test law_hmac_rfc2104_consistency(hmac_sha256, sha256, 64, Vector{UInt8}(codeunits("k"^80)), payload)
        @test law_hmac_rfc2104_consistency(hmac_sha512, sha512, 128, Vector{UInt8}(codeunits("key")), payload)
        @test law_crc32c_streaming_composition(payload[1:123], payload[124:end])

        # Unicode
        for s in ("café", "cafe\u0301", "ﬁle", "Å", "👨‍👩‍👧‍👦🇺🇸", "한국어", "e\u0301\u0327", "")
            @test law_unicode_normalize_and_graphemes(s)
        end

        # Statistics
        @test law_statistics_algebraic_identities([1.0, 2.0, 3.0, 4.0, 5.0], [2.0, 3.5, 2.5, 6.0, 8.0], 3.0, -7.5)
        @test law_statistics_algebraic_identities([-10.0, -2.5, 0.0, 4.5, 9.0, 12.0], [5.0, 4.0, 3.0, 2.0, 1.5, 0.0], -2.0, 1.25)

        # Random
        @test law_random_determinism_and_perms(() -> MersenneTwister(42), 20)
        @test law_random_determinism_and_perms(() -> Xoshiro(42), 20)
        # Documented Wave 6E Random bug regression (`StepRange` length overflow)
        @test_throws ArgumentError rand(Int64(-5_000_000_000_000_000_000):1:Int64(5_000_000_000_000_000_000))
    end

    @testset "5. Stage 1 Static Verification (`@modifies`, `@old`, `Contracts.disjoint`) & `ContractsPass`" begin
        # 5a. Modular framing & `@old` postcondition proofs across multi-function stdlib kernels
        @test all_proved(verify(la_push_pivot!, (Vector{Int}, Int)))
        @test all_proved(verify(la_pivot_roundtrip, (Vector{Int}, Int)))
        @test all_proved(verify(la_disjoint_pivot_pair, (Vector{Int}, Vector{Int}, Int, Int)))

        @test all_proved(verify(sp_push_row!, (Vector{Int}, Int)))
        @test all_proved(verify(sp_push_val!, (Vector{Float64}, Float64)))
        @test all_proved(verify(sp_append_two_entries!, (Vector{Int}, Vector{Float64}, Int, Float64, Int, Float64)))

        @test all_proved(verify(buf_write_byte!, (Vector{UInt8}, UInt8)))
        @test all_proved(verify(buf_stream_roundtrip_pair!, (Vector{UInt8}, Vector{UInt8}, UInt8, UInt8)))

        # Runtime sanity of verified multi-function kernels
        let rp = [10], cp = [20]
            @test la_disjoint_pivot_pair(rp, cp, 3, 4) == 3
            @test rp == [10] && cp == [20, 4]
        end
        let rv = Int[], nz = Float64[]
            sp_append_two_entries!(rv, nz, 1, 2.5, 3, 4.5)
            @test rv == [1, 3] && nz == [2.5, 4.5]
        end
        let enc = UInt8[], dec = UInt8[]
            buf_stream_roundtrip_pair!(enc, dec, 0x41, 0x42)
            @test isempty(enc) && dec == UInt8[0x42, 0x41]
        end

        # 5b. Negative soundness checks: missing `disjoint` and bogus `@modifies` MUST fail!
        @test any(o -> o.kind === :callee_requires && o.status !== :proved,
                  verify(la_aliased_pivot_pair, (Vector{Int}, Vector{Int}, Int, Int)).obligations)
        @test any(o -> o.kind === :modifies && o.status === :failed,
                  verify(la_bogus_modifies!, (Vector{Int}, Vector{Int}, Int)).obligations)

        # 5c. `ContractsPass` `@boundscheck` folding, LLVM `boundserror` elimination & dual-CI handoff
        tt_tri = (Vector{Float64}, Vector{Float64}, Vector{Float64}, Vector{Float64}, Vector{Float64})
        pub_tri, _ = code_ircode_verified(wave6_tridiag_mul!, tt_tri; interp=ContractVerifyingInterpreter())
        unchk_tri, _ = code_ircode_unchecked(wave6_tridiag_mul!, tt_tri)
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(pub_tri).bc_true >= 1
            @test count_boundschecks(unchk_tri).bc_true == 0
            @test count_boundschecks(unchk_tri).bc_false >= 10
            comp_utri = compile_unchecked(wave6_tridiag_mul!, tt_tri)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_utri.mi, comp_utri.src)))
        end

        interp_gtri = ContractVerifyingInterpreter()
        ir_gtri, _ = code_ircode_verified(wave6_guarded_tridiag_mul!, tt_tri; interp=interp_gtri)
        @test any(t -> t[1] === :wave6_tridiag_mul! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_gtri))
        @test interp_gtri.stats.dual_entry_handoffs >= 1
        comp_gtri = compile_verified(wave6_guarded_tridiag_mul!, tt_tri; interp=ContractVerifyingInterpreter())
        dl = [1.0, 2.0]; d = [4.0, 5.0, 6.0]; du = [0.5, 1.5]; x = [2.0, -1.0, 3.0]; y = zeros(3)
        @test invoke(wave6_guarded_tridiag_mul!, comp_gtri.ci, y, dl, d, du, x) == Tridiagonal(dl, d, du) * x
        @test_throws ArgumentError invoke(wave6_guarded_tridiag_mul!, comp_gtri.ci, Float64[], Float64[], Float64[], Float64[], Float64[])

        tt_sp = (Vector{Float64}, Vector{Int}, Vector{Float64}, Float64)
        pub_sp, _ = code_ircode_verified(wave6_sp_scatter_axpy!, tt_sp; interp=ContractVerifyingInterpreter())
        unchk_sp, _ = code_ircode_unchecked(wave6_sp_scatter_axpy!, tt_sp)
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(pub_sp).bc_true >= 1
            @test count_boundschecks(unchk_sp).bc_true == 0
            @test count_boundschecks(unchk_sp).bc_false >= 3
            comp_usp = compile_unchecked(wave6_sp_scatter_axpy!, tt_sp)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_usp.mi, comp_usp.src)))
        end
        interp_gsp = ContractVerifyingInterpreter()
        ir_gsp, _ = code_ircode_verified(wave6_guarded_sp_scatter_axpy!, tt_sp; interp=interp_gsp)
        @test any(t -> t[1] === :wave6_sp_scatter_axpy! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_gsp))
        @test interp_gsp.stats.dual_entry_handoffs >= 1
        comp_gsp = compile_verified(wave6_guarded_sp_scatter_axpy!, tt_sp; interp=ContractVerifyingInterpreter())
        ysp = zeros(4)
        @test invoke(wave6_guarded_sp_scatter_axpy!, comp_gsp.ci, ysp, [1, 3, 1], [2.0, 4.0, 1.0], 2.0) == [6.0, 0.0, 8.0, 0.0]
        @test_throws BoundsError invoke(wave6_guarded_sp_scatter_axpy!, comp_gsp.ci, ysp, [1, 99], [2.0, 4.0], 2.0)
    end

end

println("\nWave 6E stdlib multi-function relational laws suite completed successfully.")
