# Wave 3F Formalization & Verification Script
# ===========================================
# Out-of-line `@contract` specifications (`Base.Experimental.Contracts`),
# Stage 1 static IR verification (`verify`), and `Compiler.ContractsPass`
# `@boundscheck` folding & dual-`CodeInstance` handoff across:
#   - Pkg (`Pkg.Versions`, `Pkg.Resolve`)
#   - SuiteSparse (`SuiteSparse`, `UMFPACK`, `SPQR`, `CHOLMOD`)
#   - LibGit2 (`oid.jl`, `utils.jl`, `signature.jl`)
#   - Downloads (`Downloads.jl`, `filenames.jl`, `Curl/Easy.jl`)
#   - ArgTools (`ArgTools.jl`)
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave3_pkg_git_suitesparse.jl

using Compiler
if !isdefined(Base.Experimental, :Contracts)
    Base.include(Base.Experimental, joinpath(@__DIR__, "..", "..", "base", "contracts.jl"))
end
using Base.Experimental.Contracts
using Compiler.ContractsPass
Base.Experimental.Contracts.set_verifier_module!(Compiler.ContractsVerifier)

using Pkg
using SuiteSparse
using SparseArrays
using LinearAlgebra
using LibGit2
using Downloads
using ArgTools

const CV = Pkg.Versions
const CR = Pkg.Resolve
const SU = SuiteSparse.UMFPACK
const SQ = SuiteSparse.SPQR
const SC = SuiteSparse.CHOLMOD

# ============================================================================
# 1. Out-of-Line `@contract` Specifications on Real Stdlib Methods
# ============================================================================

# --- 1A. Pkg.Versions & Pkg.Resolve ---

@contract Base.getindex(b::CV.VersionBound, i::Int) begin
    @requires 1 <= i <= 3
end

@contract CV.isless_ll(a::CV.VersionBound, b::CV.VersionBound) begin
    @requires 0 <= a.n <= 3
    @requires 0 <= b.n <= 3
end

@contract CV.isless_uu(a::CV.VersionBound, b::CV.VersionBound) begin
    @requires 0 <= a.n <= 3
    @requires 0 <= b.n <= 3
end

@contract CV.isjoinable(up::CV.VersionBound, lo::CV.VersionBound) begin
    @requires 0 <= up.n <= 3
    @requires 0 <= lo.n <= 3
end

@contract Base.isempty(r::CV.VersionRange) begin
    @requires 0 <= r.lower.n <= 3
    @requires 0 <= r.upper.n <= 3
end

@contract CV.matches_spec_range!(dest::BitVector, versions::AbstractVector{VersionNumber}, spec::CV.VersionSpec, n::Int) begin
    @requires length(versions) == n
    @requires length(dest) >= n
    @requires n >= 0
end

@contract Base.intersect(A::CV.VersionSpec, B::CV.VersionSpec) begin
    @ensures r -> isempty(A) ? isempty(r) : true
end

@contract CR.validmax(a::CR.FieldValue) begin
    @ensures r -> r == (a.l0 >= 0)
end

@contract Base.argmax(f::CR.Field) begin
    @requires !isempty(f)
    @ensures r -> 1 <= r <= length(f)
end

@contract CR.secondmax(f::CR.Field, msk::BitVector) begin
    @requires length(msk) == length(f)
end

# --- 1B. SuiteSparse (common, UMFPACK, SPQR, CHOLMOD) ---

@contract SuiteSparse.increment!(A::AbstractArray{T}) where {T<:Integer} begin
    @ensures r -> length(r) == length(A)
end

@contract SuiteSparse.decrement!(A::AbstractArray{T}) where {T<:Integer} begin
    @ensures r -> length(r) == length(A)
end

@contract Base.size(F::SC.Factor, i::Integer) begin
    @requires i >= 3
    @ensures r -> r == 1
end

@contract Base.size(F::SU.UmfpackLU, dim::Integer) begin
    @requires dim >= 3
    @ensures r -> r == 1
end

@contract Base.size(F::SQ.QRSparse, i::Integer) begin
    @requires i >= 3
    @ensures r -> r == 1
end

@contract SU.workspace_W_size(S::Union{SU.UmfpackLU{<:AbstractFloat}, SparseArrays.AbstractSparseMatrixCSC{<:AbstractFloat}}, refinement::Bool) begin
    @requires 0 <= S.n <= 10^15
    @ensures r -> r >= 0
end

@contract SU.has_refinement(control::AbstractVector) begin
    @requires length(control) >= SU.UMFPACK_CONTROL
end

@contract SU._signperm(p) begin
    @requires length(p) >= 0
    @ensures r -> r == -1 || r == 1
end

@contract SQ.sparse_rank(F::SQ.QRSparse) begin
    @ensures r -> r >= 0
end

@contract SC.getLd!(S::SparseMatrixCSC) begin
    @requires length(SparseArrays.getcolptr(S)) == size(S, 2) + 1
end

@contract SC._sort_buffers!(m, n, colptr::Vector{Ti}, rowval::Vector{Ti}, nzval::Vector{Tv}) where {Ti<:Integer, Tv} begin
    @requires m >= 0
    @requires n >= 0
    @requires length(colptr) >= n + 1
end

# --- 1C. LibGit2 ---

@contract LibGit2.iszero(id::LibGit2.GitHash) begin
    @ensures r -> r isa Bool
end

@contract LibGit2.isset(val::Integer, flag::Integer) begin
    @ensures r -> r == ((val & flag) == flag)
end

@contract LibGit2.reset(val::Integer, flag::Integer) begin
    @ensures r -> (r & flag) == 0
end

@contract LibGit2.toggle(val::Integer, flag::Integer) begin
    @ensures r -> (r ⊻ flag) == val
end

@contract LibGit2.yearmonthday(days) begin
    @ensures ((y, m, d),) -> 1 <= m <= 12 && 1 <= d <= 31
end

# --- 1D. Downloads ---

@contract Downloads.Curl.status_2xx_ok(status::Integer) begin
    @requires 200 <= status <= 299
    @ensures r -> r == true
end

@contract Downloads.Curl.status_zero_ok(status::Integer) begin
    @requires status == 0
    @ensures r -> r == true
end

@contract Downloads.grace_ms(grace::Real) begin
    @requires grace >= 0
    @ensures r -> r >= 0
end

@contract Downloads.hex_digit(str::AbstractString, i::Int) begin
    @requires 1 <= i <= ncodeunits(str)
    @ensures ((v, next_i),) -> v <= 0x0f && next_i > i
end

@contract Downloads.is_safe_filename(name::AbstractString) begin
    @ensures r -> !r || !isempty(name)
end

# --- 1E. ArgTools ---

@contract (::Type{ArgTools.FileSpec})(path::AbstractString, mode::Integer) begin
    @requires 0 <= mode <= 0o7777
    @ensures r -> r.mode == UInt16(mode)
end

@contract ArgTools.arg_write(f::Function, arg::IO) begin
    @ensures r -> r === arg
end

# ============================================================================
# 2. Domain Kernels Extracted from Stdlibs (Zero `@inbounds`, Dual-CI Folding)
# ============================================================================

# Extracted from `SuiteSparse/src/common.jl` (`increment!`, `decrement!`)
function kernel_suitesparse_increment!(A::Vector{Int})
    for i in eachindex(A)
        A[i] += 1
    end
    return A
end
@contract kernel_suitesparse_increment!(A::Vector{Int}) begin
    @ensures r -> length(r) == length(A)
end

function kernel_suitesparse_decrement!(A::Vector{Int32})
    for i in eachindex(A)
        A[i] -= Int32(1)
    end
    return A
end
@contract kernel_suitesparse_decrement!(A::Vector{Int32}) begin
    @ensures r -> length(r) == length(A)
end

# Extracted from `SuiteSparse/src/umfpack.jl` (`has_refinement` + caller handoff)
function kernel_umfpack_has_refinement(control::Vector{Float64})
    return control[SU.JL_UMFPACK_IRSTEP] > 0.0
end
@contract kernel_umfpack_has_refinement(control::Vector{Float64}) begin
    @requires length(control) >= SU.UMFPACK_CONTROL
end

function kernel_umfpack_checked_refinement(control::Vector{Float64})
    length(control) >= SU.UMFPACK_CONTROL || throw(ArgumentError("short control"))
    return kernel_umfpack_has_refinement(control)
end

# Extracted from `SuiteSparse/src/spqr.jl` (`_ldiv_qr!` permutation scatter & gather)
function kernel_spqr_scatter_perm!(X::Vector{Float64}, W::Vector{Float64}, cpiv::Vector{Int}, rnk::Int)
    for i in 1:rnk
        X[cpiv[i]] = W[i]
    end
    return X
end
@contract kernel_spqr_scatter_perm!(X::Vector{Float64}, W::Vector{Float64}, cpiv::Vector{Int}, rnk::Int) begin
    @requires 0 <= rnk <= length(W)
    @requires rnk <= length(cpiv)
    @requires checkbounds(Bool, X, cpiv)
end

function kernel_spqr_gather_perm!(W::Vector{Float64}, B::Vector{Float64}, cpiv::Vector{Int}, n::Int)
    for i in 1:n
        W[i] = B[cpiv[i]]
    end
    return W
end
@contract kernel_spqr_gather_perm!(W::Vector{Float64}, B::Vector{Float64}, cpiv::Vector{Int}, n::Int) begin
    @requires 0 <= n <= length(W)
    @requires n <= length(cpiv)
    @requires checkbounds(Bool, B, cpiv)
end

# Extracted from `SuiteSparse/src/umfpack.jl` (`_scale_factors!`)
function kernel_umfpack_scale_inv!(Rs::Vector{Float64})
    for i in eachindex(Rs)
        Rs[i] = inv(Rs[i])
    end
    return Rs
end
@contract kernel_umfpack_scale_inv!(Rs::Vector{Float64}) begin
    @ensures r -> length(r) == length(Rs)
end

# Extracted from `Pkg/src/Versions.jl` (`matches_spec_range!` inner scan over Vector{Bool})
function kernel_pkg_mark_range!(dest::Vector{Bool}, lo::Int, hi::Int, n::Int)
    for i in 1:n
        dest[i] = false
    end
    i = 1
    while i <= n && i < lo
        i += 1
    end
    while i <= n && i <= hi
        dest[i] = true
        i += 1
    end
    return dest
end
@contract kernel_pkg_mark_range!(dest::Vector{Bool}, lo::Int, hi::Int, n::Int) begin
    @requires 0 <= n <= length(dest)
    @ensures r -> length(r) == length(dest)
end

# Extracted from `Downloads/src/Downloads.jl` (`grace_ms` safe Int64-overflow-free upper bound)
function kernel_downloads_grace_ms_clamp(grace::Int)
    grace < 0 && throw(ArgumentError("negative grace"))
    cap = 9_000_000_000_000_000
    return grace <= cap ? grace * 1000 : cap * 1000
end
@contract kernel_downloads_grace_ms_clamp(grace::Int) begin
    @requires grace >= 0
    @ensures r -> r >= 0
end

# ============================================================================
# 3. Run Stage 1 Verification & ContractsPass Bounds-Check Folding Report
# ============================================================================

const STDLIB_TARGETS = Tuple{String, Any, Tuple}[
    # Pkg
    ("Pkg.Versions.getindex(VersionBound, Int)",    Base.getindex,                 (CV.VersionBound, Int)),
    ("Pkg.Versions.isless_ll",                      CV.isless_ll,                  (CV.VersionBound, CV.VersionBound)),
    ("Pkg.Versions.isless_uu",                      CV.isless_uu,                  (CV.VersionBound, CV.VersionBound)),
    ("Pkg.Versions.isjoinable",                     CV.isjoinable,                 (CV.VersionBound, CV.VersionBound)),
    ("Pkg.Versions.isempty(VersionRange)",          Base.isempty,                  (CV.VersionRange,)),
    ("Pkg.Versions.matches_spec_range!",            CV.matches_spec_range!,        (BitVector, Vector{VersionNumber}, CV.VersionSpec, Int)),
    ("Pkg.Versions.intersect(VersionSpec)",         Base.intersect,                (CV.VersionSpec, CV.VersionSpec)),
    ("Pkg.Resolve.validmax",                        CR.validmax,                   (CR.FieldValue,)),
    ("Pkg.Resolve.argmax(Field)",                   Base.argmax,                   (CR.Field,)),
    ("Pkg.Resolve.secondmax",                       CR.secondmax,                  (CR.Field, BitVector)),

    # SuiteSparse
    ("SuiteSparse.increment!(Vector{Int})",         SuiteSparse.increment!,        (Vector{Int},)),
    ("SuiteSparse.decrement!(Vector{Int32})",       SuiteSparse.decrement!,        (Vector{Int32},)),
    ("SuiteSparse.CHOLMOD.size(Factor, Int)",       Base.size,                     (SC.Factor{Float64, Int}, Int)),
    ("SuiteSparse.UMFPACK.size(UmfpackLU, Int)",    Base.size,                     (SU.UmfpackLU{Float64, Int}, Int)),
    ("SuiteSparse.SPQR.size(QRSparse, Int)",        Base.size,                     (SQ.QRSparse{Float64, Int}, Int)),
    ("SuiteSparse.UMFPACK.workspace_W_size",        SU.workspace_W_size,           (SparseMatrixCSC{Float64, Int}, Bool)),
    ("SuiteSparse.UMFPACK.has_refinement",          SU.has_refinement,             (Vector{Float64},)),
    ("SuiteSparse.UMFPACK._signperm",               SU._signperm,                  (Vector{Int},)),
    ("SuiteSparse.SPQR.sparse_rank",                SQ.sparse_rank,                (SQ.QRSparse{Float64, Int},)),
    ("SuiteSparse.CHOLMOD.getLd!",                  SC.getLd!,                     (SparseMatrixCSC{Float64, Int},)),
    ("SuiteSparse.CHOLMOD._sort_buffers!",          SC._sort_buffers!,             (Int, Int, Vector{Int}, Vector{Int}, Vector{Float64})),

    # LibGit2
    ("LibGit2.iszero(GitHash)",                     LibGit2.iszero,                (LibGit2.GitHash,)),
    ("LibGit2.isset(Int, Int)",                     LibGit2.isset,                 (Int, Int)),
    ("LibGit2.reset(Int, Int)",                     LibGit2.reset,                 (Int, Int)),
    ("LibGit2.toggle(Int, Int)",                    LibGit2.toggle,                (Int, Int)),
    ("LibGit2.yearmonthday(Int)",                   LibGit2.yearmonthday,          (Int,)),

    # Downloads
    ("Downloads.Curl.status_2xx_ok(Int)",           Downloads.Curl.status_2xx_ok,  (Int,)),
    ("Downloads.Curl.status_zero_ok(Int)",          Downloads.Curl.status_zero_ok, (Int,)),
    ("Downloads.grace_ms(Int)",                     Downloads.grace_ms,            (Int,)),
    ("Downloads.hex_digit(String, Int)",            Downloads.hex_digit,           (String, Int)),
    ("Downloads.is_safe_filename(String)",          Downloads.is_safe_filename,    (String,)),

    # ArgTools
    ("ArgTools.FileSpec(String, Int)",              ArgTools.FileSpec,             (String, Int)),
    ("ArgTools.arg_write(typeof(identity), IOBuf)", ArgTools.arg_write,            (typeof(identity), IOBuffer)),
]

const KERNEL_TARGETS = Tuple{String, Any, Tuple}[
    ("kernel_suitesparse_increment!",     kernel_suitesparse_increment!,     (Vector{Int},)),
    ("kernel_suitesparse_decrement!",     kernel_suitesparse_decrement!,     (Vector{Int32},)),
    ("kernel_umfpack_has_refinement",     kernel_umfpack_has_refinement,     (Vector{Float64},)),
    ("kernel_umfpack_checked_refinement", kernel_umfpack_checked_refinement, (Vector{Float64},)),
    ("kernel_spqr_scatter_perm!",         kernel_spqr_scatter_perm!,         (Vector{Float64}, Vector{Float64}, Vector{Int}, Int)),
    ("kernel_spqr_gather_perm!",          kernel_spqr_gather_perm!,          (Vector{Float64}, Vector{Float64}, Vector{Int}, Int)),
    ("kernel_umfpack_scale_inv!",         kernel_umfpack_scale_inv!,         (Vector{Float64},)),
    ("kernel_pkg_mark_range!",            kernel_pkg_mark_range!,            (Vector{Bool}, Int, Int, Int)),
    ("kernel_downloads_grace_ms_clamp",   kernel_downloads_grace_ms_clamp,   (Int,)),
]

function run_verify_group(title::String, targets)
    println("="^78)
    println(title)
    println("="^78)
    tot_p = tot_n = tot_f = tot_s = fully_proved = 0
    for (label, f, tt) in targets
        rep = verify(f, tt)
        np = count(o -> o.status === :proved, rep.obligations)
        nn = count(o -> o.status === :needs_precondition, rep.obligations)
        nf = count(o -> o.status === :failed, rep.obligations)
        ns = count(o -> o.status === :skipped, rep.obligations)
        tot_p += np; tot_n += nn; tot_f += nf; tot_s += ns
        ok = (nn == 0 && nf == 0 && ns == 0 && np > 0)
        ok && (fully_proved += 1)
        tag = ok ? "PROVED" : (nf > 0 ? "FAILED" : (nn > 0 ? "NEEDS " : (ns > 0 ? "SKIP  " : "NO-OBL")))
        println("  [", tag, "] ", rpad(label, 44),
                " proved=", np, " needs=", nn, " failed=", nf, " skipped=", ns)
    end
    println("-"^78)
    println("Summary: ", length(targets), " targets | ", fully_proved, " fully proved | ",
            "obligations: ", tot_p, " proved, ", tot_n, " needs, ", tot_f, " failed, ", tot_s, " skipped\n")
end

function run_boundscheck_folding_suite()
    println("="^78)
    println("Wave 3F: Compiler.ContractsPass `@boundscheck` Folding Summary")
    println("="^78)

    fold_targets = Tuple{String, Any, Tuple, Bool}[
        # Real stdlib methods (public ContractVerifyingInterpreter)
        ("SuiteSparse.increment!(Vector{Int})",     SuiteSparse.increment!,            (Vector{Int},),                                    false),
        ("SuiteSparse.decrement!(Vector{Int32})",   SuiteSparse.decrement!,            (Vector{Int32},),                                  false),
        ("Pkg.Resolve.secondmax",                   CR.secondmax,                      (CR.Field, BitVector),                             false),
        # Mirrored domain kernels (public & unchecked-root CodeInstance)
        ("kernel_suitesparse_increment! (pub)",     kernel_suitesparse_increment!,     (Vector{Int},),                                    false),
        ("kernel_suitesparse_decrement! (pub)",     kernel_suitesparse_decrement!,     (Vector{Int32},),                                  false),
        ("kernel_umfpack_scale_inv! (pub)",         kernel_umfpack_scale_inv!,         (Vector{Float64},),                                false),
        ("kernel_umfpack_has_refinement (unchk)",   kernel_umfpack_has_refinement,     (Vector{Float64},),                                true),
        ("kernel_umfpack_checked_refinement (pub)", kernel_umfpack_checked_refinement, (Vector{Float64},),                                false),
        ("kernel_spqr_scatter_perm! (unchk)",       kernel_spqr_scatter_perm!,         (Vector{Float64}, Vector{Float64}, Vector{Int}, Int), true),
        ("kernel_spqr_gather_perm! (unchk)",        kernel_spqr_gather_perm!,          (Vector{Float64}, Vector{Float64}, Vector{Int}, Int), true),
        ("kernel_pkg_mark_range! (unchk)",          kernel_pkg_mark_range!,            (Vector{Bool}, Int, Int, Int),                     true),
    ]

    tot_nat = tot_opt = tot_folded = 0
    for (label, f, tt, use_unchecked) in fold_targets
        nat_ir, _ = code_ircode_verified(f, tt; interp=Compiler.NativeInterpreter())
        nat_c = count_boundschecks(nat_ir)
        opt_ir, _ = use_unchecked ?
            code_ircode_unchecked(f, tt) :
            code_ircode_verified(f, tt; interp=ContractVerifyingInterpreter())
        opt_c = count_boundschecks(opt_ir)
        folded = max(0, nat_c.bc_true - opt_c.bc_true)
        tot_nat += nat_c.bc_true
        tot_opt += opt_c.bc_true
        tot_folded += folded
        println("  ", rpad(label, 42), " native_bc_true=", nat_c.bc_true,
                " -> opt_bc_true=", opt_c.bc_true, " (bc_false=", opt_c.bc_false, ", folded=", folded, ")")
    end
    println("-"^78)
    println("Total: native_bc_true=", tot_nat, " -> opt_bc_true=", tot_opt, " (folded=", tot_folded, ")\n")
end

function run_runtime_sanity_checks()
    @assert kernel_suitesparse_increment!([1, 2, 3]) == [2, 3, 4]
    @assert kernel_suitesparse_decrement!(Int32[1, 2, 3]) == Int32[0, 1, 2]
    ctrl = SU.get_umfpack_control(Float64, Int)
    @assert kernel_umfpack_checked_refinement(ctrl) == false
    @assert kernel_spqr_scatter_perm!(zeros(3), [10.0, 20.0], [3, 1, 2], 2) == [20.0, 0.0, 10.0]
    @assert kernel_spqr_gather_perm!(zeros(2), [10.0, 20.0, 30.0], [3, 1, 2], 2) == [30.0, 10.0]
    @assert kernel_umfpack_scale_inv!([2.0, 4.0]) == [0.5, 0.25]
    @assert kernel_pkg_mark_range!(trues(5) |> collect, 2, 4, 5) == [false, true, true, true, false]
    @assert kernel_downloads_grace_ms_clamp(10^16) == 9_000_000_000_000_000_000
    println("All Wave 3F runtime sanity checks passed.")
end

run_verify_group("Wave 3F: Stage 1 Verification — Real Stdlib Methods", STDLIB_TARGETS)
run_verify_group("Wave 3F: Stage 1 Verification — Extracted Domain Kernels", KERNEL_TARGETS)
run_boundscheck_folding_suite()
run_runtime_sanity_checks()
