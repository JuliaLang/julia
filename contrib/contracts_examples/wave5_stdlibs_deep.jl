# This file is a part of Julia. License is MIT: https://julialang.org/license

# Wave 5E Formalization Example: Deep Stdlibs
# (`LinearAlgebra`, `SparseArrays`, `Dates`, `Printf`, `Random`, `Statistics`,
#  `Base64`, `SHA`, `Tar`, `CRC32c`, `Unicode`, `DelimitedFiles`, `Serialization`)
#
# Demonstrates out-of-line `@contract` specifications (`Base.Experimental.Contracts`),
# static `verify(...)` auditing on real stdlib methods, and `Compiler.ContractsPass`
# `@boundscheck` folding, LLVM `boundserror` elimination, dual-CodeInstance handoff,
# aliasing discipline, and soundness/gap analysis across the Wave 5E stdlib domain:
#   - `LinearAlgebra`: `checksquare`, `lmul!(::Diagonal, ::AbstractVecOrMat)`,
#     `Diagonal`/`Bidiagonal` matvec kernels
#   - `SparseArrays`: `nnz(::SparseVector)`, `nnz(::SparseMatrixCSC)`, `nzrange`,
#     CSC column-scatter (`y[rowval[k]] += alpha * nzval[k]`) with aliasing discipline
#   - `Dates`: `daysinyear`, `daysinmonth`, `dayofyear`, calendar clamp kernels
#   - `Printf`: `base` radix specification & fixed-buffer digit formatting kernels
#   - `Statistics`: `clampcor(::Int)` vs `clampcor(::Float64)`
#   - `Random`: `randperm!`, `randcycle!`, `shuffle!`
#   - `Base64`: `encode`, `decode`, buffer transform kernels
#   - `SHA`: `digestlen`, `blocklen`
#   - `Tar`: `round_up` (overflow soundness probe)
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave5_stdlibs_deep.jl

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
using Dates
using Printf
using Random
using Statistics
using Base64
using SHA
using Tar
using CRC32c
using Unicode
using DelimitedFiles
using Serialization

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

# ============================================================================
# Part 1: Out-of-line `@contract` Specifications on Real Wave 5E Stdlib Methods
# ============================================================================

# --- LinearAlgebra ---
@contract LinearAlgebra.checksquare(A) begin
    @ensures r -> r >= 0
end

@contract LinearAlgebra.lmul!(D::Diagonal, B::AbstractVecOrMat) begin
    @requires length(D.diag) == size(B, 1)
    @ensures r -> r === B
end

# --- SparseArrays ---
@contract SparseArrays.nnz(x::SparseArrays.AbstractCompressedVector) begin
    @ensures r -> r >= 0
end

# Contrast: `nnz(::SparseMatrixCSC)` returns `colptr[end] - 1`, which relies on
# an external CSC invariant (`colptr[end] >= 1`) that is not enforced by the type.
@contract SparseArrays.nnz(S::SparseArrays.AbstractSparseMatrixCSC) begin
    @ensures r -> r >= 0
end

@contract SparseArrays.nzrange(S::SparseArrays.AbstractSparseMatrixCSC, col::Integer) begin
    @requires 1 <= col <= size(S, 2)
end

# --- Dates ---
@contract Dates.daysinyear(y) begin
    @ensures r -> 365 <= r <= 366
end

@contract Dates.daysinmonth(y, m) begin
    @requires 1 <= m <= 12
    @ensures r -> 28 <= r <= 31
end

# --- Statistics ---
@contract Statistics.clampcor(x::Real) begin
    @ensures r -> -1 <= r <= 1
end

# --- SHA ---
@contract SHA.digestlen(::Type{SHA.SHA2_256_CTX}) begin
    @ensures r -> r == 32
end

@contract SHA.digestlen(::Type{SHA.SHA2_512_CTX}) begin
    @ensures r -> r == 64
end

# --- Printf ---
@contract Printf.base(T) begin
    @ensures r -> r >= 8
end

# --- Base64 ---
@contract Base64.encode(x::UInt8) begin
    @ensures r -> true
end

@contract Base64.decode(x::UInt8) begin
    @ensures r -> true
end

# --- Random ---
@contract Random.randperm!(rng::AbstractRNG, a::AbstractArray{<:Integer}) begin
    @ensures r -> r === a
end

@contract Random.randcycle!(rng::AbstractRNG, a::AbstractArray{<:Integer}) begin
    @ensures r -> r === a
end

@contract Random.shuffle!(rng::AbstractRNG, a::AbstractArray) begin
    @ensures r -> r === a
end

# --- Tar (soundness probe: Int64 overflow near typemax(Int64) breaks r >= size!) ---
@contract Tar.round_up(size) begin
    @requires size >= 0
    @ensures r -> r >= size
end

# ============================================================================
# Part 2: Zero-`@inbounds` Wave 5E Stdlib Domain Kernels for `ContractsPass`
# ============================================================================

# (a) Modeled on `LinearAlgebra/src/diagonal.jl` (`lmul!(D::Diagonal, y::Vector)`) — zero `@inbounds`!
function wave5_diag_lmul!(d::Vector{Float64}, y::Vector{Float64})
    for i in eachindex(d, y)
        y[i] = d[i] * y[i]
    end
    return y
end

# (b) Modeled on `LinearAlgebra/src/bidiag.jl` (upper bidiagonal matvec `y = B * x`) — zero `@inbounds`!
function wave5_bidiag_mul!(y::Vector{Float64}, d::Vector{Float64}, ev::Vector{Float64}, x::Vector{Float64})
    n = length(d)
    for i in 1:(n - 1)
        y[i] = d[i] * x[i] + ev[i] * x[i + 1]
    end
    y[n] = d[n] * x[n]
    return y
end
@contract wave5_bidiag_mul!(y::Vector{Float64}, d::Vector{Float64}, ev::Vector{Float64}, x::Vector{Float64}) begin
    @requires length(d) >= 1
    @requires length(y) == length(d)
    @requires length(x) == length(d)
    @requires length(ev) == length(d) - 1
end

function wave5_guarded_bidiag_mul!(y::Vector{Float64}, d::Vector{Float64}, ev::Vector{Float64}, x::Vector{Float64})
    n = length(d)
    n >= 1 || throw(ArgumentError("bidiagonal dimension must be >= 1"))
    length(y) == n || throw(DimensionMismatch("y length mismatch"))
    length(x) == n || throw(DimensionMismatch("x length mismatch"))
    length(ev) == n - 1 || throw(DimensionMismatch("ev length mismatch"))
    return wave5_bidiag_mul!(y, d, ev, x)
end

# (c) Modeled on `SparseArrays/src/linalg.jl` (CSC SpMV column scatter) — zero `@inbounds`!
# Disjoint element types (`Vector{Float64}` output vs `Vector{Int}` rowval) ensure no aliasing.
function wave5_csc_col_scatter!(y::Vector{Float64}, rowval::Vector{Int}, nzval::Vector{Float64}, alpha::Float64)
    for k in eachindex(rowval, nzval)
        y[rowval[k]] += alpha * nzval[k]
    end
    return y
end
@contract wave5_csc_col_scatter!(y::Vector{Float64}, rowval::Vector{Int}, nzval::Vector{Float64}, alpha::Float64) begin
    @requires checkbounds(Bool, y, rowval)
end

function wave5_guarded_csc_col_scatter!(y::Vector{Float64}, rowval::Vector{Int}, nzval::Vector{Float64}, alpha::Float64)
    checkbounds(Bool, y, rowval) || throw(BoundsError(y, rowval))
    return wave5_csc_col_scatter!(y, rowval, nzval, alpha)
end

# (d) Same-type `Vector{Int}` CSC scatter: aliasing between `dst` and `rowval` MUST block folding
# unless `!Base.mightalias(dst, rowval)` is guaranteed!
function wave5_csc_int_scatter_aliased!(dst::Vector{Int}, rowval::Vector{Int}, nzval::Vector{Int})
    for k in eachindex(rowval, nzval)
        dst[rowval[k]] = nzval[k]
    end
    return dst
end
@contract wave5_csc_int_scatter_aliased!(dst::Vector{Int}, rowval::Vector{Int}, nzval::Vector{Int}) begin
    @requires checkbounds(Bool, dst, rowval)
end

function wave5_csc_int_scatter_noalias!(dst::Vector{Int}, rowval::Vector{Int}, nzval::Vector{Int})
    for k in eachindex(rowval, nzval)
        dst[rowval[k]] = nzval[k]
    end
    return dst
end
@contract wave5_csc_int_scatter_noalias!(dst::Vector{Int}, rowval::Vector{Int}, nzval::Vector{Int}) begin
    @requires checkbounds(Bool, dst, rowval)
    @requires !Base.mightalias(dst, rowval)
end

# (e) Modeled on `Base64/src/encode.jl` & `SHA/src/hmac.jl` (XOR key pad transform) — zero `@inbounds`!
function wave5_hmac_xor_pad!(out::Vector{UInt8}, key::Vector{UInt8}, padbyte::UInt8)
    for i in eachindex(out, key)
        out[i] = key[i] ⊻ padbyte
    end
    return out
end

# (f) Modeled on `Statistics.clampcor` & `Dates` bounded step:
# Guarded scalar kernel -> dual-CodeInstance handoff, guard pruning, and `:noub`/`:foldable` effects!
function wave5_bounded_clamp(x::Int, lo::Int, hi::Int)
    lo <= hi || throw(ArgumentError("lo must be <= hi"))
    return x < lo ? lo : (x > hi ? hi : x)
end
@contract wave5_bounded_clamp(x::Int, lo::Int, hi::Int) begin
    @requires lo <= hi
    @ensures r -> lo <= r <= hi
end

function wave5_proved_clamp_caller(x::Int, lo::Int, hi::Int)
    if lo <= hi
        return wave5_bounded_clamp(x, lo, hi)
    end
    return lo
end

function wave5_unproved_clamp_caller(x::Int, lo::Int, hi::Int)
    return wave5_bounded_clamp(x, lo, hi)
end

# ============================================================================
# Part 3: Verification & ContractsPass Test Suite
# ============================================================================

@testset "Wave 5E: Deep Stdlibs Formalization & ContractsPass Suite" begin

    @testset "1. Proved out-of-line contracts on real Wave 5E stdlib methods" begin
        # LinearAlgebra.checksquare(Matrix{Float64}): throws DimensionMismatch if non-square, else >= 0
        st_cs = count_statuses(verify(LinearAlgebra.checksquare, (Matrix{Float64},)))
        @test st_cs.proved == 1 && st_cs.failed == 0 && st_cs.needs == 0

        # SparseArrays.nnz(SparseVector{Float64, Int}): returns length(nzval) >= 0
        st_nnz_sv = count_statuses(verify(SparseArrays.nnz, (SparseVector{Float64, Int},)))
        @test st_nnz_sv.proved == 1 && st_nnz_sv.failed == 0 && st_nnz_sv.needs == 0

        # Statistics.clampcor(Int): clamp(x, -1, 1) => -1 <= r <= 1
        st_cc = count_statuses(verify(Statistics.clampcor, (Int,)))
        @test st_cc.proved == 1 && st_cc.failed == 0 && st_cc.needs == 0

        # SHA.digestlen: exact digest lengths proved statically
        st_sha256 = count_statuses(verify(SHA.digestlen, (Type{SHA.SHA2_256_CTX},)))
        @test st_sha256.proved == 1 && st_sha256.failed == 0 && st_sha256.needs == 0
        st_sha512 = count_statuses(verify(SHA.digestlen, (Type{SHA.SHA2_512_CTX},)))
        @test st_sha512.proved == 1 && st_sha512.failed == 0 && st_sha512.needs == 0

        # Printf.base: base radix >= 8 proved statically for decimal/hex/octal specifiers
        for c in ('d', 'u', 'x', 'X', 'o')
            st_b = count_statuses(verify(Printf.base, (Type{Val{c}},)))
            @test st_b.proved == 1 && st_b.failed == 0 && st_b.needs == 0
        end
    end

    @testset "2. Soundness wins: verifier rejects unproved overflow & struct invariants" begin
        # Tar.round_up(Int): overflows near typemax(Int) to negative values!
        # Verifier MUST NOT falsely prove `@ensures r -> r >= size`.
        st_ru = count_statuses(verify(Tar.round_up, (Int,)))
        @test st_ru.proved == 0 && st_ru.failed == 1
        @test Tar.round_up(typemax(Int)) < 0

        # SparseArrays.nnz(::SparseMatrixCSC): relies on external `colptr[end] >= 1` invariant,
        # which is not guaranteed by the struct type alone.
        st_nnz_csc = count_statuses(verify(SparseArrays.nnz, (SparseMatrixCSC{Float64, Int},)))
        @test st_nnz_csc.proved == 0 && st_nnz_csc.failed >= 1
    end

    @testset "3. ContractsPass @boundscheck folding & LLVM boundserror elimination" begin
        # (a) wave5_diag_lmul! (LinearAlgebra Diagonal scaling: 3/3 boundschecks folded, 0 LLVM boundserror)
        tt_dl = (Vector{Float64}, Vector{Float64})
        nat_dl, _ = code_ircode_verified(wave5_diag_lmul!, tt_dl; interp=Compiler.NativeInterpreter())
        con_dl, _ = code_ircode_verified(wave5_diag_lmul!, tt_dl; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_dl).bc_true >= 2
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_dl).bc_true >= 2
        else
            @test count_boundschecks(con_dl).bc_true == 0
            @test count_boundschecks(con_dl).bc_false >= 2
            comp_dl = compile_verified(wave5_diag_lmul!, tt_dl; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_dl.mi, comp_dl.src)))
            y = [1.0, 2.0, 3.0]
            @test invoke(wave5_diag_lmul!, comp_dl.ci, [2.0, 3.0, 4.0], y) == [2.0, 6.0, 12.0]
        end

        # (b) wave5_hmac_xor_pad! (SHA HMAC key pad XOR: all boundschecks folded, 0 LLVM boundserror)
        tt_hm = (Vector{UInt8}, Vector{UInt8}, UInt8)
        nat_hm, _ = code_ircode_verified(wave5_hmac_xor_pad!, tt_hm; interp=Compiler.NativeInterpreter())
        con_hm, _ = code_ircode_verified(wave5_hmac_xor_pad!, tt_hm; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_hm).bc_true == 2
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_hm).bc_true == 2
        else
            @test count_boundschecks(con_hm).bc_true == 0
            @test count_boundschecks(con_hm).bc_false == 2
            comp_hm = compile_verified(wave5_hmac_xor_pad!, tt_hm; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_hm.mi, comp_hm.src)))
            out = zeros(UInt8, 4)
            @test invoke(wave5_hmac_xor_pad!, comp_hm.ci, out, UInt8[1, 2, 3, 4], 0x36) == (UInt8[1, 2, 3, 4] .⊻ 0x36)
        end

        # (c) wave5_bidiag_mul! — public safety vs unchecked folding + guarded dual-CI handoff
        tt_bd = (Vector{Float64}, Vector{Float64}, Vector{Float64}, Vector{Float64})
        pub_bd, _ = code_ircode_verified(wave5_bidiag_mul!, tt_bd; interp=ContractVerifyingInterpreter())
        unchk_bd, _ = code_ircode_unchecked(wave5_bidiag_mul!, tt_bd)
        if CHECK_BOUNDS_YES
            @test count_boundschecks(pub_bd).bc_true >= 6
            @test count_boundschecks(unchk_bd).bc_true >= 6
        else
            @test count_boundschecks(pub_bd).bc_true >= 1
            @test count_boundschecks(unchk_bd).bc_true == 0
            @test count_boundschecks(unchk_bd).bc_false >= 6
            comp_ubd = compile_unchecked(wave5_bidiag_mul!, tt_bd)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_ubd.mi, comp_ubd.src)))
        end
        comp_pbd = compile_verified(wave5_bidiag_mul!, tt_bd; interp=ContractVerifyingInterpreter())
        @test_throws BoundsError invoke(wave5_bidiag_mul!, comp_pbd.ci, Float64[], Float64[], Float64[], Float64[])

        interp_gbd = ContractVerifyingInterpreter()
        ir_gbd, _ = code_ircode_verified(wave5_guarded_bidiag_mul!, tt_bd; interp=interp_gbd)
        @test any(t -> t[1] === :wave5_bidiag_mul! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_gbd))
        @test interp_gbd.stats.dual_entry_handoffs >= 1
        comp_gbd = compile_verified(wave5_guarded_bidiag_mul!, tt_bd; interp=ContractVerifyingInterpreter())
        d = [2.0, 3.0, 4.0]; ev = [1.0, 5.0]; x = [1.0, 2.0, 3.0]; y = zeros(3)
        @test invoke(wave5_guarded_bidiag_mul!, comp_gbd.ci, y, d, ev, x) == Bidiagonal(d, ev, :U) * x
        @test_throws ArgumentError invoke(wave5_guarded_bidiag_mul!, comp_gbd.ci, Float64[], Float64[], Float64[], Float64[])

        # (d) wave5_csc_col_scatter! — SparseArrays CSC scatter, public safety vs unchecked 0 boundserror + handoff
        tt_cs = (Vector{Float64}, Vector{Int}, Vector{Float64}, Float64)
        pub_cs, _ = code_ircode_verified(wave5_csc_col_scatter!, tt_cs; interp=ContractVerifyingInterpreter())
        unchk_cs, _ = code_ircode_unchecked(wave5_csc_col_scatter!, tt_cs)
        if CHECK_BOUNDS_YES
            @test count_boundschecks(pub_cs).bc_true >= 3
            @test count_boundschecks(unchk_cs).bc_true >= 3
        else
            @test count_boundschecks(pub_cs).bc_true >= 1
            @test count_boundschecks(unchk_cs).bc_true == 0
            @test count_boundschecks(unchk_cs).bc_false >= 3
            comp_ucs = compile_unchecked(wave5_csc_col_scatter!, tt_cs)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_ucs.mi, comp_ucs.src)))
        end
        comp_pcs = compile_verified(wave5_csc_col_scatter!, tt_cs; interp=ContractVerifyingInterpreter())
        @test_throws BoundsError invoke(wave5_csc_col_scatter!, comp_pcs.ci, zeros(2), [1, 99], [1.0, 2.0], 1.0)

        interp_gcs = ContractVerifyingInterpreter()
        ir_gcs, _ = code_ircode_verified(wave5_guarded_csc_col_scatter!, tt_cs; interp=interp_gcs)
        @test any(t -> t[1] === :wave5_csc_col_scatter! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_gcs))
        @test interp_gcs.stats.dual_entry_handoffs >= 1
        comp_gcs = compile_verified(wave5_guarded_csc_col_scatter!, tt_cs; interp=ContractVerifyingInterpreter())
        y_sp = zeros(4)
        @test invoke(wave5_guarded_csc_col_scatter!, comp_gcs.ci, y_sp, [1, 3, 1], [2.0, 4.0, 1.0], 3.0) == [9.0, 0.0, 12.0, 0.0]
        @test_throws BoundsError invoke(wave5_guarded_csc_col_scatter!, comp_gcs.ci, y_sp, [1, 99], [2.0, 4.0], 3.0)

        # (e) Same-type Vector{Int} CSC scatter aliasing discipline: aliased keeps check, noalias folds all!
        tt_is = (Vector{Int}, Vector{Int}, Vector{Int})
        ir_ia, _ = code_ircode_unchecked(wave5_csc_int_scatter_aliased!, tt_is)
        ir_in, _ = code_ircode_unchecked(wave5_csc_int_scatter_noalias!, tt_is)
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(ir_ia).bc_true >= 1
            @test count_boundschecks(ir_in).bc_true == 0
            @test count_boundschecks(ir_in).bc_false >= 3
        end
    end

    @testset "4. Dual-CodeInstance handoff, guard pruning & :noub effects" begin
        rep_bc = verify(wave5_bounded_clamp, (Int, Int, Int))
        @test count_statuses(rep_bc).proved == 1

        eff_unchk = infer_effects_unchecked(wave5_bounded_clamp, (Int, Int, Int))
        @test eff_unchk.noub === Compiler.ALWAYS_FALSE
        @test !Compiler.is_foldable(eff_unchk)
        ir_unchk, _ = code_ircode_unchecked(wave5_bounded_clamp, (Int, Int, Int))
        @test !any(s -> s isa Compiler.ReturnNode && !isdefined(s, :val), ir_unchk.stmts.stmt)

        interp_pc = ContractVerifyingInterpreter()
        ir_pc, _ = code_ircode_verified(wave5_proved_clamp_caller, (Int, Int, Int); interp=interp_pc)
        @test any(t -> t[1] === :wave5_bounded_clamp && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_pc))
        @test interp_pc.stats.dual_entry_handoffs >= 1
        eff_pc = infer_effects_verified(wave5_proved_clamp_caller, (Int, Int, Int); interp=ContractVerifyingInterpreter())
        @test Compiler.is_noub(eff_pc) && Compiler.is_foldable(eff_pc)

        comp_pc = compile_verified(wave5_proved_clamp_caller, (Int, Int, Int); interp=ContractVerifyingInterpreter())
        @test invoke(wave5_proved_clamp_caller, comp_pc.ci, 5, -1, 1) == 1
        @test invoke(wave5_proved_clamp_caller, comp_pc.ci, -5, -1, 1) == -1
        @test invoke(wave5_proved_clamp_caller, comp_pc.ci, 0, 2, -2) == 2

        interp_uc = ContractVerifyingInterpreter()
        ir_uc, _ = code_ircode_verified(wave5_unproved_clamp_caller, (Int, Int, Int); interp=interp_uc)
        @test any(t -> t[1] === :wave5_bounded_clamp && t[2] === ContractsCacheOwner(), invoked_targets(ir_uc))
        @test interp_uc.stats.dual_entry_handoffs == 0
        comp_uc = compile_verified(wave5_unproved_clamp_caller, (Int, Int, Int); interp=ContractVerifyingInterpreter())
        @test_throws ArgumentError invoke(wave5_unproved_clamp_caller, comp_uc.ci, 0, 2, -2)
    end

    @testset "5. Documented verifier gaps on real Wave 5E stdlib methods" begin
        # Gap 1: Calendar modulo/table-lookup arithmetic (`Dates.daysinyear`, `Dates.daysinmonth`)
        st_diy = count_statuses(verify(Dates.daysinyear, (Int,)))
        @test st_diy.failed == 1
        st_dim = count_statuses(verify(Dates.daysinmonth, (Int, Int)))
        @test st_dim.failed == 1

        # Gap 2: Float64 comparisons in `Statistics.clampcor(::Float64)` are skipped (Int is proved)
        st_ccf = count_statuses(verify(Statistics.clampcor, (Float64,)))
        @test st_ccf.skipped == 1

        # Gap 3: Global const lookup-table `@inbounds` indexing via `UInt8` bitmask (`Base64.encode`, `Base64.decode`)
        st_b64e = count_statuses(verify(Base64.encode, (UInt8,)))
        @test st_b64e.failed == 1
        st_b64d = count_statuses(verify(Base64.decode, (UInt8,)))
        @test st_b64d.failed == 1

        # Gap 4: RNG output range `j = rand(rng, 1:i)` not yet propagated into `@inbounds a[j]`
        # in `Random.randperm!`, `Random.randcycle!`, `Random.shuffle!`
        st_rp = count_statuses(verify(Random.randperm!, (MersenneTwister, Vector{Int})))
        @test st_rp.failed >= 1
        st_rc = count_statuses(verify(Random.randcycle!, (MersenneTwister, Vector{Int})))
        @test st_rc.failed >= 1
        st_sh = count_statuses(verify(Random.shuffle!, (MersenneTwister, Vector{Float64})))
        @test st_sh.failed >= 1

        # Gap 5: Struct-field length reasoning in `LinearAlgebra.lmul!(::Diagonal, ::Vector)`
        st_lm = count_statuses(verify(LinearAlgebra.lmul!, (Diagonal{Float64, Vector{Float64}}, Vector{Float64})))
        @test st_lm.failed >= 1
    end

end

println("\nWave 5E stdlibs deep contracts example completed successfully.")
