# This file is a part of Julia. License is MIT: https://julialang.org/license

# Wave 5D Formalization Example: Deep Base Numerics, Special Math, GMP/MPFR,
# Rational/Complex, Ranges, Iterators, Collections, BitSet/BitArray & Sort
#
# Demonstrates out-of-line `@contract` specifications (`Base.Experimental.Contracts`),
# static `verify(...)` auditing on real `Base` functions, and `Compiler.ContractsPass`
# `@boundscheck` folding, LLVM `boundserror` elimination, dual-CodeInstance handoff,
# aliasing discipline, and soundness/gap analysis across the Wave 5D domain:
#   - `base/sort.jl` (`searchsortedfirst`, `searchsortedlast`, `searchsorted`, `issorted`)
#   - `base/array.jl` (`reverse!`, `minimum`, `maximum`, `extrema`)
#   - `base/bitset.jl` (`length`, `in`, `first`, `isempty`)
#   - `base/bitarray.jl` (`count`, `any`, `all`, `findfirst`, `copyto!`)
#   - `base/range.jl` (`LinRange` evaluation, `StepRangeLen`, `OneTo`)
#   - `base/iterators.jl` (partitioned window gather & aliasing discipline)
#   - `base/int.jl`, `base/number.jl`, `base/operators.jl`, `base/intfuncs.jl`
#     (`flipsign`, `copysign`, `mod1`, `isqrt`, `min`, `max`, `sign`)
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave5_base_numerics_collections.jl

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

# ============================================================================
# Part 1: Out-of-line `@contract` Specifications on Real Wave 5D `Base` Methods
# ============================================================================

# base/sort.jl: binary search lower/upper bounds & @inbounds safety
@contract Base.Sort.searchsortedfirst(v::AbstractVector, x::Any, lo::T, hi::T, o::Base.Order.Ordering) where {T<:Integer} begin
    @requires lo >= 1
    @requires hi <= length(v)
    @requires lo <= hi + 1
    @ensures r -> r >= lo
end

@contract Base.Sort.searchsortedlast(v::AbstractVector, x::Any, lo::T, hi::T, o::Base.Order.Ordering) where {T<:Integer} begin
    @requires lo >= 1
    @requires hi <= length(v)
    @requires lo <= hi + 1
    @ensures r -> r <= hi
end

# base/array.jl: in-place slice reversal @inbounds safety
@contract Base.reverse!(v::AbstractVector, start::Integer, stop::Integer) begin
    @requires start >= 1
    @requires stop <= length(v)
    @ensures r -> r === v
end

# base/int.jl & base/number.jl: sign-transfer & extrema invariants (verifier gap probes)
@contract Base.flipsign(x::T, y::T) where {T<:Base.BitSigned} begin
    @requires x > 0
    @requires y >= 0
    @ensures r -> r >= 0
end

@contract Base.copysign(x::Signed, y::Signed) begin
    @requires x > 0
    @requires y >= 0
    @ensures r -> r >= 0
end

@contract Base.min(x::T, y::T) where {T<:Real} begin
    @ensures r -> r <= x
    @ensures r -> r <= y
end

@contract Base.max(x::S, y::T) where {S<:Base.BitInteger, T<:Base.BitInteger} begin
    @ensures r -> r >= x
    @ensures r -> r >= y
end

@contract Base.sign(x::Real) begin
    @ensures r -> -1 <= r <= 1
end

# base/operators.jl & base/intfuncs.jl: modular arithmetic & integer square root
@contract Base.mod1(x::T, y::T) where {T<:Real} begin
    @requires x >= 0
    @requires y > 0
    @ensures r -> r >= 1
end

@contract Base.isqrt(x::Union{Int128, Int64, UInt128, UInt64}) begin
    @requires x >= 0
    @ensures r -> r >= 0
end

# base/range.jl: range length non-negativity (struct-field invariant gap probes)
@contract Base.length(r::LinRange) begin
    @ensures l -> l >= 0
end

@contract Base.length(r::StepRangeLen) begin
    @ensures l -> l >= 0
end

# ============================================================================
# Part 2: Zero-`@inbounds` Wave 5D Domain Kernels for `ContractsPass`
# ============================================================================

# (a) Modeled on `base/range.jl` (`LinRange` linear interpolation fill) — zero `@inbounds`!
function wave5_linrange_fill!(dst::Vector{Float64}, start::Float64, stop::Float64)
    n = length(dst)
    n == 0 && return dst
    if n == 1
        dst[1] = start
        return dst
    end
    lendiv = Float64(n - 1)
    for i in 1:n
        t = Float64(i - 1) / lendiv
        dst[i] = (1.0 - t) * start + t * stop
    end
    return dst
end

# (b) Modeled on `base/bitset.jl:348` (`length(::BitSet)` chunk popcount) — zero `@inbounds`!
function wave5_bitset_popcount(chunks::Vector{UInt64})
    total = 0
    for i in 1:length(chunks)
        total += count_ones(chunks[i])
    end
    return total
end

# (c) Modeled on `base/sort.jl` (`issorted` adjacent comparison loop) — zero `@inbounds`!
function wave5_is_nondecreasing(v::Vector{Int})
    prev = v[1]
    for i in 2:length(v)
        cur = v[i]
        cur < prev && return false
        prev = cur
    end
    return true
end
@contract wave5_is_nondecreasing(v::Vector{Int}) begin
    @requires length(v) >= 1
end

function wave5_guarded_is_nondecreasing(v::Vector{Int})
    isempty(v) && return true
    return wave5_is_nondecreasing(v)
end

# (d) Modeled on `base/iterators.jl` (partitioned gather by index vector) — zero `@inbounds`!
function wave5_gather_float!(dst::Vector{Float64}, src::Vector{Float64}, idx::Vector{Int})
    for i in eachindex(dst, idx)
        dst[i] = src[idx[i]]
    end
    return dst
end
@contract wave5_gather_float!(dst::Vector{Float64}, src::Vector{Float64}, idx::Vector{Int}) begin
    @requires checkbounds(Bool, src, idx)
end

function wave5_guarded_gather_float!(dst::Vector{Float64}, src::Vector{Float64}, idx::Vector{Int})
    checkbounds(Bool, src, idx) || throw(BoundsError(src, idx))
    return wave5_gather_float!(dst, src, idx)
end

# (e) Same-type `Vector{Int}` gather: aliasing between `dst` and `idx` MUST prevent folding
# unless `!Base.mightalias(dst, idx)` is stated in `@requires`!
function wave5_gather_int_aliased!(dst::Vector{Int}, src::Vector{Int}, idx::Vector{Int})
    for i in eachindex(dst, idx)
        dst[i] = src[idx[i]]
    end
    return dst
end
@contract wave5_gather_int_aliased!(dst::Vector{Int}, src::Vector{Int}, idx::Vector{Int}) begin
    @requires checkbounds(Bool, src, idx)
end

function wave5_gather_int_noalias!(dst::Vector{Int}, src::Vector{Int}, idx::Vector{Int})
    for i in eachindex(dst, idx)
        dst[i] = src[idx[i]]
    end
    return dst
end
@contract wave5_gather_int_noalias!(dst::Vector{Int}, src::Vector{Int}, idx::Vector{Int}) begin
    @requires checkbounds(Bool, src, idx)
    @requires !Base.mightalias(dst, idx)
end

# (f) Guarded range-index clamping kernel (modeled on `base/range.jl` / `base/sort.jl`
# range bounds clamping) -> dual-CodeInstance handoff, guard pruning & `:noub` / `:foldable`!
function wave5_clamp_range_index(i::Int, len::Int)
    len >= 1 || throw(ArgumentError("range length must be >= 1"))
    return i < 1 ? 1 : (i > len ? len : i)
end
@contract wave5_clamp_range_index(i::Int, len::Int) begin
    @requires len >= 1
    @ensures r -> 1 <= r <= len
end

function wave5_proved_index_caller(i::Int, len::Int)
    if len >= 1
        return wave5_clamp_range_index(i, len)
    end
    return 0
end

function wave5_unproved_index_caller(i::Int, len::Int)
    return wave5_clamp_range_index(i, len)
end

# ============================================================================
# Part 3: Verification & ContractsPass Test Suite
# ============================================================================

@testset "Wave 5D: Deep Base Numerics, Ranges, Iterators, Collections & Sort Contracts" begin

    @testset "1. Proved out-of-line contracts & @inbounds on real Wave 5D Base methods" begin
        # Base.Sort.searchsortedfirst(Vector{Int}, Int, Int, Int, ForwardOrdering):
        # Proves BOTH midpoint `@inbounds v[m]` and postcondition `@ensures r -> r >= lo`!
        rep_ssf = verify(Base.Sort.searchsortedfirst, (Vector{Int}, Int, Int, Int, Base.Order.ForwardOrdering))
        st_ssf = count_statuses(rep_ssf)
        @test st_ssf.proved == 2 && st_ssf.failed == 0 && st_ssf.needs == 0

        # Base.reverse!(Vector{Int}, Int, Int): proves all 4 `@inbounds` accesses under start>=1 && stop<=length(v)!
        rep_rev = verify(Base.reverse!, (Vector{Int}, Int, Int))
        st_rev = count_statuses(rep_rev)
        @test st_rev.proved == 4 && st_rev.failed == 0 && st_rev.needs == 0

        # Base.BitSet static @inbounds verification (length, in, first)
        st_bs_len = count_statuses(verify(Base.length, (BitSet,)))
        @test st_bs_len.total == 1 && st_bs_len.proved == 1 && st_bs_len.failed == 0
        st_bs_in = count_statuses(verify(Base.in, (Int, BitSet)))
        @test st_bs_in.total == 1 && st_bs_in.proved == 1 && st_bs_in.failed == 0
        st_bs_first = count_statuses(verify(Base.first, (BitSet,)))
        @test st_bs_first.total == 4 && st_bs_first.proved == 4 && st_bs_first.failed == 0

        # Base.BitVector static @inbounds verification (count, any)
        st_bv_cnt = count_statuses(verify(Base.count, (BitVector,)))
        @test st_bv_cnt.total == 1 && st_bv_cnt.proved == 1 && st_bv_cnt.failed == 0
        st_bv_any = count_statuses(verify(Base.any, (BitVector,)))
        @test st_bv_any.total == 1 && st_bv_any.proved == 1 && st_bv_any.failed == 0

        # Base.minimum / maximum / extrema on Vector{Int}: all 4/4 @inbounds proved!
        for f in (Base.minimum, Base.maximum, Base.extrema)
            st = count_statuses(verify(f, (Vector{Int},)))
            @test st.total == 4 && st.proved == 4 && st.failed == 0
        end
    end

    @testset "2. Soundness checks: verifier refuses unguarded binary-search bounds" begin
        # 2-arg searchsortedfirst / searchsortedlast delegate to internal lo/hi without
        # propagating the array-bound invariant through generic `axes`, so verifier does not
        # spuriously claim the obligation proved.
        st_ssf2 = count_statuses(verify(Base.Sort.searchsortedfirst, (Vector{Int}, Int)))
        @test st_ssf2.proved == 0 && st_ssf2.failed == 1

        # 5-arg searchsortedlast proves 1/2 (`r <= hi`) and rejects the unproved `hi + 1` midpoint bound
        st_ssl5 = count_statuses(verify(Base.Sort.searchsortedlast, (Vector{Int}, Int, Int, Int, Base.Order.ForwardOrdering)))
        @test st_ssl5.proved == 1 && st_ssl5.failed == 1
    end

    @testset "3. ContractsPass @boundscheck folding & LLVM boundserror elimination" begin
        # (a) wave5_linrange_fill! (2/2 boundschecks folded, 0 LLVM boundserror)
        tt_lr = (Vector{Float64}, Float64, Float64)
        nat_lr, _ = code_ircode_verified(wave5_linrange_fill!, tt_lr; interp=Compiler.NativeInterpreter())
        con_lr, _ = code_ircode_verified(wave5_linrange_fill!, tt_lr; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_lr).bc_true == 2
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_lr).bc_true == 2
        else
            @test count_boundschecks(con_lr).bc_true == 0
            @test count_boundschecks(con_lr).bc_false == 2
            comp_lr = compile_verified(wave5_linrange_fill!, tt_lr; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_lr.mi, comp_lr.src)))
            out = zeros(Float64, 5)
            @test invoke(wave5_linrange_fill!, comp_lr.ci, out, 0.0, 1.0) == [0.0, 0.25, 0.5, 0.75, 1.0]
            @test invoke(wave5_linrange_fill!, comp_lr.ci, zeros(1), 7.0, 9.0) == [7.0]
            @test invoke(wave5_linrange_fill!, comp_lr.ci, Float64[], 0.0, 1.0) == Float64[]
        end

        # (b) wave5_bitset_popcount (1/1 boundscheck folded, 0 LLVM boundserror)
        tt_bp = (Vector{UInt64},)
        nat_bp, _ = code_ircode_verified(wave5_bitset_popcount, tt_bp; interp=Compiler.NativeInterpreter())
        con_bp, _ = code_ircode_verified(wave5_bitset_popcount, tt_bp; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_bp).bc_true == 1
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_bp).bc_true == 1
        else
            @test count_boundschecks(con_bp).bc_true == 0
            @test count_boundschecks(con_bp).bc_false == 1
            comp_bp = compile_verified(wave5_bitset_popcount, tt_bp; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_bp.mi, comp_bp.src)))
            @test invoke(wave5_bitset_popcount, comp_bp.ci, UInt64[0x000000000000000f, 0x00000000000000ff]) == 12
            @test invoke(wave5_bitset_popcount, comp_bp.ci, UInt64[]) == 0
        end

        # (c) wave5_is_nondecreasing — public safety vs unchecked 2/2 folding + guarded handoff
        tt_nd = (Vector{Int},)
        pub_nd, _ = code_ircode_verified(wave5_is_nondecreasing, tt_nd; interp=ContractVerifyingInterpreter())
        unchk_nd, _ = code_ircode_unchecked(wave5_is_nondecreasing, tt_nd)
        if CHECK_BOUNDS_YES
            @test count_boundschecks(pub_nd).bc_true == 2
            @test count_boundschecks(unchk_nd).bc_true == 2
        else
            @test count_boundschecks(pub_nd).bc_true == 1
            @test count_boundschecks(pub_nd).bc_false == 1
            @test count_boundschecks(unchk_nd).bc_true == 0
            @test count_boundschecks(unchk_nd).bc_false == 2
            comp_und = compile_unchecked(wave5_is_nondecreasing, tt_nd)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_und.mi, comp_und.src)))
        end
        comp_pnd = compile_verified(wave5_is_nondecreasing, tt_nd; interp=ContractVerifyingInterpreter())
        @test_throws BoundsError invoke(wave5_is_nondecreasing, comp_pnd.ci, Int[])

        interp_gnd = ContractVerifyingInterpreter()
        ir_gnd, _ = code_ircode_verified(wave5_guarded_is_nondecreasing, tt_nd; interp=interp_gnd)
        @test any(t -> t[1] === :wave5_is_nondecreasing && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_gnd))
        @test interp_gnd.stats.dual_entry_handoffs >= 1
        comp_gnd = compile_verified(wave5_guarded_is_nondecreasing, tt_nd; interp=ContractVerifyingInterpreter())
        @test invoke(wave5_guarded_is_nondecreasing, comp_gnd.ci, Int[]) === true
        @test invoke(wave5_guarded_is_nondecreasing, comp_gnd.ci, [1, 2, 2, 5]) === true
        @test invoke(wave5_guarded_is_nondecreasing, comp_gnd.ci, [1, 3, 2]) === false

        # (d) wave5_gather_float! — public safety vs unchecked 3/3 folding + guarded handoff
        tt_gf = (Vector{Float64}, Vector{Float64}, Vector{Int})
        pub_gf, _ = code_ircode_verified(wave5_gather_float!, tt_gf; interp=ContractVerifyingInterpreter())
        unchk_gf, _ = code_ircode_unchecked(wave5_gather_float!, tt_gf)
        if CHECK_BOUNDS_YES
            @test count_boundschecks(pub_gf).bc_true == 3
            @test count_boundschecks(unchk_gf).bc_true == 3
        else
            @test count_boundschecks(pub_gf).bc_true == 1
            @test count_boundschecks(pub_gf).bc_false == 2
            @test count_boundschecks(unchk_gf).bc_true == 0
            @test count_boundschecks(unchk_gf).bc_false == 3
            comp_ugf = compile_unchecked(wave5_gather_float!, tt_gf)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_ugf.mi, comp_ugf.src)))
        end
        comp_pgf = compile_verified(wave5_gather_float!, tt_gf; interp=ContractVerifyingInterpreter())
        @test_throws BoundsError invoke(wave5_gather_float!, comp_pgf.ci, zeros(2), [1.0, 2.0], [1, 99])

        interp_ggf = ContractVerifyingInterpreter()
        ir_ggf, _ = code_ircode_verified(wave5_guarded_gather_float!, tt_gf; interp=interp_ggf)
        @test any(t -> t[1] === :wave5_gather_float! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_ggf))
        @test interp_ggf.stats.dual_entry_handoffs >= 1
        comp_ggf = compile_verified(wave5_guarded_gather_float!, tt_gf; interp=ContractVerifyingInterpreter())
        out_gf = zeros(3)
        @test invoke(wave5_guarded_gather_float!, comp_ggf.ci, out_gf, [10.0, 20.0, 30.0], [3, 1, 2]) == [30.0, 10.0, 20.0]
        @test_throws BoundsError invoke(wave5_guarded_gather_float!, comp_ggf.ci, out_gf, [10.0, 20.0], [1, 2, 99])

        # (e) Same-type Vector{Int} aliasing discipline: aliased keeps 1 check, noalias folds 3/3!
        tt_gi = (Vector{Int}, Vector{Int}, Vector{Int})
        ir_gia, _ = code_ircode_unchecked(wave5_gather_int_aliased!, tt_gi)
        ir_gin, _ = code_ircode_unchecked(wave5_gather_int_noalias!, tt_gi)
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(ir_gia).bc_true == 1
            @test count_boundschecks(ir_gin).bc_true == 0
            @test count_boundschecks(ir_gin).bc_false == 3
        end
    end

    @testset "4. Dual-CodeInstance handoff, guard pruning & :noub effects" begin
        rep_ci = verify(wave5_clamp_range_index, (Int, Int))
        @test count_statuses(rep_ci).proved == 1

        # Unchecked CI has noub === ALWAYS_FALSE and prunes `len >= 1 || throw(...)`
        eff_unchk = infer_effects_unchecked(wave5_clamp_range_index, (Int, Int))
        @test eff_unchk.noub === Compiler.ALWAYS_FALSE
        @test !Compiler.is_foldable(eff_unchk)
        ir_unchk, _ = code_ircode_unchecked(wave5_clamp_range_index, (Int, Int))
        @test !any(s -> s isa Compiler.ReturnNode && !isdefined(s, :val), ir_unchk.stmts.stmt)

        # Proved caller hands off to UncheckedContractCacheOwner AND remains :noub + :foldable
        interp_pc = ContractVerifyingInterpreter()
        ir_pc, _ = code_ircode_verified(wave5_proved_index_caller, (Int, Int); interp=interp_pc)
        @test any(t -> t[1] === :wave5_clamp_range_index && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_pc))
        @test interp_pc.stats.dual_entry_handoffs >= 1
        eff_pc = infer_effects_verified(wave5_proved_index_caller, (Int, Int); interp=ContractVerifyingInterpreter())
        @test Compiler.is_noub(eff_pc) && Compiler.is_foldable(eff_pc)

        comp_pc = compile_verified(wave5_proved_index_caller, (Int, Int); interp=ContractVerifyingInterpreter())
        @test invoke(wave5_proved_index_caller, comp_pc.ci, 15, 10) == 10
        @test invoke(wave5_proved_index_caller, comp_pc.ci, -5, 10) == 1
        @test invoke(wave5_proved_index_caller, comp_pc.ci, 5, 0) == 0

        # Unproved caller stays on public ContractsCacheOwner and throws ArgumentError on len < 1
        interp_uc = ContractVerifyingInterpreter()
        ir_uc, _ = code_ircode_verified(wave5_unproved_index_caller, (Int, Int); interp=interp_uc)
        @test any(t -> t[1] === :wave5_clamp_range_index && t[2] === ContractsCacheOwner(), invoked_targets(ir_uc))
        @test interp_uc.stats.dual_entry_handoffs == 0
        comp_uc = compile_verified(wave5_unproved_index_caller, (Int, Int); interp=ContractVerifyingInterpreter())
        @test_throws ArgumentError invoke(wave5_unproved_index_caller, comp_uc.ci, 5, 0)
    end

    @testset "5. Documented verifier gaps on real Wave 5D Base functions" begin
        # Gap 1: Low-level bit-intrinsic sign / branchless `ifelse` operations (`flipsign`, `copysign`,
        # `min`, `max`, `sign`, `mod1`, `isqrt`) are not yet modeled in the linear integer domain
        @test count_statuses(verify(Base.flipsign, (Int, Int))).failed == 1
        @test count_statuses(verify(Base.copysign, (Int, Int))).failed == 1
        @test count_statuses(verify(Base.min, (Int, Int))).failed == 2
        @test count_statuses(verify(Base.max, (Int, Int))).failed == 2
        @test count_statuses(verify(Base.sign, (Int,))).failed == 1
        @test count_statuses(verify(Base.mod1, (Int, Int))).failed == 1
        @test count_statuses(verify(Base.isqrt, (Int,))).failed == 1

        # Gap 2: Struct-field invariants on `LinRange.len` / `StepRangeLen.len` are not yet inferred
        # from constructor invariants
        @test count_statuses(verify(Base.length, (LinRange{Float64, Int},))).failed == 1
        @test count_statuses(verify(Base.length, (StepRangeLen{Float64, Base.TwicePrecision{Float64}, Base.TwicePrecision{Float64}, Int},))).failed == 1

        # Gap 3: BitArray chunk-boundary indexing (`all`, `findfirst`, `copyto!`) and `BitSet` `isempty`
        # use bit-shifted chunk counts not yet linked to `length(chunks)`
        st_bv_all = count_statuses(verify(Base.all, (BitVector,)))
        @test st_bv_all.proved == 1 && st_bv_all.failed == 1
        st_bv_ff = count_statuses(verify(Base.findfirst, (BitVector,)))
        @test st_bv_ff.proved == 2 && st_bv_ff.failed == 2
        st_bv_cp = count_statuses(verify(Base.copyto!, (BitVector, BitVector)))
        @test st_bv_cp.total == 7 && st_bv_cp.failed == 7
        st_bs_emp = count_statuses(verify(Base.isempty, (BitSet,)))
        @test st_bs_emp.total == 1 && st_bs_emp.failed == 1

        # Gap 4: `searchsorted` 5-arg wraps `searchsortedfirst`/`searchsortedlast` without propagating
        # interprocedural `@requires` into internal midpoint accesses
        st_ss5 = count_statuses(verify(Base.Sort.searchsorted, (Vector{Int}, Int, Int, Int, Base.Order.ForwardOrdering)))
        @test st_ss5.total == 4 && st_ss5.failed == 4
    end

end

println("\nWave 5D contracts example completed successfully.")
