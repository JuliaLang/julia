# This file is a part of Julia. License is MIT: https://julialang.org/license

# Wave 3A Formalization Example: Base Collections, IntFuncs, Hashing, Reducedim & Memory
#
# Demonstrates out-of-line `@contract` specifications (`Base.Experimental.Contracts`),
# static `verify(...)` auditing on real `Base` functions, and `Compiler.ContractsPass`
# `@boundscheck` folding, LLVM `boundserror` elimination, dual-CodeInstance handoff,
# and soundness/gap analysis across the Wave 3A domain:
#   - `base/intfuncs.jl` (`clamp`, `clamp!`, `digits!`, `bit_ndigits0z`, `ispow2`)
#   - `base/set.jl` (`check_count`, `_replace!`, `_indexed_allunique`)
#   - `base/hamt.jl` (`HashArrayMappedTries.setindex_copy`, `entry_index`)
#   - `base/hashing.jl` (`load_le_array`, `hash_bytes`)
#   - `base/reducedim.jl` (`findminmax!`)
#   - `base/abstractdict.jl` (`_tablesz`)
#   - `base/genericmemory.jl` / `base/slicearray.jl` (slice/vector copy & gather kernels)
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave3_base_collections_meta.jl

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
    proved = count(o -> o.status === :proved, rep.obligations)
    needs  = count(o -> o.status === :needs_precondition, rep.obligations)
    failed = count(o -> o.status === :failed, rep.obligations)
    skipped = count(o -> o.status === :skipped, rep.obligations)
    return (; total=length(rep.obligations), proved, needs, failed, skipped)
end

# ============================================================================
# Part 1: Out-of-line `@contract` Specifications on Real `Base` Methods
# ============================================================================

# base/intfuncs.jl: clamp(x, lo, hi)
@contract Base.clamp(x::X, lo::L, hi::H) where {X, L, H} begin
    @requires lo <= hi
    @ensures r -> lo <= r <= hi
end

# base/intfuncs.jl: clamp!(x, lo, hi)
@contract Base.clamp!(x::AbstractArray, lo::Any, hi::Any) begin
    @ensures r -> r === x
end

# base/set.jl: check_count(count)
@contract Base.check_count(count::Integer) begin
    @requires count >= 0
    @ensures r -> r >= 0
end

# base/intfuncs.jl: ispow2(x)
@contract Base.ispow2(x::Integer) begin
    @ensures r -> !r || x > 0
end

# base/intfuncs.jl: bit_ndigits0z(x)
@contract Base.bit_ndigits0z(x::Base.BitUnsigned64) begin
    @ensures r -> 0 <= r <= 20
end

# base/hashing.jl: load_le_array(::Type{UInt64}, arr, idx) & UInt32
@contract Base.load_le_array(::Type{UInt64}, arr::AbstractArray{UInt8}, idx::Any) begin
    @requires 1 <= idx
    @requires idx + 7 <= length(arr)
end

@contract Base.load_le_array(::Type{UInt32}, arr::AbstractArray{UInt8}, idx::Any) begin
    @requires 1 <= idx
    @requires idx + 3 <= length(arr)
end

# base/hamt.jl: HashArrayMappedTries.setindex_copy & entry_index
@contract Base.HashArrayMappedTries.setindex_copy(data::Memory, x::Any, i::Any) begin
    @requires 1 <= i <= length(data)
    @ensures r -> length(r) == length(data)
end

@contract Base.HashArrayMappedTries.entry_index(
    trie::Base.HashArrayMappedTries.HAMT,
    bi::Base.HashArrayMappedTries.BitmapIndex
) begin
    @ensures r -> 1 <= r <= 33
end

# base/abstractdict.jl: _tablesz(x) — intentionally tests signed overflow soundness!
# For Int64, `_tablesz(typemax(Int))` wraps `1 << 63 == typemin(Int) < 16`, so
# the verifier MUST NOT falsely prove `r >= 16`.
@contract Base._tablesz(x::T) where {T<:Integer} begin
    @requires x >= 0
    @ensures r -> r >= 16
end

# ============================================================================
# Part 2: Zero-`@inbounds` Wave 3A Domain Kernels for `ContractsPass`
# ============================================================================

# Modeled on `base/intfuncs.jl:1530` (`clamp!`) — zero `@inbounds`!
function wave3_clamp_vec!(x::Vector{Float64}, lo::Float64, hi::Float64)
    for i in 1:length(x)
        x[i] = clamp(x[i], lo, hi)
    end
    return x
end

# Modeled on `base/intfuncs.jl:1203` (`digits!` power-of-2 fast path) — zero `@inbounds`!
function wave3_digits_pow2!(a::Vector{Int}, n::Int, k::Int, mask::Int)
    for i in 1:length(a)
        a[i] = (n >> (k * (i - 1))) & mask
    end
    return a
end

# Modeled on `base/genericmemory.jl` / `base/slicearray.jl` contiguous copy — zero `@inbounds`!
function wave3_copy_slice!(dst::Vector{Float64}, src::Vector{Float64})
    for i in eachindex(dst, src)
        dst[i] = src[i]
    end
    return dst
end

# Modeled on `base/hamt.jl` sparse slot gather (disjoint element types: Float64 vs Int)
function wave3_hamt_gather!(dst::Vector{Float64}, table::Vector{Float64}, slots::Vector{Int})
    for i in eachindex(dst, slots)
        dst[i] = table[slots[i]]
    end
    return dst
end
@contract wave3_hamt_gather!(dst::Vector{Float64}, table::Vector{Float64}, slots::Vector{Int}) begin
    @requires checkbounds(Bool, table, slots)
end

function wave3_guarded_hamt_gather!(dst::Vector{Float64}, table::Vector{Float64}, slots::Vector{Int})
    checkbounds(Bool, table, slots) || throw(BoundsError(table, slots))
    return wave3_hamt_gather!(dst, table, slots)
end

# Same-type `Vector{Int}` gather: aliasing between `dst` and `slots` MUST block folding
# unless `!Base.mightalias(dst, slots)` is established!
function wave3_int_gather_aliased!(dst::Vector{Int}, table::Vector{Int}, slots::Vector{Int})
    for i in eachindex(dst, slots)
        dst[i] = table[slots[i]]
    end
    return dst
end
@contract wave3_int_gather_aliased!(dst::Vector{Int}, table::Vector{Int}, slots::Vector{Int}) begin
    @requires checkbounds(Bool, table, slots)
end

function wave3_int_gather_noalias!(dst::Vector{Int}, table::Vector{Int}, slots::Vector{Int})
    for i in eachindex(dst, slots)
        dst[i] = table[slots[i]]
    end
    return dst
end
@contract wave3_int_gather_noalias!(dst::Vector{Int}, table::Vector{Int}, slots::Vector{Int}) begin
    @requires checkbounds(Bool, table, slots)
    @requires !Base.mightalias(dst, slots)
end

# Guarded scalar clamp with precondition & postcondition -> dual-CodeInstance handoff!
function wave3_checked_clamp(x::Int, lo::Int, hi::Int)
    lo <= hi || throw(ArgumentError("lo must be <= hi"))
    return x > hi ? hi : (x < lo ? lo : x)
end
@contract wave3_checked_clamp(x::Int, lo::Int, hi::Int) begin
    @requires lo <= hi
    @ensures r -> lo <= r <= hi
end

function wave3_proved_clamp_caller(x::Int, lo::Int, hi::Int)
    if lo <= hi
        return wave3_checked_clamp(x, lo, hi)
    end
    return lo
end

function wave3_unproved_clamp_caller(x::Int, lo::Int, hi::Int)
    return wave3_checked_clamp(x, lo, hi)
end

# ============================================================================
# Verification & Pass Test Suite
# ============================================================================

@testset "Wave 3A: Base Collections, IntFuncs, Hashing, Reducedim & Memory Contracts" begin

    @testset "1. Proved out-of-line contracts on real Base methods" begin
        # Base.clamp(Int, Int, Int): `@requires lo <= hi` => `@ensures r -> lo <= r <= hi`
        rep_clamp = verify(Base.clamp, (Int, Int, Int))
        st_clamp = count_statuses(rep_clamp)
        @test st_clamp.proved == 1 && st_clamp.failed == 0 && st_clamp.needs == 0

        # Base.check_count(Int): `@requires count >= 0` => `@ensures r -> r >= 0`
        rep_cc = verify(Base.check_count, (Int,))
        st_cc = count_statuses(rep_cc)
        @test st_cc.proved == 1 && st_cc.failed == 0 && st_cc.needs == 0

        # Base.clamp!(Vector{Float64}, Float64, Float64): both loop @boundschecks proved!
        rep_clamp! = verify(Base.clamp!, (Vector{Float64}, Float64, Float64))
        st_clamp! = count_statuses(rep_clamp!)
        @test st_clamp!.proved == 2 && st_clamp!.failed == 0 && st_clamp!.needs == 0

        # Base._replace! with pure callback `abs`: ALL 7/7 @boundscheck obligations proved!
        rep_rep_pure = verify(Base._replace!, (typeof(abs), Vector{Int}, Vector{Int}, Int))
        st_rep_pure = count_statuses(rep_rep_pure)
        @test st_rep_pure.total == 7 && st_rep_pure.proved == 7 && st_rep_pure.failed == 0
    end

    @testset "2. Soundness wins: verifier catches unsafe @inbounds & overflow in Base" begin
        # (a) Base._replace! with opaque `Function` (which can mutate/shrink `A` during iteration,
        #     causing real heap OOB writes in `base/set.jl:943-962`): verifier MUST NOT prove it!
        rep_rep_impure = verify(Base._replace!, (Function, Vector{Int}, Vector{Int}, Int))
        st_rep_impure = count_statuses(rep_rep_impure)
        @test st_rep_impure.proved == 0
        @test st_rep_impure.failed + st_rep_impure.needs == 7

        # (b) Base.findminmax!: proves 6/10 boundschecks, flags 4 NEEDS on `Rval`/`Rind` lengths
        #     (directly pointing to the missing `ndims(Rind)` / `axes(Rind)` validation bug
        #     behind `findmin!([0], zeros(Int, 1, 0), [3, 1, 2])` OOB write in `base/reducedim.jl:1031`).
        rep_fm = verify(Base.findminmax!,
                        (typeof(identity), typeof(Base.isgreater), Vector{Int}, Vector{Int}, Vector{Int}))
        st_fm = count_statuses(rep_fm)
        @test st_fm.proved == 6 && st_fm.needs == 4 && st_fm.failed == 0

        # (c) Base._tablesz(Int): signed shift overflow (`_tablesz(typemax(Int)) == typemin(Int) < 16`)
        #     means `@ensures r -> r >= 16` is genuinely FALSE; verifier soundly rejects it!
        rep_ts = verify(Base._tablesz, (Int,))
        st_ts = count_statuses(rep_ts)
        @test st_ts.proved == 0 && st_ts.failed == 1
        @test Base._tablesz(typemax(Int)) < 16
    end

    @testset "3. ContractsPass @boundscheck folding & LLVM boundserror elimination" begin
        # (a) wave3_clamp_vec! (2/2 boundschecks folded, 0 LLVM boundserror)
        tt_clamp = (Vector{Float64}, Float64, Float64)
        nat_cl, _ = code_ircode_verified(wave3_clamp_vec!, tt_clamp; interp=Compiler.NativeInterpreter())
        con_cl, _ = code_ircode_verified(wave3_clamp_vec!, tt_clamp; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_cl).bc_true == 2
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_cl).bc_true == 2
        else
            @test count_boundschecks(con_cl).bc_true == 0
            @test count_boundschecks(con_cl).bc_false == 2
            comp_cl = compile_verified(wave3_clamp_vec!, tt_clamp; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_cl.mi, comp_cl.src)))
            v = [-2.0, 0.5, 3.0]
            @test invoke(wave3_clamp_vec!, comp_cl.ci, v, 0.0, 1.0) == [0.0, 0.5, 1.0]
        end

        # (b) wave3_digits_pow2! (1/1 boundscheck folded, 0 LLVM boundserror)
        tt_dig = (Vector{Int}, Int, Int, Int)
        nat_dg, _ = code_ircode_verified(wave3_digits_pow2!, tt_dig; interp=Compiler.NativeInterpreter())
        con_dg, _ = code_ircode_verified(wave3_digits_pow2!, tt_dig; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_dg).bc_true == 1
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_dg).bc_true == 1
        else
            @test count_boundschecks(con_dg).bc_true == 0
            @test count_boundschecks(con_dg).bc_false == 1
            comp_dg = compile_verified(wave3_digits_pow2!, tt_dig; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_dg.mi, comp_dg.src)))
            buf = zeros(Int, 4)
            @test invoke(wave3_digits_pow2!, comp_dg.ci, buf, 10, 1, 1) == [0, 1, 0, 1]
        end

        # (c) wave3_copy_slice! (2/2 boundschecks folded via `eachindex(dst, src)`)
        tt_cp = (Vector{Float64}, Vector{Float64})
        nat_cp, _ = code_ircode_verified(wave3_copy_slice!, tt_cp; interp=Compiler.NativeInterpreter())
        con_cp, _ = code_ircode_verified(wave3_copy_slice!, tt_cp; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_cp).bc_true == 2
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_cp).bc_true == 2
        else
            @test count_boundschecks(con_cp).bc_true == 0
            @test count_boundschecks(con_cp).bc_false == 2
            comp_cp = compile_verified(wave3_copy_slice!, tt_cp; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_cp.mi, comp_cp.src)))
        end

        # (d) wave3_hamt_gather! — public safety vs unchecked 3/3 folding + guarded handoff
        tt_hg = (Vector{Float64}, Vector{Float64}, Vector{Int})
        pub_hg, _ = code_ircode_verified(wave3_hamt_gather!, tt_hg; interp=ContractVerifyingInterpreter())
        unchk_hg, _ = code_ircode_unchecked(wave3_hamt_gather!, tt_hg)
        if CHECK_BOUNDS_YES
            @test count_boundschecks(pub_hg).bc_true == 3
            @test count_boundschecks(unchk_hg).bc_true == 3
        else
            # Public entry MUST keep `table[slots[i]]` checked
            @test count_boundschecks(pub_hg).bc_true == 1
            @test count_boundschecks(pub_hg).bc_false == 2
            # Unchecked root folds ALL 3/3 and removes LLVM boundserror
            @test count_boundschecks(unchk_hg).bc_true == 0
            @test count_boundschecks(unchk_hg).bc_false == 3
            comp_unchk_hg = compile_unchecked(wave3_hamt_gather!, tt_hg)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_unchk_hg.mi, comp_unchk_hg.src)))
        end
        comp_pub_hg = compile_verified(wave3_hamt_gather!, tt_hg; interp=ContractVerifyingInterpreter())
        @test_throws BoundsError invoke(wave3_hamt_gather!, comp_pub_hg.ci, zeros(3), [10.0, 20.0], [1, 2, 99])

        # Guarded caller proves precondition & hands off to UncheckedContractCacheOwner!
        interp_hg = ContractVerifyingInterpreter()
        ir_ghg, _ = code_ircode_verified(wave3_guarded_hamt_gather!, tt_hg; interp=interp_hg)
        @test any(t -> t[1] === :wave3_hamt_gather! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_ghg))
        @test interp_hg.stats.dual_entry_handoffs >= 1
        comp_ghg = compile_verified(wave3_guarded_hamt_gather!, tt_hg; interp=ContractVerifyingInterpreter())
        out_hg = zeros(3)
        @test invoke(wave3_guarded_hamt_gather!, comp_ghg.ci, out_hg, [10.0, 20.0, 30.0], [3, 1, 2]) == [30.0, 10.0, 20.0]
        @test_throws BoundsError invoke(wave3_guarded_hamt_gather!, comp_ghg.ci, out_hg, [10.0, 20.0], [1, 2, 99])

        # (e) Same-type Vector{Int} aliasing discipline: aliased keeps 1 check, noalias folds 3/3!
        tt_ig = (Vector{Int}, Vector{Int}, Vector{Int})
        ir_ia, _ = code_ircode_unchecked(wave3_int_gather_aliased!, tt_ig)
        ir_in, _ = code_ircode_unchecked(wave3_int_gather_noalias!, tt_ig)
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(ir_ia).bc_true == 1
            @test count_boundschecks(ir_in).bc_true == 0
            @test count_boundschecks(ir_in).bc_false == 3
        end
    end

    @testset "4. Dual-CodeInstance handoff, guard pruning & :noub effects on wave3_checked_clamp" begin
        rep_wc = verify(wave3_checked_clamp, (Int, Int, Int))
        @test count_statuses(rep_wc).proved == 1

        # Unchecked CI has noub === ALWAYS_FALSE and prunes `lo <= hi || throw(...)`
        eff_unchk = infer_effects_unchecked(wave3_checked_clamp, (Int, Int, Int))
        @test eff_unchk.noub === Compiler.ALWAYS_FALSE
        @test !Compiler.is_foldable(eff_unchk)
        ir_unchk, _ = code_ircode_unchecked(wave3_checked_clamp, (Int, Int, Int))
        @test !any(s -> s isa Compiler.ReturnNode && !isdefined(s, :val), ir_unchk.stmts.stmt)

        # Proved caller hands off to UncheckedContractCacheOwner AND remains :noub + :foldable
        interp_pc = ContractVerifyingInterpreter()
        ir_pc, _ = code_ircode_verified(wave3_proved_clamp_caller, (Int, Int, Int); interp=interp_pc)
        @test any(t -> t[1] === :wave3_checked_clamp && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_pc))
        @test interp_pc.stats.dual_entry_handoffs >= 1
        eff_pc = infer_effects_verified(wave3_proved_clamp_caller, (Int, Int, Int); interp=ContractVerifyingInterpreter())
        @test Compiler.is_noub(eff_pc) && Compiler.is_foldable(eff_pc)

        comp_pc = compile_verified(wave3_proved_clamp_caller, (Int, Int, Int); interp=ContractVerifyingInterpreter())
        @test invoke(wave3_proved_clamp_caller, comp_pc.ci, 15, 0, 10) == 10
        @test invoke(wave3_proved_clamp_caller, comp_pc.ci, -5, 0, 10) == 0
        @test invoke(wave3_proved_clamp_caller, comp_pc.ci, 5, 10, 0) == 10

        # Unproved caller stays on public ContractsCacheOwner and throws ArgumentError on lo > hi
        interp_uc = ContractVerifyingInterpreter()
        ir_uc, _ = code_ircode_verified(wave3_unproved_clamp_caller, (Int, Int, Int); interp=interp_uc)
        @test any(t -> t[1] === :wave3_checked_clamp && t[2] === ContractsCacheOwner(), invoked_targets(ir_uc))
        @test interp_uc.stats.dual_entry_handoffs == 0
        comp_uc = compile_verified(wave3_unproved_clamp_caller, (Int, Int, Int); interp=ContractVerifyingInterpreter())
        @test_throws ArgumentError invoke(wave3_unproved_clamp_caller, comp_uc.ci, 5, 10, 0)
    end

    @testset "5. Documented verifier gaps on real Wave 3A Base functions" begin
        # Gap 1: `copy(::Memory)` length preservation (`base/hamt.jl:78` `setindex_copy`)
        st_sc = count_statuses(verify(Base.HashArrayMappedTries.setindex_copy, (Memory{Any}, Any, Int)))
        @test st_sc.proved == 0 && (st_sc.needs + st_sc.failed) == 2

        # Gap 2: Unsigned cast `UInt64(length(arr))` & bit-intrinsic bounds (`count_ones`, `top_set_bit`)
        st_hb = count_statuses(verify(Base.hash_bytes, (Vector{UInt8}, UInt64, NTuple{4, UInt64})))
        @test st_hb.total == 19 && st_hb.proved == 0
        st_ei = count_statuses(verify(Base.HashArrayMappedTries.entry_index,
                                      (Base.HashArrayMappedTries.HAMT{Any, Any}, Base.HashArrayMappedTries.BitmapIndex)))
        @test st_ei.failed == 1
        st_nd = count_statuses(verify(Base.bit_ndigits0z, (UInt64,)))
        @test st_nd.failed == 1

        # Gap 3: Offset-loop indexing (`idx + i` for `i in 0:7` under `@requires 1 <= idx; idx + 7 <= length(arr)`)
        st_le = count_statuses(verify(Base.load_le_array, (Type{UInt64}, Vector{UInt8}, Int)))
        @test st_le.failed == 1

        # Gap 4: Non-Stage-1 boolean implication (`!r || x > 0`) & `Iterators.rest` index propagation
        st_p2 = count_statuses(verify(Base.ispow2, (Int,)))
        @test st_p2.skipped == 1
        st_au = count_statuses(verify(Base._indexed_allunique, (Vector{Int},)))
        @test st_au.failed == 1
    end

end

println("\nWave 3A contracts example completed successfully.")
