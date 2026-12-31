# This file is a part of Julia. License is MIT: https://julialang.org/license

# Wave 4B Formalization Example: Base Concurrency, Tasks, Channels, Locks,
# AsyncMap, Threading, Cancellation, Atomics, ScopedValues & LinkedList
#
# Demonstrates out-of-line `@contract` specifications (`Base.Experimental.Contracts`),
# static `verify(...)` auditing on real `Base` concurrency methods, and
# `Compiler.ContractsPass` `@boundscheck` folding, LLVM `boundserror` elimination,
# dual-CodeInstance handoff, aliasing discipline, and soundness/gap analysis across
# the Wave 4B domain:
#   - `base/channels.jl` (`isbuffered`, buffered drain kernels)
#   - `base/asyncmap.jl` (`verify_batch_size`, `verify_ntasks`, batch scatter kernels)
#   - `base/threadingconstructs.jl` (`_comprehension_widened_eltype`, `_sym_to_tpid`,
#     `@threads` work-distribution & chunk-map kernels)
#   - `base/cancellation.jl` (`_nslots`, `_find_slot`, `_free_slot`, `severity`)
#   - `base/lock.jl` (`OncePerThread` `getindex`, `fill_monotonic!`, `copyto_monotonic!`,
#     `Semaphore` permit transition)
#   - `base/linked_list.jl` (`IntrusiveLinkedList` `length`)
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave4_base_concurrency.jl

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
# Part 1: Out-of-line `@contract` Specifications on Real `Base` Concurrency Methods
# ============================================================================

# base/asyncmap.jl: verify_batch_size(batch_size)
@contract Base.verify_batch_size(batch_size::Any) begin
    @requires batch_size >= 1
    @ensures r -> r >= 1
end

# base/asyncmap.jl: verify_ntasks(iterable, ntasks) — documents branch-merge gap
@contract Base.verify_ntasks(iterable::Any, ntasks::Any) begin
    @requires ntasks >= 0
    @ensures r -> r >= 1
end

# base/threadingconstructs.jl: _comprehension_widened_eltype(result, ::Type{T}, i)
@contract Base.Threads._comprehension_widened_eltype(
    result::AbstractArray, ::Type{T}, i::Int
) where {T} begin
    @requires 1 <= i <= length(result)
end

# base/cancellation.jl: WaitEntry1 / WaitEntry2 slot count & lookup invariants
@contract Base._nslots(w::Base.WaitEntry1) begin
    @ensures r -> r == 1
end

@contract Base._nslots(w::Base.WaitEntry2) begin
    @ensures r -> r == 2
end

@contract Base._find_slot(w::Base.WaitEntry1, owner::Any) begin
    @ensures r -> 0 <= r <= 1
end

@contract Base._find_slot(w::Base.WaitEntry2, owner::Any) begin
    @ensures r -> 0 <= r <= 2
end

@contract Base._free_slot(w::Base.WaitEntry1) begin
    @ensures r -> 0 <= r <= 1
end

@contract Base._free_slot(w::Base.WaitEntry2) begin
    @ensures r -> 0 <= r <= 2
end

# base/cancellation.jl: severity(::CancellationRequest) (UInt8 field gap)
@contract Base.severity(cr::Base.CancellationRequest) begin
    @ensures r -> r >= 0x00
end

# base/channels.jl: isbuffered(::Channel) (non-Stage-1 boolean equality gap)
@contract Base.isbuffered(c::Channel) begin
    @ensures r -> r == (c.sz_max != 0)
end

# base/threadingconstructs.jl: _sym_to_tpid(::Symbol) (Int8 return gap)
@contract Base.Threads._sym_to_tpid(tp::Symbol) begin
    @ensures r -> -1 <= r <= 1
end

# base/lock.jl: AtomicMemory monotonic fill/copy helpers (AtomicMemory gap)
@contract Base.fill_monotonic!(dest::AtomicMemory, x::Any) begin
    @ensures r -> r === dest
end

@contract Base.copyto_monotonic!(dest::AtomicMemory, src::Any) begin
    @requires length(src) <= length(dest)
    @ensures r -> r === dest
end

# base/linked_list.jl: IntrusiveLinkedList length — wrapping Int loop soundness!
@contract Base.length(q::Base.IntrusiveLinkedList) begin
    @ensures r -> r >= 0
end

# ============================================================================
# Part 2: Zero-`@inbounds` Wave 4B Concurrency Kernels for `ContractsPass`
# ============================================================================

# Modeled on `base/channels.jl` & `base/asyncmap.jl` bounded batch drain — zero `@inbounds`!
function wave4_channel_batch_drain!(dst::Vector{Float64}, buf::Vector{Float64}, n::Int)
    (0 <= n && n <= length(dst) && n <= length(buf)) || throw(ArgumentError("invalid batch size"))
    for i in 1:n
        dst[i] = buf[i]
    end
    return n
end

# Same kernel using `min(length(dst), length(buf))` — documents `min` propagation gap.
function wave4_channel_batch_drain_min!(dst::Vector{Float64}, buf::Vector{Float64}, n::Int)
    0 <= n <= min(length(dst), length(buf)) || throw(ArgumentError("invalid batch size"))
    for i in 1:n
        dst[i] = buf[i]
    end
    return n
end

# Modeled on `base/threadingconstructs.jl` contiguous worker copy — zero `@inbounds`!
function wave4_threads_copy_buf!(dst::Vector{Float64}, src::Vector{Float64})
    for i in eachindex(dst, src)
        dst[i] = src[i] * 2.0 + 1.0
    end
    return dst
end

# Modeled on `base/threadingconstructs.jl:415-420` per-thread chunk map — zero `@inbounds`!
function wave4_chunk_range_map!(dst::Vector{Float64}, src::Vector{Float64}, first_i::Int, last_i::Int)
    for i in first_i:last_i
        dst[i] = src[i] * 2.0 + 1.0
    end
    return dst
end
@contract wave4_chunk_range_map!(dst::Vector{Float64}, src::Vector{Float64}, first_i::Int, last_i::Int) begin
    @requires 1 <= first_i
    @requires last_i <= length(src)
    @requires length(dst) == length(src)
end

function wave4_guarded_chunk_map!(dst::Vector{Float64}, src::Vector{Float64}, first_i::Int, last_i::Int)
    (1 <= first_i && last_i <= length(src) && length(dst) == length(src)) ||
        throw(ArgumentError("invalid chunk range"))
    return wave4_chunk_range_map!(dst, src, first_i, last_i)
end

# Modeled on `base/threadingconstructs.jl:483-509` (`_work_distribution_code` divrem arithmetic)
# — documents nonlinear `divrem` + `tid * len` verifier gap.
function wave4_threads_divrem_map!(dst::Vector{Float64}, src::Vector{Float64}, tid::Int, nthreads::Int)
    lenr = length(src)
    lenr == length(dst) || throw(DimensionMismatch("length mismatch"))
    nthreads >= 1 || throw(ArgumentError("nthreads must be >= 1"))
    1 <= tid <= nthreads || throw(ArgumentError("tid out of range"))
    len, rem = divrem(lenr, nthreads)
    if len == 0
        tid > rem && return dst
        len, rem = 1, 0
    end
    loop_first = 1 + ((tid - 1) * len)
    loop_last = loop_first + len - 1
    if rem > 0
        if tid <= rem
            loop_first += (tid - 1)
            loop_last += tid
        else
            loop_first += rem
            loop_last += rem
        end
    end
    for i in loop_first:loop_last
        dst[i] = src[i] * 2.0 + 1.0
    end
    return dst
end

# Modeled on `base/asyncmap.jl:251-252` (`setresult!(results, v, indices[j])`) — disjoint types!
function wave4_asyncmap_scatter!(results::Vector{Float64}, vals::Vector{Float64}, indices::Vector{Int})
    for j in eachindex(vals, indices)
        results[indices[j]] = vals[j]
    end
    return results
end
@contract wave4_asyncmap_scatter!(results::Vector{Float64}, vals::Vector{Float64}, indices::Vector{Int}) begin
    @requires checkbounds(Bool, results, indices)
end

function wave4_guarded_asyncmap_scatter!(results::Vector{Float64}, vals::Vector{Float64}, indices::Vector{Int})
    checkbounds(Bool, results, indices) || throw(BoundsError(results, indices))
    return wave4_asyncmap_scatter!(results, vals, indices)
end

# Same-type `Vector{Int}` asyncmap scatter: aliasing between `results` and `indices` MUST
# prevent folding `results[indices[j]]` unless `!Base.mightalias(results, indices)` holds!
function wave4_int_scatter_aliased!(results::Vector{Int}, vals::Vector{Int}, indices::Vector{Int})
    for j in eachindex(vals, indices)
        results[indices[j]] = vals[j]
    end
    return results
end
@contract wave4_int_scatter_aliased!(results::Vector{Int}, vals::Vector{Int}, indices::Vector{Int}) begin
    @requires checkbounds(Bool, results, indices)
end

function wave4_int_scatter_noalias!(results::Vector{Int}, vals::Vector{Int}, indices::Vector{Int})
    for j in eachindex(vals, indices)
        results[indices[j]] = vals[j]
    end
    return results
end
@contract wave4_int_scatter_noalias!(results::Vector{Int}, vals::Vector{Int}, indices::Vector{Int}) begin
    @requires checkbounds(Bool, results, indices)
    @requires !Base.mightalias(results, indices)
end

# Modeled on `base/lock.jl:662` (`Semaphore` permit transition) — dual-CodeInstance handoff!
function wave4_sem_next_count(curr_cnt::Int, sem_size::Int)
    (0 <= curr_cnt && curr_cnt < sem_size) || throw(ArgumentError("semaphore permit unavailable"))
    return curr_cnt + 1
end
@contract wave4_sem_next_count(curr_cnt::Int, sem_size::Int) begin
    @requires 0 <= curr_cnt
    @requires curr_cnt < sem_size
    @ensures r -> 1 <= r <= sem_size
end

function wave4_proved_sem_caller(curr_cnt::Int, sem_size::Int)
    if 0 <= curr_cnt && curr_cnt < sem_size
        return wave4_sem_next_count(curr_cnt, sem_size)
    end
    return sem_size
end

function wave4_unproved_sem_caller(curr_cnt::Int, sem_size::Int)
    return wave4_sem_next_count(curr_cnt, sem_size)
end

# ============================================================================
# Verification & Pass Test Suite
# ============================================================================

@testset "Wave 4B: Base Concurrency Contracts & Pass Verification" begin

    @testset "1. Proved out-of-line contracts on real Base concurrency methods" begin
        # base/asyncmap.jl: verify_batch_size(Int)
        st_bs = count_statuses(verify(Base.verify_batch_size, (Int,)))
        @test st_bs.proved == 1 && st_bs.failed == 0 && st_bs.needs == 0

        # base/threadingconstructs.jl: _comprehension_widened_eltype (`@inbounds result[j]` proved!)
        st_cw = count_statuses(verify(Base.Threads._comprehension_widened_eltype,
                                      (Vector{Any}, Type{Int}, Int)))
        @test st_cw.proved == 1 && st_cw.failed == 0 && st_cw.needs == 0

        # base/cancellation.jl: WaitEntry1 / WaitEntry2 slot count & lookup contracts (6 methods)
        for (f, tt) in (
            (Base._nslots,    (Base.WaitEntry1,)),
            (Base._nslots,    (Base.WaitEntry2,)),
            (Base._find_slot, (Base.WaitEntry1, Any)),
            (Base._find_slot, (Base.WaitEntry2, Any)),
            (Base._free_slot, (Base.WaitEntry1,)),
            (Base._free_slot, (Base.WaitEntry2,)),
        )
            st = count_statuses(verify(f, tt))
            @test st.proved == 1 && st.failed == 0 && st.needs == 0
        end
    end

    @testset "2. Soundness wins: cross-field atomic @inbounds & wrapping loop counters" begin
        # (a) base/lock.jl:1028 OncePerThread.getindex uses `@inbounds xs[tid]` after checking
        #     `tid <= length(ss)` (relying on the cross-field atomic invariant `length(xs) >= length(ss)`).
        #     The verifier soundly refuses to prove `@inbounds xs[tid]` without that invariant!
        st_opt = count_statuses(verify(Base.getindex, (Base.OncePerThread{Int, typeof(one)}, Int)))
        @test st_opt.proved == 0 && st_opt.needs == 1 && st_opt.failed == 0

        # (b) base/linked_list.jl:28 length(::IntrusiveLinkedList) increments `i += 1` in an
        #     unbounded while-loop; signed Int64 wraparound means `r >= 0` is not guaranteed
        #     without a termination/acyclicity bound, so the verifier soundly rejects it.
        st_ll = count_statuses(verify(Base.length, (Base.IntrusiveLinkedList{Base.LinkedListItem{Int}},)))
        @test st_ll.proved == 0 && st_ll.failed == 1
    end

    @testset "3. ContractsPass @boundscheck folding & LLVM boundserror elimination" begin
        # (a) wave4_channel_batch_drain! (2/2 boundschecks folded, 0 LLVM boundserror)
        tt_drain = (Vector{Float64}, Vector{Float64}, Int)
        nat_dr, _ = code_ircode_verified(wave4_channel_batch_drain!, tt_drain; interp=Compiler.NativeInterpreter())
        con_dr, _ = code_ircode_verified(wave4_channel_batch_drain!, tt_drain; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_dr).bc_true == 2
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_dr).bc_true == 2
        else
            @test count_boundschecks(con_dr).bc_true == 0
            @test count_boundschecks(con_dr).bc_false == 2
            comp_dr = compile_verified(wave4_channel_batch_drain!, tt_drain; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_dr.mi, comp_dr.src)))
            dst = zeros(4); src = [10.0, 20.0, 30.0, 40.0]
            @test invoke(wave4_channel_batch_drain!, comp_dr.ci, dst, src, 3) == 3
            @test dst == [10.0, 20.0, 30.0, 0.0]
            @test_throws ArgumentError invoke(wave4_channel_batch_drain!, comp_dr.ci, dst, src, 5)
        end

        # (b) wave4_threads_copy_buf! (2/2 boundschecks folded via `eachindex(dst, src)`)
        tt_cp = (Vector{Float64}, Vector{Float64})
        nat_cp, _ = code_ircode_verified(wave4_threads_copy_buf!, tt_cp; interp=Compiler.NativeInterpreter())
        con_cp, _ = code_ircode_verified(wave4_threads_copy_buf!, tt_cp; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_cp).bc_true == 2
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_cp).bc_true == 2
        else
            @test count_boundschecks(con_cp).bc_true == 0
            @test count_boundschecks(con_cp).bc_false == 2
            comp_cp = compile_verified(wave4_threads_copy_buf!, tt_cp; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_cp.mi, comp_cp.src)))
            dst = zeros(3)
            @test invoke(wave4_threads_copy_buf!, comp_cp.ci, dst, [1.0, 2.0, 3.0]) == [3.0, 5.0, 7.0]
        end

        # (c) wave4_chunk_range_map! — public keeps 2/2 checked; unchecked folds 2/2 + guarded handoff
        tt_ch = (Vector{Float64}, Vector{Float64}, Int, Int)
        pub_ch, _ = code_ircode_verified(wave4_chunk_range_map!, tt_ch; interp=ContractVerifyingInterpreter())
        unc_ch, _ = code_ircode_unchecked(wave4_chunk_range_map!, tt_ch)
        if CHECK_BOUNDS_YES
            @test count_boundschecks(pub_ch).bc_true == 2
            @test count_boundschecks(unc_ch).bc_true == 2
        else
            @test count_boundschecks(pub_ch).bc_true == 2
            @test count_boundschecks(unc_ch).bc_true == 0
            @test count_boundschecks(unc_ch).bc_false == 2
            comp_unc_ch = compile_unchecked(wave4_chunk_range_map!, tt_ch)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_unc_ch.mi, comp_unc_ch.src)))
        end
        interp_ch = ContractVerifyingInterpreter()
        ir_gch, _ = code_ircode_verified(wave4_guarded_chunk_map!, tt_ch; interp=interp_ch)
        @test any(t -> t[1] === :wave4_chunk_range_map! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_gch))
        @test interp_ch.stats.dual_entry_handoffs >= 1
        comp_gch = compile_verified(wave4_guarded_chunk_map!, tt_ch; interp=ContractVerifyingInterpreter())
        dst_ch = zeros(4)
        @test invoke(wave4_guarded_chunk_map!, comp_gch.ci, dst_ch, [1.0, 2.0, 3.0, 4.0], 2, 3) == [0.0, 5.0, 7.0, 0.0]
        @test_throws ArgumentError invoke(wave4_guarded_chunk_map!, comp_gch.ci, dst_ch, [1.0, 2.0, 3.0, 4.0], 0, 3)

        # (d) wave4_asyncmap_scatter! — public keeps `results[indices[j]]` checked; unchecked folds 3/3!
        tt_sc = (Vector{Float64}, Vector{Float64}, Vector{Int})
        pub_sc, _ = code_ircode_verified(wave4_asyncmap_scatter!, tt_sc; interp=ContractVerifyingInterpreter())
        unc_sc, _ = code_ircode_unchecked(wave4_asyncmap_scatter!, tt_sc)
        if CHECK_BOUNDS_YES
            @test count_boundschecks(pub_sc).bc_true == 3
            @test count_boundschecks(unc_sc).bc_true == 3
        else
            @test count_boundschecks(pub_sc).bc_true == 1
            @test count_boundschecks(pub_sc).bc_false == 2
            @test count_boundschecks(unc_sc).bc_true == 0
            @test count_boundschecks(unc_sc).bc_false == 3
            comp_unc_sc = compile_unchecked(wave4_asyncmap_scatter!, tt_sc)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_unc_sc.mi, comp_unc_sc.src)))
        end
        comp_pub_sc = compile_verified(wave4_asyncmap_scatter!, tt_sc; interp=ContractVerifyingInterpreter())
        @test_throws BoundsError invoke(wave4_asyncmap_scatter!, comp_pub_sc.ci, zeros(3), [1.0, 2.0], [1, 99])

        interp_sc = ContractVerifyingInterpreter()
        ir_gsc, _ = code_ircode_verified(wave4_guarded_asyncmap_scatter!, tt_sc; interp=interp_sc)
        @test any(t -> t[1] === :wave4_asyncmap_scatter! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_gsc))
        @test interp_sc.stats.dual_entry_handoffs >= 1
        comp_gsc = compile_verified(wave4_guarded_asyncmap_scatter!, tt_sc; interp=ContractVerifyingInterpreter())
        out_sc = zeros(3)
        @test invoke(wave4_guarded_asyncmap_scatter!, comp_gsc.ci, out_sc, [10.0, 30.0], [3, 1]) == [30.0, 0.0, 10.0]
        @test_throws BoundsError invoke(wave4_guarded_asyncmap_scatter!, comp_gsc.ci, out_sc, [10.0, 30.0], [3, 99])

        # (e) Same-type Vector{Int} aliasing discipline: aliased keeps 1 check, noalias folds 3/3!
        tt_is = (Vector{Int}, Vector{Int}, Vector{Int})
        ir_sa, _ = code_ircode_unchecked(wave4_int_scatter_aliased!, tt_is)
        ir_sn, _ = code_ircode_unchecked(wave4_int_scatter_noalias!, tt_is)
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(ir_sa).bc_true == 1
            @test count_boundschecks(ir_sn).bc_true == 0
            @test count_boundschecks(ir_sn).bc_false == 3
        end
    end

    @testset "4. Dual-CodeInstance handoff, guard pruning & :noub effects on Semaphore transition" begin
        rep_sem = verify(wave4_sem_next_count, (Int, Int))
        @test count_statuses(rep_sem).proved == 1

        # Unchecked CI has noub === ALWAYS_FALSE and prunes the throwing guard
        eff_unchk = infer_effects_unchecked(wave4_sem_next_count, (Int, Int))
        @test eff_unchk.noub === Compiler.ALWAYS_FALSE
        @test !Compiler.is_foldable(eff_unchk)
        ir_unchk, _ = code_ircode_unchecked(wave4_sem_next_count, (Int, Int))
        @test !any(s -> s isa Compiler.ReturnNode && !isdefined(s, :val), ir_unchk.stmts.stmt)

        # Proved caller hands off to UncheckedContractCacheOwner AND remains :noub + :foldable
        interp_ps = ContractVerifyingInterpreter()
        ir_ps, _ = code_ircode_verified(wave4_proved_sem_caller, (Int, Int); interp=interp_ps)
        @test any(t -> t[1] === :wave4_sem_next_count && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_ps))
        @test interp_ps.stats.dual_entry_handoffs >= 1
        eff_ps = infer_effects_verified(wave4_proved_sem_caller, (Int, Int); interp=ContractVerifyingInterpreter())
        @test Compiler.is_noub(eff_ps) && Compiler.is_foldable(eff_ps)

        comp_ps = compile_verified(wave4_proved_sem_caller, (Int, Int); interp=ContractVerifyingInterpreter())
        @test invoke(wave4_proved_sem_caller, comp_ps.ci, 2, 4) == 3
        @test invoke(wave4_proved_sem_caller, comp_ps.ci, 4, 4) == 4

        # Unproved caller stays on public ContractsCacheOwner and throws ArgumentError on invalid state
        interp_us = ContractVerifyingInterpreter()
        ir_us, _ = code_ircode_verified(wave4_unproved_sem_caller, (Int, Int); interp=interp_us)
        @test any(t -> t[1] === :wave4_sem_next_count && t[2] === ContractsCacheOwner(), invoked_targets(ir_us))
        @test interp_us.stats.dual_entry_handoffs == 0
        comp_us = compile_verified(wave4_unproved_sem_caller, (Int, Int); interp=ContractVerifyingInterpreter())
        @test_throws ArgumentError invoke(wave4_unproved_sem_caller, comp_us.ci, 4, 4)
    end

    @testset "5. Documented verifier gaps on real Wave 4B concurrency code" begin
        # Gap 1: Nonlinear `divrem` + `tid * len` work-distribution arithmetic (`base/threadingconstructs.jl:483-509`)
        #        and `min(length(dst), length(buf))` upper-bound propagation
        ir_dv, _ = code_ircode_verified(wave4_threads_divrem_map!, (Vector{Float64}, Vector{Float64}, Int, Int);
                                        interp=ContractVerifyingInterpreter())
        @test count_boundschecks(ir_dv).bc_true == 2
        ir_mn, _ = code_ircode_verified(wave4_channel_batch_drain_min!, (Vector{Float64}, Vector{Float64}, Int);
                                        interp=ContractVerifyingInterpreter())
        @test count_boundschecks(ir_mn).bc_true == 2

        # Gap 2: `AtomicMemory` operations & `===` identity postconditions (`base/lock.jl:859-876`)
        st_fm = count_statuses(verify(Base.fill_monotonic!, (AtomicMemory{UInt8}, UInt8)))
        @test st_fm.skipped == 1 && st_fm.proved == 0
        st_cm = count_statuses(verify(Base.copyto_monotonic!, (AtomicMemory{Int}, Vector{Int})))
        @test st_cm.skipped == 2 && st_cm.proved == 0

        # Gap 3: Branch-merge over `max(1, min(100, length(iterable)))` in `base/asyncmap.jl:116` (`verify_ntasks`)
        st_vn = count_statuses(verify(Base.verify_ntasks, (Vector{Int}, Int)))
        @test st_vn.failed == 1 && st_vn.proved == 0

        # Gap 4: Non-Stage-1 boolean equality (`Channel.isbuffered`) and narrow integer widths
        #        (`UInt8` in `CancellationRequest.severity`, `Int8` in `Threads._sym_to_tpid`)
        @test count_statuses(verify(Base.isbuffered, (Channel{Int},))).skipped == 1
        @test count_statuses(verify(Base.severity, (Base.CancellationRequest,))).skipped == 1
        @test count_statuses(verify(Base.Threads._sym_to_tpid, (Symbol,))).skipped == 1
    end

end

println("\nWave 4B concurrency contracts example completed successfully.")
