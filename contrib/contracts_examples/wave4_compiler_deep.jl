# This file is a part of Julia. License is MIT: https://julialang.org/license
#
# Wave 4F — Formalizing Deep Compiler Subsystems with `Base.Experimental.Contracts`
# and `Compiler.ContractsPass`.
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave4_compiler_deep.jl
#
# Scope (Wave 4F Remaining Compiler Deep Audit domain):
#   - `Compiler/src/typelattice.jl`            (`stoverwrite!`, `stoverwrite1!`, `strefine1!`)
#   - `Compiler/src/typeinfer.jl`              (`merge_call_chain!`)
#   - `Compiler/src/abstractinterpretation.jl` (`is_all_const_arg`, `argtype_by_index`, `any_conditional`, `find_constrained_arg`)
#   - `Compiler/src/typeutils.jl`              (`unionall_depth`)
#   - `Compiler/src/ssair/verify.jl`           (`count_int`)
#   - `Compiler/src/ssair/passes.jl`           (`compute_preds`)
#   - `Compiler/src/ssair/ir.jl`               (`complete` trailing-undef scan)

using Test
using InteractiveUtils: @activate
using Compiler

@activate Compiler

if !isdefined(Base.Experimental, :Contracts)
    Base.include(Base.Experimental, joinpath(@__DIR__, "..", "..", "base", "contracts.jl"))
end
using Base.Experimental.Contracts
using Compiler.ContractsPass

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

# ============================================================================
# Part 1: Out-of-Line `@contract` Specifications Attached Directly to
#         Real Wave 4F `Compiler` Functions
# ============================================================================

# 1.1 `Compiler.stoverwrite!` (Compiler/src/typelattice.jl:818)
@contract Compiler.stoverwrite!(state::Compiler.VarTable, newstate::Compiler.VarTable) begin
    @requires length(state) == length(newstate)
    @ensures length(state) == @old(length(state))
end

# 1.2 `Compiler.stoverwrite1!` (Compiler/src/typelattice.jl:825)
@contract Compiler.stoverwrite1!(state::Compiler.VarTable, change::Compiler.StateUpdate) begin
    @ensures length(state) == @old(length(state))
end

# 1.3 `Compiler.strefine1!` (Compiler/src/typelattice.jl:834)
@contract Compiler.strefine1!(state::Compiler.VarTable, refinement::Compiler.StateRefinement) begin
    @requires 1 <= refinement.slot <= length(state)
    @ensures length(state) == @old(length(state))
end

# 1.4 `Compiler.count_int` (Compiler/src/ssair/verify.jl:119)
@contract Compiler.count_int(val::Int, arr::Vector{Int}) begin
    @ensures r -> r >= 0
end

# 1.5 `Compiler.is_all_const_arg` (Compiler/src/abstractinterpretation.jl:1098)
@contract Compiler.is_all_const_arg(argtypes::Vector{Any}, start::Int) begin
    @requires 1 <= start <= length(argtypes) + 1
end

# 1.6 `Compiler.argtype_by_index` (Compiler/src/abstractinterpretation.jl:2150)
@contract Compiler.argtype_by_index(argtypes::Vector{Any}, i::Int) begin
    @requires length(argtypes) >= 1 && i >= 1
end

# 1.7 `Compiler.find_constrained_arg` (Compiler/src/abstractinterpretation.jl:1265)
# Probes Stage 1 `Union{Nothing, Int}` postcondition disjunction gap.
@contract Compiler.find_constrained_arg(cnd::Compiler.Conditional, fargs::Vector{Any}, sv::Compiler.InferenceState) begin
    @ensures r -> r === nothing || 1 <= r <= length(fargs)
end

# 1.8 `Compiler.unionall_depth` (Compiler/src/typeutils.jl:418)
# Probes Stage 1 non-counted `while isa(ua, UnionAll)` loop-accumulator gap.
@contract Compiler.unionall_depth(ua) begin
    @ensures r -> r >= 0
end

# 1.9 `Compiler.compute_preds` (Compiler/src/ssair/passes.jl:2414)
# Probes Stage 1 nested-call obligation gap while still folding public boundschecks.
@contract Compiler.compute_preds(
    bbs::Vector{Compiler.BasicBlock}, result_bbs::Vector{Int}, bb_rename_pred::Vector{Int}, i::Int) begin
    @requires 1 <= i <= length(result_bbs)
end

# ============================================================================
# Part 2: Faithful Wave 4F Compiler Kernels for `ContractsPass` Dual-Entry
#         Handoff and Unchecked `@boundscheck` Folding
#
# `ContractsPass` intentionally ignores foreign `@contract`s across root
# modules for codegen soundness (`_trusted_contract_of`), so we mirror key
# Wave 4F kernels locally to exercise BOTH public `ContractVerifyingInterpreter`
# AND verified-caller `UncheckedContractCacheOwner` handoff + LLVM codegen.
# ============================================================================

# 2.1 Mirror of `Compiler.stoverwrite!` (typelattice.jl:818)
function stoverwrite_kernel!(state::Vector{Int}, newstate::Vector{Int})
    for i in 1:length(state)
        state[i] = newstate[i]
    end
    return state
end
@contract stoverwrite_kernel!(state::Vector{Int}, newstate::Vector{Int}) begin
    @requires length(state) == length(newstate)
    @ensures length(state) == @old(length(state))
end

function proved_stoverwrite_caller!(state::Vector{Int}, newstate::Vector{Int})
    length(state) == length(newstate) || throw(DimensionMismatch("vartable length mismatch"))
    return stoverwrite_kernel!(state, newstate)
end

# 2.2 Mirror of `Compiler.strefine1!` (typelattice.jl:834)
function strefine1_kernel!(state::Vector{Int}, slot::Int, newval::Int)
    old = state[slot]
    state[slot] = old + newval
    return state
end
@contract strefine1_kernel!(state::Vector{Int}, slot::Int, newval::Int) begin
    @requires 1 <= slot <= length(state)
    @ensures length(state) == @old(length(state))
end

function proved_strefine1_caller!(state::Vector{Int}, slot::Int, newval::Int)
    (1 <= slot <= length(state)) || throw(BoundsError(state, slot))
    return strefine1_kernel!(state, slot, newval)
end

# 2.3 Mirror of `Compiler.count_int` (ssair/verify.jl:119)
function count_int_kernel(val::Int, arr::Vector{Int})
    n = 0
    for i in 1:length(arr)
        if arr[i] === val
            n += 1
        end
    end
    return n
end
@contract count_int_kernel(val::Int, arr::Vector{Int}) begin
    @ensures r -> r >= 0
end

# 2.4 Mirror of `Compiler.is_all_const_arg` (abstractinterpretation.jl:1098)
function is_all_const_arg_kernel(is_const::Vector{Bool}, start::Int)
    for i in start:length(is_const)
        is_const[i] || return false
    end
    return true
end
@contract is_all_const_arg_kernel(is_const::Vector{Bool}, start::Int) begin
    @requires 1 <= start <= length(is_const) + 1
end

function proved_is_all_const_caller(is_const::Vector{Bool}, start::Int)
    (1 <= start <= length(is_const) + 1) || throw(ArgumentError("start out of 1:(length+1)"))
    return is_all_const_arg_kernel(is_const, start)
end

# 2.5 Mirror of `Compiler.argtype_by_index` (abstractinterpretation.jl:2150)
function argtype_by_index_kernel(argtypes::Vector{Int}, has_va::Bool, i::Int)
    n = length(argtypes)
    if has_va
        return i >= n ? argtypes[n] : argtypes[i]
    else
        return i > n ? 0 : argtypes[i]
    end
end
@contract argtype_by_index_kernel(argtypes::Vector{Int}, has_va::Bool, i::Int) begin
    @requires length(argtypes) >= 1 && i >= 1
end

function proved_argtype_by_index_caller(argtypes::Vector{Int}, has_va::Bool, i::Int)
    (length(argtypes) >= 1 && i >= 1) || throw(ArgumentError("empty argtypes or non-positive index"))
    return argtype_by_index_kernel(argtypes, has_va, i)
end

# 2.6 Mirror of `Compiler.merge_call_chain!` reverse walk (typeinfer.jl:1221)
# Uses forward unit-step offset `k in 1:(n - ancestorid + 1)` with `frameid = n - k + 1`
# because negative-step `StepRange` (`n:-1:ancestorid`) introduces `overflow_case` calls
# outside Stage 1 (documented below in `merge_call_chain_steprange_gap!`).
function merge_call_chain_kernel!(cycleids::Vector{Int}, ancestorid::Int)
    n = length(cycleids)
    for k in 1:(n - ancestorid + 1)
        frameid = n - k + 1
        cycleids[frameid] == ancestorid && break
        cycleids[frameid] = ancestorid
    end
    return cycleids
end
@contract merge_call_chain_kernel!(cycleids::Vector{Int}, ancestorid::Int) begin
    @requires 1 <= ancestorid <= length(cycleids)
    @ensures length(cycleids) == @old(length(cycleids))
end

function proved_merge_call_chain_caller!(cycleids::Vector{Int}, ancestorid::Int)
    (1 <= ancestorid <= length(cycleids)) || throw(BoundsError(cycleids, ancestorid))
    return merge_call_chain_kernel!(cycleids, ancestorid)
end

# Negative-step StepRange gap probe (same algorithm using `length(cycleids):-1:ancestorid`)
function merge_call_chain_steprange_gap!(cycleids::Vector{Int}, ancestorid::Int)
    for frameid in length(cycleids):-1:ancestorid
        cycleids[frameid] == ancestorid && break
        cycleids[frameid] = ancestorid
    end
    return cycleids
end
@contract merge_call_chain_steprange_gap!(cycleids::Vector{Int}, ancestorid::Int) begin
    @requires 1 <= ancestorid <= length(cycleids)
    @ensures length(cycleids) == @old(length(cycleids))
end

# 2.7 Mirror of trailing-undef scan in `Compiler.complete` (ssair/ir.jl:2280)
function count_trailing_undefs_kernel(assigned::Vector{Bool})
    n = length(assigned)
    nundef = 0
    for k in 1:n
        idx = n - k + 1
        assigned[idx] && break
        nundef += 1
    end
    return nundef
end
@contract count_trailing_undefs_kernel(assigned::Vector{Bool}) begin
    @ensures r -> r >= 0
end

# ============================================================================
# Part 3: Verification, Auditing, and ContractsPass Validation Suite
# ============================================================================

@testset "Wave 4F — Deep Compiler Contracts & ContractsPass" begin

    @testset "1. Direct verification on real Wave 4F Compiler functions" begin
        rep_over = verify(Compiler.stoverwrite!, (Compiler.VarTable, Compiler.VarTable))
        @test rep_over.rcjulia_ok
        @test count(o -> o.status === :proved, rep_over.obligations) == 1
        @test all(o -> o.status === :proved, rep_over.obligations)

        rep_over1 = verify(Compiler.stoverwrite1!, (Compiler.VarTable, Compiler.StateUpdate))
        @test rep_over1.rcjulia_ok
        @test count(o -> o.status === :proved, rep_over1.obligations) == 1
        @test all(o -> o.status === :proved, rep_over1.obligations)

        rep_ref1 = verify(Compiler.strefine1!, (Compiler.VarTable, Compiler.StateRefinement))
        @test rep_ref1.rcjulia_ok
        @test count(o -> o.status === :proved, rep_ref1.obligations) == 1
        @test all(o -> o.status === :proved, rep_ref1.obligations)

        rep_cnt = verify(Compiler.count_int, (Int, Vector{Int}))
        @test rep_cnt.rcjulia_ok
        @test count(o -> o.status === :proved, rep_cnt.obligations) == 1
        @test all(o -> o.status === :proved, rep_cnt.obligations)

        # Real Compiler public boundscheck folding via ContractVerifyingInterpreter
        for (f, tt, expected_pub_folded) in Any[
            (Compiler.stoverwrite!, (Compiler.VarTable, Compiler.VarTable), 1),
            (Compiler.count_int, (Int, Vector{Int}), 2),
            (Compiler.any_conditional, (Vector{Any},), 2),
            (Compiler.find_constrained_arg, (Compiler.Conditional, Vector{Any}, Compiler.InferenceState), 1),
        ]
            nat_ir, _ = code_ircode_verified(f, tt; interp=Compiler.NativeInterpreter())
            pub_ir, _ = code_ircode_verified(f, tt; interp=ContractVerifyingInterpreter())
            nat_c = count_boundschecks(nat_ir)
            pub_c = count_boundschecks(pub_ir)
            @test nat_c.bc_false == 0
            if !CHECK_BOUNDS_YES
                @test pub_c.bc_false >= expected_pub_folded
                @test pub_c.bc_true == nat_c.bc_true - pub_c.bc_false
            end
        end

        # Documented Stage 1 verifier gaps on real Wave 4F Compiler routines
        rep_fca = verify(Compiler.find_constrained_arg, (Compiler.Conditional, Vector{Any}, Compiler.InferenceState))
        @test any(o -> o.status === :skipped, rep_fca.obligations) # Union{Nothing, Int} disjunction outside Stage 1

        rep_uad = verify(Compiler.unionall_depth, (Any,))
        @test any(o -> o.status === :failed, rep_uad.obligations) # while-loop accumulator needs explicit loop invariant

        rep_cp = verify(Compiler.compute_preds, (Vector{Compiler.BasicBlock}, Vector{Int}, Vector{Int}, Int))
        @test any(o -> o.status === :skipped, rep_cp.obligations) # nested helper obligations outside Stage 1
    end

    @testset "2. ContractsPass folding & dual-CodeInstance handoff on Wave 4F kernels" begin
        # 2a. stoverwrite_kernel!
        @test_verified stoverwrite_kernel!(Vector{Int}, Vector{Int})
        tt_so = (Vector{Int}, Vector{Int})
        nat_c = count_boundschecks(code_ircode_verified(stoverwrite_kernel!, tt_so; interp=Compiler.NativeInterpreter())[1])
        pub_c = count_boundschecks(code_ircode_verified(stoverwrite_kernel!, tt_so; interp=ContractVerifyingInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(stoverwrite_kernel!, tt_so)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 2 && pub_c.bc_false == 1 && pub_c.bc_true == 1
            @test unc_c.bc_true == 0 && unc_c.bc_false == 2
            unc_comp = compile_unchecked(stoverwrite_kernel!, tt_so)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_so = ContractVerifyingInterpreter()
        caller_ir_so, _ = code_ircode_verified(proved_stoverwrite_caller!, tt_so; interp=interp_so)
        @test any(t -> t[1] === :stoverwrite_kernel! && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_so))
        @test interp_so.stats.dual_entry_handoffs >= 1
        comp_so = compile_verified(proved_stoverwrite_caller!, tt_so; interp=ContractVerifyingInterpreter())
        dst = [1, 2, 3]; src = [10, 20, 30]
        @test invoke(proved_stoverwrite_caller!, comp_so.ci, dst, src) == [10, 20, 30]
        @test_throws DimensionMismatch invoke(proved_stoverwrite_caller!, comp_so.ci, [1, 2], [1])

        # 2b. strefine1_kernel!
        @test_verified strefine1_kernel!(Vector{Int}, Int, Int)
        tt_sr = (Vector{Int}, Int, Int)
        nat_c = count_boundschecks(code_ircode_verified(strefine1_kernel!, tt_sr; interp=Compiler.NativeInterpreter())[1])
        pub_c = count_boundschecks(code_ircode_verified(strefine1_kernel!, tt_sr; interp=ContractVerifyingInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(strefine1_kernel!, tt_sr)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 2 && pub_c.bc_false == 0 && pub_c.bc_true == 2
            @test unc_c.bc_true == 0 && unc_c.bc_false == 2
            unc_comp = compile_unchecked(strefine1_kernel!, tt_sr)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_sr = ContractVerifyingInterpreter()
        caller_ir_sr, _ = code_ircode_verified(proved_strefine1_caller!, tt_sr; interp=interp_sr)
        @test any(t -> t[1] === :strefine1_kernel! && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_sr))
        comp_sr = compile_verified(proved_strefine1_caller!, tt_sr; interp=ContractVerifyingInterpreter())
        @test invoke(proved_strefine1_caller!, comp_sr.ci, [5, 10, 15], 2, 7) == [5, 17, 15]
        @test_throws BoundsError invoke(proved_strefine1_caller!, comp_sr.ci, [5, 10], 4, 1)

        # 2c. count_int_kernel (public entry folds all boundschecks without any @requires)
        @test_verified count_int_kernel(Int, Vector{Int})
        tt_ci = (Int, Vector{Int})
        nat_c = count_boundschecks(code_ircode_verified(count_int_kernel, tt_ci; interp=Compiler.NativeInterpreter())[1])
        pub_c = count_boundschecks(code_ircode_verified(count_int_kernel, tt_ci; interp=ContractVerifyingInterpreter())[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 1 && pub_c.bc_true == 0 && pub_c.bc_false == 1
            pub_comp = compile_verified(count_int_kernel, tt_ci; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(pub_comp.mi, pub_comp.src)))
            @test invoke(count_int_kernel, pub_comp.ci, 2, [2, 1, 2, 3, 2]) === 3
        end

        # 2d. is_all_const_arg_kernel
        @test_verified is_all_const_arg_kernel(Vector{Bool}, Int)
        tt_ac = (Vector{Bool}, Int)
        nat_c = count_boundschecks(code_ircode_verified(is_all_const_arg_kernel, tt_ac; interp=Compiler.NativeInterpreter())[1])
        pub_c = count_boundschecks(code_ircode_verified(is_all_const_arg_kernel, tt_ac; interp=ContractVerifyingInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(is_all_const_arg_kernel, tt_ac)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 1 && pub_c.bc_true == 1 && pub_c.bc_false == 0
            @test unc_c.bc_true == 0 && unc_c.bc_false == 1
            unc_comp = compile_unchecked(is_all_const_arg_kernel, tt_ac)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_ac = ContractVerifyingInterpreter()
        caller_ir_ac, _ = code_ircode_verified(proved_is_all_const_caller, tt_ac; interp=interp_ac)
        @test any(t -> t[1] === :is_all_const_arg_kernel && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_ac))
        comp_ac = compile_verified(proved_is_all_const_caller, tt_ac; interp=ContractVerifyingInterpreter())
        @test invoke(proved_is_all_const_caller, comp_ac.ci, [false, true, true], 2) === true
        @test invoke(proved_is_all_const_caller, comp_ac.ci, [true, false, true], 2) === false
        @test invoke(proved_is_all_const_caller, comp_ac.ci, [false], 2) === true
        @test_throws ArgumentError invoke(proved_is_all_const_caller, comp_ac.ci, [true], 0)

        # 2e. argtype_by_index_kernel
        @test_verified argtype_by_index_kernel(Vector{Int}, Bool, Int)
        tt_ai = (Vector{Int}, Bool, Int)
        nat_c = count_boundschecks(code_ircode_verified(argtype_by_index_kernel, tt_ai; interp=Compiler.NativeInterpreter())[1])
        pub_c = count_boundschecks(code_ircode_verified(argtype_by_index_kernel, tt_ai; interp=ContractVerifyingInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(argtype_by_index_kernel, tt_ai)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 3
            @test unc_c.bc_true == 0 && unc_c.bc_false == 3
            unc_comp = compile_unchecked(argtype_by_index_kernel, tt_ai)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_ai = ContractVerifyingInterpreter()
        caller_ir_ai, _ = code_ircode_verified(proved_argtype_by_index_caller, tt_ai; interp=interp_ai)
        @test any(t -> t[1] === :argtype_by_index_kernel && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_ai))
        comp_ai = compile_verified(proved_argtype_by_index_caller, tt_ai; interp=ContractVerifyingInterpreter())
        @test invoke(proved_argtype_by_index_caller, comp_ai.ci, [10, 20, 30], true, 5) === 30
        @test invoke(proved_argtype_by_index_caller, comp_ai.ci, [10, 20, 30], false, 5) === 0
        @test invoke(proved_argtype_by_index_caller, comp_ai.ci, [10, 20, 30], false, 2) === 20
        @test_throws ArgumentError invoke(proved_argtype_by_index_caller, comp_ai.ci, Int[], false, 1)

        # 2f. merge_call_chain_kernel! (reverse-step loop `length:-1:ancestorid`)
        @test_verified merge_call_chain_kernel!(Vector{Int}, Int)
        tt_mc = (Vector{Int}, Int)
        nat_c = count_boundschecks(code_ircode_verified(merge_call_chain_kernel!, tt_mc; interp=Compiler.NativeInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(merge_call_chain_kernel!, tt_mc)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 2
            @test unc_c.bc_true == 0 && unc_c.bc_false == 2
            unc_comp = compile_unchecked(merge_call_chain_kernel!, tt_mc)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_mc = ContractVerifyingInterpreter()
        caller_ir_mc, _ = code_ircode_verified(proved_merge_call_chain_caller!, tt_mc; interp=interp_mc)
        @test any(t -> t[1] === :merge_call_chain_kernel! && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_mc))
        comp_mc = compile_verified(proved_merge_call_chain_caller!, tt_mc; interp=ContractVerifyingInterpreter())
        @test invoke(proved_merge_call_chain_caller!, comp_mc.ci, [1, 2, 3, 4], 2) == [1, 2, 2, 2]
        @test_throws BoundsError invoke(proved_merge_call_chain_caller!, comp_mc.ci, [1, 2], 5)

        # Documented Stage 1 gap: negative-step `StepRange` (`n:-1:ancestorid`) emits an
        # `overflow_case` call, preventing boundscheck folding of `cycleids[frameid]`.
        if !CHECK_BOUNDS_YES
            gap_unc_c = count_boundschecks(code_ircode_unchecked(merge_call_chain_steprange_gap!, tt_mc)[1])
            @test gap_unc_c.bc_true >= 1
        end

        # 2g. count_trailing_undefs_kernel (indexed reverse scan `n - k + 1` public folding)
        @test_verified count_trailing_undefs_kernel(Vector{Bool})
        tt_tu = (Vector{Bool},)
        nat_c = count_boundschecks(code_ircode_verified(count_trailing_undefs_kernel, tt_tu; interp=Compiler.NativeInterpreter())[1])
        pub_c = count_boundschecks(code_ircode_verified(count_trailing_undefs_kernel, tt_tu; interp=ContractVerifyingInterpreter())[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 1 && pub_c.bc_true == 0 && pub_c.bc_false == 1
            pub_comp = compile_verified(count_trailing_undefs_kernel, tt_tu; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(pub_comp.mi, pub_comp.src)))
            @test invoke(count_trailing_undefs_kernel, pub_comp.ci, [true, false, false]) === 2
        end
    end
end

println("Wave 4F Deep Compiler contracts & ContractsPass suite passed cleanly!")
