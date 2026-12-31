# This file is a part of Julia. License is MIT: https://julialang.org/license
#
# Wave 3C — Formalizing Core Compiler Passes with `Base.Experimental.Contracts`
# and `Compiler.ContractsPass`.
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave3_compiler_core.jl
#
# Scope (Wave 3C Compiler domain):
#   - `Compiler/src/abstractinterpretation.jl` (`intersect_alias_tables!`, `clear_slot_aliases!`, `collect_argtypes`, `override_effects`)
#   - `Compiler/src/ssair/passes.jl`           (`compute_succs`, `form_new_preserves`, `follow_map`, `cfg_simplify!` prefix sums)
#   - `Compiler/src/ssair/inlining.jl`         (`PhiNode` edge remapping)
#   - `Compiler/src/ssair/irinterp.jl`         (`is_all_const_call`)
#   - `Compiler/src/tfuncs.jl`                 (`find_tfunc`, `get_atomic_order`, `try_compute_fieldidx`)
#   - `Compiler/src/verifytrim.jl`             (`has_unstable_arg`, `argument_name`)
#   - `Compiler/src/methodtable.jl`            (`getindex(::MethodLookupResult, ::Int)`)
#   - `Compiler/src/optimize.jl`               (`cumsum_ssamap!`)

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
#         Real `Compiler` Functions
# ============================================================================

# 1.1 `Compiler.intersect_alias_tables!` (Compiler/src/abstractinterpretation.jl:4671)
@contract Compiler.intersect_alias_tables!(dest::Vector{Int}, src::Vector{Int}) begin
    @requires length(dest) == length(src)
    @ensures length(dest) == @old(length(dest))
end

# 1.2 `Compiler.clear_slot_aliases!` (Compiler/src/abstractinterpretation.jl:5109)
@contract Compiler.clear_slot_aliases!(aliases::Vector{Int}, slot::Int) begin
    @requires 1 <= slot <= length(aliases)
    @ensures length(aliases) == @old(length(aliases))
end

# 1.3 `Compiler.follow_map` (Compiler/src/ssair/passes.jl:2407)
@contract Compiler.follow_map(map::Vector{Int}, idx::Int) begin
    @requires 1 <= idx <= length(map)
    @ensures r -> 1 <= r <= length(map)
end

# 1.4 `Compiler.TrimVerifier.has_unstable_arg` (Compiler/src/verifytrim.jl:114)
@contract Compiler.TrimVerifier.has_unstable_arg(
    codeinfo::Core.CodeInfo, sptypes::Vector{Compiler.VarState}, args, startidx::Int) begin
    @requires startidx >= 0
end

# 1.5 `Compiler.TrimVerifier.argument_name` (Compiler/src/verifytrim.jl:101)
@contract Compiler.TrimVerifier.argument_name(codeinfo::Core.CodeInfo, arg::Core.Argument) begin
    @requires arg.n >= 1
end

# 1.6 `Base.getindex(::Compiler.MethodLookupResult, ::Int)` (Compiler/src/methodtable.jl:17)
@contract Base.getindex(result::Compiler.MethodLookupResult, idx::Int) begin
    @requires 1 <= idx <= length(result.matches)
end

# 1.7 `Compiler.get_atomic_order` (Compiler/src/tfuncs.jl:751) — probes Stage 1 struct-field gap
@contract Compiler.get_atomic_order(order::Symbol, loading::Bool, storing::Bool) begin
    @ensures r -> r.x >= -1 && r.x <= 7
end

# 1.8 `Compiler.try_compute_fieldidx` (Compiler/src/tfuncs.jl:1032) — probes Stage 1 Union{Nothing,Int} gap
@contract Compiler.try_compute_fieldidx(typ, field) begin
    @ensures r -> r === nothing || r >= 1
end

# 1.9 `Compiler.cumsum_ssamap!` (Compiler/src/optimize.jl:2016)
@contract Compiler.cumsum_ssamap!(ssachangemap::Vector{Int}) begin
    @ensures length(ssachangemap) == @old(length(ssachangemap))
end

# ============================================================================
# Part 2: Faithful Wave 3C Compiler Kernels for `ContractsPass` Dual-Entry
#         Handoff and Unchecked `@boundscheck` Folding
#
# Note: `ContractsPass` intentionally ignores foreign `@contract`s across root
# modules for codegen soundness (`_trusted_contract_of`), so we mirror key
# Wave 3C kernels locally to exercise BOTH public `ContractVerifyingInterpreter`
# AND verified-caller `UncheckedContractCacheOwner` handoff + LLVM codegen.
# ============================================================================

# 2.1 Mirror of `Compiler.intersect_alias_tables!` (abstractinterpretation.jl:4671)
function intersect_alias_tables_kernel!(dest::Vector{Int}, src::Vector{Int})
    changed = false
    for i in 1:length(dest)
        if dest[i] != 0 && dest[i] != src[i]
            dest[i] = 0
            changed = true
        end
    end
    return changed
end
@contract intersect_alias_tables_kernel!(dest::Vector{Int}, src::Vector{Int}) begin
    @requires length(dest) == length(src)
    @ensures length(dest) == @old(length(dest))
end

function proved_intersect_caller!(dest::Vector{Int}, src::Vector{Int})
    length(dest) == length(src) || throw(DimensionMismatch("alias table length mismatch"))
    return intersect_alias_tables_kernel!(dest, src)
end

# 2.2 Mirror of `Compiler.clear_slot_aliases!` (abstractinterpretation.jl:5109)
function clear_slot_aliases_kernel!(aliases::Vector{Int}, slot::Int)
    for i in 1:length(aliases)
        if aliases[i] == slot
            aliases[i] = 0
        end
    end
    aliases[slot] = 0
    return aliases
end
@contract clear_slot_aliases_kernel!(aliases::Vector{Int}, slot::Int) begin
    @requires 1 <= slot <= length(aliases)
    @ensures length(aliases) == @old(length(aliases))
end

function proved_clear_slot_caller!(aliases::Vector{Int}, slot::Int)
    (1 <= slot <= length(aliases)) || throw(BoundsError(aliases, slot))
    return clear_slot_aliases_kernel!(aliases, slot)
end

# 2.3 Mirror of `bb_starts` prefix-sum loop in `Compiler.cfg_simplify!` (ssair/passes.jl:2725-2729)
function bb_starts_prefix_sum(result_bbs_lengths::Vector{Int})
    bb_starts = Vector{Int}(undef, 1 + length(result_bbs_lengths))
    bb_starts[1] = 1
    for i in 1:length(result_bbs_lengths)
        bb_starts[i + 1] = bb_starts[i] + result_bbs_lengths[i]
    end
    return bb_starts
end
@contract bb_starts_prefix_sum(result_bbs_lengths::Vector{Int}) begin
    @ensures r -> length(r) == length(result_bbs_lengths) + 1
end

# 2.4 Mirror of `Compiler.compute_succs` renaming loop (ssair/passes.jl:2435-2437)
function rename_succs_kernel(succs::Vector{Int}, bb_rename_succ::Vector{Int})
    out = Vector{Int}(undef, length(succs))
    for i in 1:length(succs)
        out[i] = bb_rename_succ[succs[i]]
    end
    return out
end
@contract rename_succs_kernel(succs::Vector{Int}, bb_rename_succ::Vector{Int}) begin
    @requires checkbounds(Bool, bb_rename_succ, succs)
    @ensures r -> length(r) == length(succs)
end

function proved_rename_succs_caller(succs::Vector{Int}, bb_rename_succ::Vector{Int})
    checkbounds(Bool, bb_rename_succ, succs) || throw(BoundsError(bb_rename_succ, succs))
    return rename_succs_kernel(succs, bb_rename_succ)
end

# 2.5 Mirror of `Compiler.find_tfunc` linear scan (tfuncs.jl:53-60)
function find_tfunc_kernel(keys::Vector{Any}, @nospecialize(f))
    for i in 1:length(keys)
        if keys[i] === f
            return i
        end
    end
    return 0
end
@contract find_tfunc_kernel(keys::Vector{Any}, f) begin
    @ensures r -> 0 <= r <= length(keys)
end

# 2.6 Mirror of `Compiler.TrimVerifier.has_unstable_arg` tail scan (verifytrim.jl:114-119)
# Note: `startidx >= 0` alone is insufficient because `startidx == typemax(Int)` wraps
# `startidx + 1` to `typemin(Int)`; `0 <= startidx <= length(stable_flags)` rules out overflow!
function has_unstable_flag_kernel(stable_flags::Vector{Bool}, startidx::Int)
    for i in (startidx + 1):length(stable_flags)
        stable_flags[i] || return true
    end
    return false
end
@contract has_unstable_flag_kernel(stable_flags::Vector{Bool}, startidx::Int) begin
    @requires 0 <= startidx <= length(stable_flags)
end

function proved_unstable_flag_caller(stable_flags::Vector{Bool}, startidx::Int)
    (0 <= startidx <= length(stable_flags)) || throw(ArgumentError("startidx out of 0:length(stable_flags)"))
    return has_unstable_flag_kernel(stable_flags, startidx)
end

# 2.7 Mirror of `PhiNode` edge remapping in `Compiler.ir_inline_item!` (ssair/inlining.jl:408)
function remap_phi_edges_kernel!(edges::Vector{Int32}, bb_offset::Int32)
    for i in 1:length(edges)
        edges[i] = edges[i] + bb_offset
    end
    return edges
end
@contract remap_phi_edges_kernel!(edges::Vector{Int32}, bb_offset::Int32) begin
    @ensures length(edges) == @old(length(edges))
end

# ============================================================================
# Part 3: Verification, Auditing, and ContractsPass Validation Suite
# ============================================================================

@testset "Wave 3C — Core Compiler Contracts & ContractsPass" begin

    @testset "1. Direct verification on real Compiler functions" begin
        rep_inter = verify(Compiler.intersect_alias_tables!, (Vector{Int}, Vector{Int}))
        @test rep_inter.rcjulia_ok
        @test count(o -> o.status === :proved, rep_inter.obligations) == 1
        @test all(o -> o.status === :proved, rep_inter.obligations)

        rep_clear = verify(Compiler.clear_slot_aliases!, (Vector{Int}, Int))
        @test rep_clear.rcjulia_ok
        @test count(o -> o.status === :proved, rep_clear.obligations) == 1
        @test all(o -> o.status === :proved, rep_clear.obligations)

        rep_cumsum = verify(Compiler.cumsum_ssamap!, (Vector{Int},))
        @test rep_cumsum.rcjulia_ok
        @test count(o -> o.status === :proved, rep_cumsum.obligations) == 1
        @test all(o -> o.status === :proved, rep_cumsum.obligations)

        # Real Compiler public boundscheck folding via ContractVerifyingInterpreter
        for (f, tt, expected_pub_folded) in Any[
            (Compiler.intersect_alias_tables!, (Vector{Int}, Vector{Int}), 3),
            (Compiler.clear_slot_aliases!, (Vector{Int}, Int), 2),
            (Compiler.cumsum_ssamap!, (Vector{Int},), 3),
            (Compiler.compute_succs, (Vector{Int}, Vector{Compiler.BasicBlock}, Vector{Int}, Vector{Int}, Int), 3),
            (Compiler.form_new_preserves, (Expr, Vector{Int}, Vector{Any}), 2),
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

        # Documented Stage 1 verifier gaps on real Compiler routines
        rep_follow = verify(Compiler.follow_map, (Vector{Int}, Int))
        @test any(o -> o.status === :failed, rep_follow.obligations) # needs quantified array-element invariant

        rep_ord = verify(Compiler.get_atomic_order, (Symbol, Bool, Bool))
        @test any(o -> o.status === :skipped, rep_ord.obligations) # struct field `r.x` outside Stage 1

        rep_fidx = verify(Compiler.try_compute_fieldidx, (DataType, Int))
        @test any(o -> o.status === :skipped, rep_fidx.obligations) # Union{Nothing, Int} disjunction outside Stage 1
    end

    @testset "2. @inbounds audit on Compiler.collect_argtypes and Compiler.is_all_const_call" begin
        aud_collect = audit_inbounds(
            Compiler.collect_argtypes,
            (Compiler.NativeInterpreter, Vector{Any}, Compiler.StatementState, Compiler.InferenceState))
        @test length(aud_collect.sites) >= 2
        # Gap: unknown-effects call `abstract_eval_value` invalidates Vector{Any} heap length epoch
        @test any(s -> s.status === :unproved, aud_collect.sites)

        aud_const = audit_inbounds(
            Compiler.is_all_const_call,
            (Expr, Compiler.NativeInterpreter, Compiler.IRInterpretationState))
        @test length(aud_const.sites) >= 1
        @test any(s -> s.status === :unproved, aud_const.sites)
    end

    @testset "3. ContractsPass folding & dual-CodeInstance handoff on Wave 3C kernels" begin
        # 3a. intersect_alias_tables_kernel!
        @test_verified intersect_alias_tables_kernel!(Vector{Int}, Vector{Int})
        tt_inter = (Vector{Int}, Vector{Int})
        nat_c = count_boundschecks(code_ircode_verified(intersect_alias_tables_kernel!, tt_inter; interp=Compiler.NativeInterpreter())[1])
        pub_c = count_boundschecks(code_ircode_verified(intersect_alias_tables_kernel!, tt_inter; interp=ContractVerifyingInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(intersect_alias_tables_kernel!, tt_inter)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 4 && pub_c.bc_false == 3 && pub_c.bc_true == 1
            @test unc_c.bc_true == 0 && unc_c.bc_false == 4
            unc_comp = compile_unchecked(intersect_alias_tables_kernel!, tt_inter)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_i = ContractVerifyingInterpreter()
        caller_ir_i, _ = code_ircode_verified(proved_intersect_caller!, tt_inter; interp=interp_i)
        @test any(t -> t[1] === :intersect_alias_tables_kernel! && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_i))
        @test interp_i.stats.dual_entry_handoffs >= 1
        d = [1, 2, 0, 4]; s = [1, 9, 3, 4]
        comp_i = compile_verified(proved_intersect_caller!, tt_inter; interp=ContractVerifyingInterpreter())
        @test invoke(proved_intersect_caller!, comp_i.ci, d, s) === true
        @test d == [1, 0, 0, 4]
        @test_throws DimensionMismatch invoke(proved_intersect_caller!, comp_i.ci, [1, 2], [1])

        # 3b. clear_slot_aliases_kernel!
        @test_verified clear_slot_aliases_kernel!(Vector{Int}, Int)
        tt_clr = (Vector{Int}, Int)
        nat_c = count_boundschecks(code_ircode_verified(clear_slot_aliases_kernel!, tt_clr; interp=Compiler.NativeInterpreter())[1])
        pub_c = count_boundschecks(code_ircode_verified(clear_slot_aliases_kernel!, tt_clr; interp=ContractVerifyingInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(clear_slot_aliases_kernel!, tt_clr)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 3 && pub_c.bc_false == 2 && pub_c.bc_true == 1
            @test unc_c.bc_true == 0 && unc_c.bc_false == 3
            unc_comp = compile_unchecked(clear_slot_aliases_kernel!, tt_clr)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_c = ContractVerifyingInterpreter()
        caller_ir_c, _ = code_ircode_verified(proved_clear_slot_caller!, tt_clr; interp=interp_c)
        @test any(t -> t[1] === :clear_slot_aliases_kernel! && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_c))
        comp_c = compile_verified(proved_clear_slot_caller!, tt_clr; interp=ContractVerifyingInterpreter())
        @test invoke(proved_clear_slot_caller!, comp_c.ci, [2, 3, 2, 1], 2) == [0, 0, 0, 1]
        @test_throws BoundsError invoke(proved_clear_slot_caller!, comp_c.ci, [1, 2], 5)

        # 3c. bb_starts_prefix_sum (public entry folds all 4/4 without any @requires!)
        @test_verified bb_starts_prefix_sum(Vector{Int})
        tt_bb = (Vector{Int},)
        nat_c = count_boundschecks(code_ircode_verified(bb_starts_prefix_sum, tt_bb; interp=Compiler.NativeInterpreter())[1])
        pub_c = count_boundschecks(code_ircode_verified(bb_starts_prefix_sum, tt_bb; interp=ContractVerifyingInterpreter())[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 4 && pub_c.bc_true == 0 && pub_c.bc_false == 4
            pub_comp = compile_verified(bb_starts_prefix_sum, tt_bb; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(pub_comp.mi, pub_comp.src)))
            @test invoke(bb_starts_prefix_sum, pub_comp.ci, [3, 2, 5]) == [1, 4, 6, 11]
        end

        # 3d. rename_succs_kernel (checkbounds(Bool, bb_rename_succ, succs) handoff)
        @test_verified rename_succs_kernel(Vector{Int}, Vector{Int})
        tt_ren = (Vector{Int}, Vector{Int})
        nat_c = count_boundschecks(code_ircode_verified(rename_succs_kernel, tt_ren; interp=Compiler.NativeInterpreter())[1])
        pub_c = count_boundschecks(code_ircode_verified(rename_succs_kernel, tt_ren; interp=ContractVerifyingInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(rename_succs_kernel, tt_ren)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 3 && pub_c.bc_false == 2 && pub_c.bc_true == 1
            @test unc_c.bc_true == 0 && unc_c.bc_false == 3
            unc_comp = compile_unchecked(rename_succs_kernel, tt_ren)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_r = ContractVerifyingInterpreter()
        caller_ir_r, _ = code_ircode_verified(proved_rename_succs_caller, tt_ren; interp=interp_r)
        @test any(t -> t[1] === :rename_succs_kernel && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_r))
        comp_r = compile_verified(proved_rename_succs_caller, tt_ren; interp=ContractVerifyingInterpreter())
        @test invoke(proved_rename_succs_caller, comp_r.ci, [3, 1, 2], [10, 20, 30]) == [30, 10, 20]
        @test_throws BoundsError invoke(proved_rename_succs_caller, comp_r.ci, [99], [10, 20])

        # 3e. find_tfunc_kernel (public folding + @ensures 0 <= r <= length(keys))
        @test_verified find_tfunc_kernel(Vector{Any}, typeof(+))
        tt_ft = (Vector{Any}, typeof(+))
        nat_c = count_boundschecks(code_ircode_verified(find_tfunc_kernel, tt_ft; interp=Compiler.NativeInterpreter())[1])
        pub_c = count_boundschecks(code_ircode_verified(find_tfunc_kernel, tt_ft; interp=ContractVerifyingInterpreter())[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 1 && pub_c.bc_true == 0 && pub_c.bc_false == 1
        end

        # 3f. has_unstable_flag_kernel (offset loop `(startidx + 1):length(v)`)
        @test_verified has_unstable_flag_kernel(Vector{Bool}, Int)
        tt_us = (Vector{Bool}, Int)
        nat_c = count_boundschecks(code_ircode_verified(has_unstable_flag_kernel, tt_us; interp=Compiler.NativeInterpreter())[1])
        pub_c = count_boundschecks(code_ircode_verified(has_unstable_flag_kernel, tt_us; interp=ContractVerifyingInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(has_unstable_flag_kernel, tt_us)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 1 && pub_c.bc_true == 1 && pub_c.bc_false == 0
            @test unc_c.bc_true == 0 && unc_c.bc_false == 1
            unc_comp = compile_unchecked(has_unstable_flag_kernel, tt_us)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_u = ContractVerifyingInterpreter()
        caller_ir_u, _ = code_ircode_verified(proved_unstable_flag_caller, tt_us; interp=interp_u)
        @test any(t -> t[1] === :has_unstable_flag_kernel && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_u))
        comp_u = compile_verified(proved_unstable_flag_caller, tt_us; interp=ContractVerifyingInterpreter())
        @test invoke(proved_unstable_flag_caller, comp_u.ci, [false, true, true], 1) === false
        @test invoke(proved_unstable_flag_caller, comp_u.ci, [true, false, true], 1) === true
        @test_throws ArgumentError invoke(proved_unstable_flag_caller, comp_u.ci, [true], -1)

        # 3g. remap_phi_edges_kernel! (public folding of in-place Int32 vector update)
        @test_verified remap_phi_edges_kernel!(Vector{Int32}, Int32)
        tt_phi = (Vector{Int32}, Int32)
        nat_c = count_boundschecks(code_ircode_verified(remap_phi_edges_kernel!, tt_phi; interp=Compiler.NativeInterpreter())[1])
        pub_c = count_boundschecks(code_ircode_verified(remap_phi_edges_kernel!, tt_phi; interp=ContractVerifyingInterpreter())[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 2 && pub_c.bc_true == 0 && pub_c.bc_false == 2
            pub_comp = compile_verified(remap_phi_edges_kernel!, tt_phi; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(pub_comp.mi, pub_comp.src)))
            @test invoke(remap_phi_edges_kernel!, pub_comp.ci, Int32[1, 3, 4], Int32(5)) == Int32[6, 8, 9]
        end
    end
end

println("Wave 3C Compiler Core contracts & ContractsPass suite passed cleanly!")
