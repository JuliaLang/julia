# This file is a part of Julia. License is MIT: https://julialang.org/license
#
# Wave 5B — Formalizing Deep Compiler TFuncs & SSAIR Optimization Passes
# with `Base.Experimental.Contracts` and `Compiler.ContractsPass`.
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave5_compiler_tfuncs_passes.jl
#
# Scope (Wave 5B Deep Compiler TFuncs & SSAIR Passes):
#   - `Compiler/src/tfuncs.jl`          (GenericMemory/Ref, field/global ops, core builtins, intrinsics)
#   - `Compiler/src/ssair/inlining.jl`  (union-splitting, vararg/splat, PartialStruct/Const, OpaqueClosure, ssa_substitute!)
#   - `Compiler/src/ssair/passes.jl`    (ADCE, SROA / sroa_mutables!, lift_leaves, lift_comparison!, cfg_simplify!)
#   - `Compiler/src/ssair/slot2ssa.jl`  (construct_ssa!, domsort_ssa!)
#   - `Compiler/src/optimize.jl`        (cumsum_ssamap!, renumber_cfg_stmts!, statement_costs!, post-opt effects)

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
#         Real Wave 5B `Compiler` Functions
# ============================================================================

# 1.1 `Compiler.cumsum_ssamap!` (Compiler/src/optimize.jl:1938)
@contract Compiler.cumsum_ssamap!(ssachangemap::Vector{Int}) begin
    @ensures length(ssachangemap) == @old(length(ssachangemap))
end

# 1.2 `Compiler.find_curblock` (Compiler/src/ssair/passes.jl:79)
@contract Compiler.find_curblock(domtree::Compiler.DomTree, allblocks::BitSet, curblock::Int) begin
    @requires 0 <= curblock <= length(domtree.idoms_bb)
end

# 1.3 `Compiler.memoryref_builtin_common_nothrow` (Compiler/src/tfuncs.jl:2701)
@contract Compiler.memoryref_builtin_common_nothrow(argtypes::Vector{Any}) begin
    @requires length(argtypes) >= 1
end

# 1.4 `Compiler.hasvarargtype` (Compiler/src/tfuncs.jl:3520)
@contract Compiler.hasvarargtype(argtypes::Vector{Any}) begin
    @ensures r -> r isa Bool
end

# 1.5 `Compiler.has_coverage_effect` (Compiler/src/ssair/inlining.jl:882)
@contract Compiler.has_coverage_effect(ir::Compiler.IRCode) begin
    @ensures r -> r isa Bool
end

# 1.6 `Compiler.has_latestworld` (Compiler/src/optimize.jl:1510)
@contract Compiler.has_latestworld(ir::Compiler.IRCode) begin
    @ensures true
end

# 1.7 `Compiler.any_stmt_may_throw` (Compiler/src/optimize.jl:691)
@contract Compiler.any_stmt_may_throw(ir::Compiler.IRCode, bb::Int) begin
    @requires 1 <= bb <= length(ir.cfg.blocks)
end

# 1.8 `Compiler.renumber_cfg_stmts!` (Compiler/src/optimize.jl:2038)
@contract Compiler.renumber_cfg_stmts!(cfg::Compiler.CFG, blockchangemap::Vector{Int}) begin
    @requires length(cfg.blocks) == length(blockchangemap)
    @ensures length(cfg.blocks) == @old(length(cfg.blocks))
end

# 1.9 `Compiler.find_tfunc` (Compiler/src/tfuncs.jl:63)
# Probes Stage 1 Union{Nothing, Int} disjunction gap.
@contract Compiler.find_tfunc(f) begin
    @ensures r -> r === nothing || 1 <= r <= length(Compiler.T_FFUNC_KEY)
end

# 1.10 `Compiler.plus_saturate` (Compiler/src/optimize.jl:1770)
# Probes Stage 1 signed wrap-around (`max(x, y, x + y)`) arithmetic gap.
@contract Compiler.plus_saturate(x::Int, y::Int) begin
    @requires x >= 0 && y >= 0
    @ensures r -> r >= 0
end

# ============================================================================
# Part 2: Faithful Wave 5B Compiler Kernels for `ContractsPass` Dual-Entry
#         Handoff and Unchecked `@boundscheck` Folding + LLVM Codegen
# ============================================================================

# 2.1 Mirror of `Compiler.cumsum_ssamap!` (optimize.jl:1938)
function cumsum_ssamap_kernel!(ssachangemap::Vector{Int})
    any_change = false
    rel_change = 0
    for i in 1:length(ssachangemap)
        val = ssachangemap[i]
        any_change |= val != 0
        rel_change += val
        if val == -1
            ssachangemap[i] = typemin(Int)
        else
            ssachangemap[i] = rel_change
        end
    end
    return any_change
end
@contract cumsum_ssamap_kernel!(ssachangemap::Vector{Int}) begin
    @ensures length(ssachangemap) == @old(length(ssachangemap))
end

# 2.2 Mirror of `Compiler.renumber_cfg_stmts!` (optimize.jl:2038)
# Carries `prev` across iterations so every array access stays in the main loop body.
function renumber_cfg_stmts_kernel!(starts::Vector{Int}, ends::Vector{Int}, blockchangemap::Vector{Int})
    n = length(starts)
    prev = 0
    for i in 1:n
        cm = blockchangemap[i]
        starts[i] = starts[i] + prev
        ends[i] = ends[i] + cm
        prev = cm
    end
    return n
end
@contract renumber_cfg_stmts_kernel!(starts::Vector{Int}, ends::Vector{Int}, blockchangemap::Vector{Int}) begin
    @requires length(starts) == length(ends) && length(starts) == length(blockchangemap)
    @ensures length(starts) == @old(length(starts)) && length(ends) == @old(length(ends))
end

function proved_renumber_cfg_caller!(starts::Vector{Int}, ends::Vector{Int}, blockchangemap::Vector{Int})
    (length(starts) == length(ends) && length(starts) == length(blockchangemap)) ||
        throw(DimensionMismatch("CFG block arrays and blockchangemap must have equal length"))
    return renumber_cfg_stmts_kernel!(starts, ends, blockchangemap)
end

# 2.3 Mirror of `Compiler.statement_costs!` (optimize.jl:1915)
function statement_costs_kernel!(costs::Vector{Int}, weights::Vector{Int})
    maxcost = 0
    for line in 1:length(weights)
        c = weights[line]
        costs[line] = c
        if c > maxcost
            maxcost = c
        end
    end
    return maxcost
end
@contract statement_costs_kernel!(costs::Vector{Int}, weights::Vector{Int}) begin
    @requires length(costs) == length(weights)
    @ensures length(costs) == @old(length(costs))
end

function proved_statement_costs_caller!(costs::Vector{Int}, weights::Vector{Int})
    length(costs) == length(weights) || throw(DimensionMismatch("costs/weights length mismatch"))
    return statement_costs_kernel!(costs, weights)
end

# 2.4 Mirror of `Compiler.fix_va_argexprs!` tail-packing loop (inlining.jl:456)
function fix_va_argexprs_kernel(argkinds::Vector{Int}, nargs_def::Int)
    total = 0
    for i in nargs_def:length(argkinds)
        total += argkinds[i]
    end
    return total
end
@contract fix_va_argexprs_kernel(argkinds::Vector{Int}, nargs_def::Int) begin
    @requires 1 <= nargs_def <= length(argkinds) + 1
end

function proved_fix_va_argexprs_caller(argkinds::Vector{Int}, nargs_def::Int)
    (1 <= nargs_def <= length(argkinds) + 1) || throw(ArgumentError("nargs_def out of range"))
    return fix_va_argexprs_kernel(argkinds, nargs_def)
end

# 2.5 Mirror of `Compiler.find_def_for_use` scan (passes.jl:156)
function find_def_for_use_kernel(defs::Vector{Int}, def_bbs::Vector{Int}, curblock::Int, useblock::Int, use::Int, inclusive::Bool)
    def = 0
    for i in 1:length(defs)
        idx = defs[i]
        if def_bbs[i] == curblock
            if curblock != useblock
                def = max(def, idx)
            else
                if inclusive
                    def = max(def, idx <= use ? idx : 0)
                else
                    def = max(def, idx < use ? idx : 0)
                end
            end
        end
    end
    return def
end
@contract find_def_for_use_kernel(defs::Vector{Int}, def_bbs::Vector{Int}, curblock::Int, useblock::Int, use::Int, inclusive::Bool) begin
    @requires length(defs) == length(def_bbs)
end

function proved_find_def_for_use_caller(defs::Vector{Int}, def_bbs::Vector{Int}, curblock::Int, useblock::Int, use::Int, inclusive::Bool)
    length(defs) == length(def_bbs) || throw(DimensionMismatch("defs/def_bbs mismatch"))
    return find_def_for_use_kernel(defs, def_bbs, curblock, useblock, use, inclusive)
end

# 2.6 Mirror of `Compiler.memoryref_builtin_common_nothrow` argument indexing (tfuncs.jl:2701)
function memoryref_argcheck_kernel(argtags::Vector{Int})
    n = length(argtags)
    if n == 1
        return argtags[1] == 1
    elseif n == 2
        return argtags[1] >= 1 && argtags[2] == 2
    elseif n == 3
        return argtags[1] >= 1 && argtags[2] == 2 && argtags[3] == 3
    else
        return false
    end
end
@contract memoryref_argcheck_kernel(argtags::Vector{Int}) begin
    @requires length(argtags) >= 1
end

function proved_memoryref_argcheck_caller(argtags::Vector{Int})
    length(argtags) >= 1 || throw(ArgumentError("empty argtags"))
    return memoryref_argcheck_kernel(argtags)
end

# 2.7 Mirror of `Compiler.apply_type_nothrow` parameter loop (tfuncs.jl:1927)
function apply_type_param_check_kernel(param_ok::Vector{Bool}, bound_ok::Vector{Bool})
    for i in 2:length(param_ok)
        (param_ok[i] && bound_ok[i]) || return false
    end
    return true
end
@contract apply_type_param_check_kernel(param_ok::Vector{Bool}, bound_ok::Vector{Bool}) begin
    @requires length(param_ok) >= 1 && length(param_ok) == length(bound_ok)
end

function proved_apply_type_param_check_caller(param_ok::Vector{Bool}, bound_ok::Vector{Bool})
    (length(param_ok) >= 1 && length(param_ok) == length(bound_ok)) ||
        throw(DimensionMismatch("param_ok/bound_ok mismatch"))
    return apply_type_param_check_kernel(param_ok, bound_ok)
end

# ============================================================================
# Part 3: Deep Compiler Soundness Helpers & Bug Witness Definitions
# ============================================================================

const INF_LATTICE = Compiler.SimpleInferenceLattice.instance

# Witness 1: `getfield_effects` (`tfuncs.jl:3166`) marks `getfield(m::Module, :x)`
# `+c` (`consistent = ALWAYS_TRUE`) via `is_mutation_free_argtype(Module) == true`,
# constant-folding mutable module globals across mutations.
module Wave5BMutGlobalMod
    x = 10
    set_x(v) = (global x = v)
end
w5b_read_mod_x(m::Module) = getfield(m, :x)
w5b_call_read_mod_x() = w5b_read_mod_x(Wave5BMutGlobalMod)

# Witness 2: `getfield_nothrow` (`tfuncs.jl:1117`) omits `s === Module` check in
# DataType branch when `!boundscheck`, silently deleting throwing `getfield(m, s, false)`.
function w5b_getfield_mod_unchecked(m::Module, s::Symbol)
    getfield(m, s, false)
    return 42
end

# Witness 3: `replacefield!_tfunc` & `modifyfield!_tfunc` (`tfuncs.jl:1522-1546`)
# pass `widenconst(o)` (`Type{Int}`) to `_fieldtype_tfunc`, which returns `Bottom`
# on `isType(u)`, emitting LLVM `unreachable` (SIGILL/SIGTRAP) on valid calls.
w5b_replacefield_type(T::Type{Int}) =
    Core.replacefield!(T, :types, nothing, Core.svec(), :sequentially_consistent)
w5b_modifyfield_type(T::Type{Int}) =
    Core.modifyfield!(T, :types, (old, new) -> old, Core.svec(), :sequentially_consistent)

# Witness 4: `known_is_valid_intrinsic_elptr` (`tfuncs.jl:3587`) passes `ptrT.val`
# (`Ptr{T}` or even non-Ptr `Int`) instead of `ptrT.val.parameters[1]` (`T`) to
# `is_valid_intrinsic_elptr`, falsely marking invalid `pointerref`/`pointerset`
# `:nothrow` (deleting `unsafe_load`, deleting `try/catch`, and causing type confusion).
w5b_load_ptr_number(p::Ptr{Number}) = (unsafe_load(p); 42)
function w5b_store_ptr_number_catch(p::Ptr{Number})
    try
        unsafe_store!(p, 1)
        return :ok
    catch e
        return (:caught, typeof(e))
    end
end
function w5b_pointerset_typeconf(p::Ptr{1})
    try
        Core.Intrinsics.pointerset(p, 1, 1, 1)
    catch e
        return (typeof(e), e isa TypeError)
    end
    return nothing
end

# Witness 5: `ssa_substitute_op!` (`ssair/inlining.jl:1906-1915`) checks
# `!isa(val, SimpleVector)` without checking `has_free_typevars(val)`, silently
# folding `@isdefined(T)` to `true` when `sparam_vals[i]` is a `TypeVar`.
@inline w5b_check_sp(::Union{T, Int}) where T = @isdefined(T)
w5b_caller_sp_ref(r::Base.RefValue{Any}) = w5b_check_sp(r[])

# Witness 6: `sroa_mutables!` (`ssair/passes.jl:1880-2065`) computes field values
# with standard CFG/DomTree/IDF without modeling `EnterNode`/catch exception edges,
# dropping mutations inside an inlined `try` block on the exception path.
@noinline w5b_maythrow(flag::Bool) = flag && error("boom")
@inline function w5b_mutate_and_catch!(r::Base.RefValue{Int}, flag::Bool)
    try
        r[] = 2
        w5b_maythrow(flag)
    catch
    end
    return nothing
end
function w5b_sroa_try_catch(flag::Bool)
    r = Ref(1)
    w5b_mutate_and_catch!(r, flag)
    return r[]
end

# Witness 7: `inline_splatnew!` (`ssair/inlining.jl:1054-1075`) omits `tt ⊑ Tuple`,
# turning `TypeError`-throwing `:splatnew` on non-Tuple structs into valid `:new`.
struct W5BPairBox
    a::Int
    b::Int
end
struct W5BNotATuple
    a::Int
    b::Int
end
@generated w5b_make_pairbox(x) = Expr(:splatnew, W5BPairBox, :x)

# Witness 8: `narrow_opaque_closure!` (`ssair/inlining.jl:1219-1240`) ignores
# `istype` from `instanceof_tfunc(ubt)`, erasing non-Type runtime `ub` values.
@eval function w5b_make_oc_narrow(flag::Bool)
    ub = flag ? Any : 1
    return $(Expr(:opaque_closure, Tuple{Int}, Union{}, :ub, true, :(x -> x)))
end

# Witness 9: `ismutationfree(Core.TypeName) == true` causes `setfield!` mutations
# on `Core.TypeName` to be inferred `EFFECTS_TOTAL` (`+e, +m`) and deleted by ADCE.
struct W5BDummyTN
    x::Int
end
@noinline function w5b_mutate_tn!(tn::Core.TypeName, v::UInt8)
    setfield!(tn, :max_methods, v)
    return nothing
end
function w5b_outer_tn(tn::Core.TypeName, v::UInt8)
    w5b_mutate_tn!(tn, v)
    return 42
end

# ============================================================================
# Part 4: Verification, ContractsPass, and Soundness Audit Test Suite
# ============================================================================

@testset "Wave 5B — Compiler TFuncs & SSAIR Passes Contracts & Soundness" begin

    @testset "1. Direct verification & boundscheck folding on real Wave 5B Compiler functions" begin
        rep_cs = verify(Compiler.cumsum_ssamap!, (Vector{Int},))
        @test rep_cs.rcjulia_ok
        @test count(o -> o.status === :proved, rep_cs.obligations) == 1
        @test all(o -> o.status === :proved, rep_cs.obligations)

        rep_fc = verify(Compiler.find_curblock, (Compiler.DomTree, BitSet, Int))
        @test rep_fc.rcjulia_ok
        @test all(o -> o.status === :proved, rep_fc.obligations)

        # Public boundscheck folding via ContractVerifyingInterpreter on real Compiler routines
        for (f, tt, expected_pub_folded) in Any[
            (Compiler.cumsum_ssamap!, (Vector{Int},), 3),
            (Compiler.memoryref_builtin_common_nothrow, (Vector{Any},), 3),
            (Compiler.renumber_cfg_stmts!, (Compiler.CFG, Vector{Int}), 3),
            (Compiler.hasvarargtype, (Vector{Any},), 1),
            (Compiler.has_coverage_effect, (Compiler.IRCode,), 1),
            (Compiler.has_latestworld, (Compiler.IRCode,), 1),
            (Compiler.any_stmt_may_throw, (Compiler.IRCode, Int), 1),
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

        # Documented Stage 1 verifier gaps on real Wave 5B routines
        rep_ft = verify(Compiler.find_tfunc, (Any,))
        @test any(o -> o.status === :skipped, rep_ft.obligations) # Union{Nothing, Int} disjunction outside Stage 1

        rep_ps = verify(Compiler.plus_saturate, (Int, Int))
        @test any(o -> o.status === :failed, rep_ps.obligations) # signed overflow wrap-around semantics in `max(x, y, x + y)`
    end

    @testset "2. ContractsPass folding & dual-CodeInstance handoff on Wave 5B kernels" begin
        # 2a. cumsum_ssamap_kernel! (public entry folds all 3 boundschecks without @requires)
        @test_verified cumsum_ssamap_kernel!(Vector{Int})
        tt_cs = (Vector{Int},)
        nat_c = count_boundschecks(code_ircode_verified(cumsum_ssamap_kernel!, tt_cs; interp=Compiler.NativeInterpreter())[1])
        pub_c = count_boundschecks(code_ircode_verified(cumsum_ssamap_kernel!, tt_cs; interp=ContractVerifyingInterpreter())[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 3 && pub_c.bc_true == 0 && pub_c.bc_false == 3
            pub_comp = compile_verified(cumsum_ssamap_kernel!, tt_cs; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(pub_comp.mi, pub_comp.src)))
            v = [0, 1, -1, 2]
            @test invoke(cumsum_ssamap_kernel!, pub_comp.ci, v) === true
            @test v == [0, 1, typemin(Int), 2]
        end

        # 2b. renumber_cfg_stmts_kernel!
        @test_verified renumber_cfg_stmts_kernel!(Vector{Int}, Vector{Int}, Vector{Int})
        tt_rc = (Vector{Int}, Vector{Int}, Vector{Int})
        nat_c = count_boundschecks(code_ircode_verified(renumber_cfg_stmts_kernel!, tt_rc; interp=Compiler.NativeInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(renumber_cfg_stmts_kernel!, tt_rc)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true >= 4
            @test unc_c.bc_true == 0 && unc_c.bc_false == nat_c.bc_true
            unc_comp = compile_unchecked(renumber_cfg_stmts_kernel!, tt_rc)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_rc = ContractVerifyingInterpreter()
        caller_ir_rc, _ = code_ircode_verified(proved_renumber_cfg_caller!, tt_rc; interp=interp_rc)
        @test any(t -> t[1] === :renumber_cfg_stmts_kernel! && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_rc))
        @test interp_rc.stats.dual_entry_handoffs >= 1
        comp_rc = compile_verified(proved_renumber_cfg_caller!, tt_rc; interp=ContractVerifyingInterpreter())
        s = [1, 4, 8]; e = [3, 7, 10]; m = [1, 2, 2]
        @test invoke(proved_renumber_cfg_caller!, comp_rc.ci, s, e, m) === 3
        @test s == [1, 5, 10] && e == [4, 9, 12]
        @test_throws DimensionMismatch invoke(proved_renumber_cfg_caller!, comp_rc.ci, [1], [2, 3], [0])

        # 2c. statement_costs_kernel!
        @test_verified statement_costs_kernel!(Vector{Int}, Vector{Int})
        tt_sc = (Vector{Int}, Vector{Int})
        nat_c = count_boundschecks(code_ircode_verified(statement_costs_kernel!, tt_sc; interp=Compiler.NativeInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(statement_costs_kernel!, tt_sc)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 2 && unc_c.bc_true == 0 && unc_c.bc_false == 2
            unc_comp = compile_unchecked(statement_costs_kernel!, tt_sc)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_sc = ContractVerifyingInterpreter()
        caller_ir_sc, _ = code_ircode_verified(proved_statement_costs_caller!, tt_sc; interp=interp_sc)
        @test any(t -> t[1] === :statement_costs_kernel! && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_sc))
        comp_sc = compile_verified(proved_statement_costs_caller!, tt_sc; interp=ContractVerifyingInterpreter())
        c = zeros(Int, 4)
        @test invoke(proved_statement_costs_caller!, comp_sc.ci, c, [1, 20, 5, 10]) === 20
        @test c == [1, 20, 5, 10]
        @test_throws DimensionMismatch invoke(proved_statement_costs_caller!, comp_sc.ci, [0], [1, 2])

        # 2d. fix_va_argexprs_kernel
        @test_verified fix_va_argexprs_kernel(Vector{Int}, Int)
        tt_va = (Vector{Int}, Int)
        nat_c = count_boundschecks(code_ircode_verified(fix_va_argexprs_kernel, tt_va; interp=Compiler.NativeInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(fix_va_argexprs_kernel, tt_va)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 1 && unc_c.bc_true == 0 && unc_c.bc_false == 1
            unc_comp = compile_unchecked(fix_va_argexprs_kernel, tt_va)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_va = ContractVerifyingInterpreter()
        caller_ir_va, _ = code_ircode_verified(proved_fix_va_argexprs_caller, tt_va; interp=interp_va)
        @test any(t -> t[1] === :fix_va_argexprs_kernel && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_va))
        comp_va = compile_verified(proved_fix_va_argexprs_caller, tt_va; interp=ContractVerifyingInterpreter())
        @test invoke(proved_fix_va_argexprs_caller, comp_va.ci, [1, 2, 3, 4], 3) === 7
        @test invoke(proved_fix_va_argexprs_caller, comp_va.ci, [1, 2], 3) === 0
        @test_throws ArgumentError invoke(proved_fix_va_argexprs_caller, comp_va.ci, [1, 2], 0)

        # 2e. find_def_for_use_kernel
        @test_verified find_def_for_use_kernel(Vector{Int}, Vector{Int}, Int, Int, Int, Bool)
        tt_fd = (Vector{Int}, Vector{Int}, Int, Int, Int, Bool)
        nat_c = count_boundschecks(code_ircode_verified(find_def_for_use_kernel, tt_fd; interp=Compiler.NativeInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(find_def_for_use_kernel, tt_fd)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 2 && unc_c.bc_true == 0 && unc_c.bc_false == 2
            unc_comp = compile_unchecked(find_def_for_use_kernel, tt_fd)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_fd = ContractVerifyingInterpreter()
        caller_ir_fd, _ = code_ircode_verified(proved_find_def_for_use_caller, tt_fd; interp=interp_fd)
        @test any(t -> t[1] === :find_def_for_use_kernel && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_fd))
        comp_fd = compile_verified(proved_find_def_for_use_caller, tt_fd; interp=ContractVerifyingInterpreter())
        @test invoke(proved_find_def_for_use_caller, comp_fd.ci, [2, 5, 8], [1, 1, 2], 1, 1, 5, false) === 2
        @test invoke(proved_find_def_for_use_caller, comp_fd.ci, [2, 5, 8], [1, 1, 2], 1, 1, 5, true) === 5
        @test_throws DimensionMismatch invoke(proved_find_def_for_use_caller, comp_fd.ci, [1], [1, 2], 1, 1, 1, true)

        # 2f. memoryref_argcheck_kernel
        @test_verified memoryref_argcheck_kernel(Vector{Int})
        tt_mr = (Vector{Int},)
        nat_c = count_boundschecks(code_ircode_verified(memoryref_argcheck_kernel, tt_mr; interp=Compiler.NativeInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(memoryref_argcheck_kernel, tt_mr)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 6 && unc_c.bc_true == 0 && unc_c.bc_false == 6
            unc_comp = compile_unchecked(memoryref_argcheck_kernel, tt_mr)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_mr = ContractVerifyingInterpreter()
        caller_ir_mr, _ = code_ircode_verified(proved_memoryref_argcheck_caller, tt_mr; interp=interp_mr)
        @test any(t -> t[1] === :memoryref_argcheck_kernel && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_mr))
        comp_mr = compile_verified(proved_memoryref_argcheck_caller, tt_mr; interp=ContractVerifyingInterpreter())
        @test invoke(proved_memoryref_argcheck_caller, comp_mr.ci, [1]) === true
        @test invoke(proved_memoryref_argcheck_caller, comp_mr.ci, [2, 2, 3]) === true
        @test_throws ArgumentError invoke(proved_memoryref_argcheck_caller, comp_mr.ci, Int[])

        # 2g. apply_type_param_check_kernel
        @test_verified apply_type_param_check_kernel(Vector{Bool}, Vector{Bool})
        tt_at = (Vector{Bool}, Vector{Bool})
        nat_c = count_boundschecks(code_ircode_verified(apply_type_param_check_kernel, tt_at; interp=Compiler.NativeInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(apply_type_param_check_kernel, tt_at)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 2 && unc_c.bc_true == 0 && unc_c.bc_false == 2
            unc_comp = compile_unchecked(apply_type_param_check_kernel, tt_at)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_at = ContractVerifyingInterpreter()
        caller_ir_at, _ = code_ircode_verified(proved_apply_type_param_check_caller, tt_at; interp=interp_at)
        @test any(t -> t[1] === :apply_type_param_check_kernel && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_at))
        comp_at = compile_verified(proved_apply_type_param_check_caller, tt_at; interp=ContractVerifyingInterpreter())
        @test invoke(proved_apply_type_param_check_caller, comp_at.ci, [false, true, true], [false, true, true]) === true
        @test invoke(proved_apply_type_param_check_caller, comp_at.ci, [true, false], [true, true]) === false
        @test_throws DimensionMismatch invoke(proved_apply_type_param_check_caller, comp_at.ci, Bool[], Bool[])
    end

    @testset "3. TFunc soundness & monotonicity invariants (passing baselines)" begin
        # 3a. Soundness of core builtin tfuncs on Union / UnionAll / Const / PartialStruct
        @test Compiler.egal_tfunc(INF_LATTICE, Int, String) === Compiler.Const(false)
        @test Compiler.egal_tfunc(INF_LATTICE, Compiler.Const(nothing), Nothing) === Compiler.Const(true)
        @test Compiler.isa_tfunc(INF_LATTICE, Union{Int, Float64}, Compiler.Const(Real)) === Compiler.Const(true)
        @test Compiler.isa_tfunc(INF_LATTICE, Union{Int, Float64}, Compiler.Const(String)) === Compiler.Const(false)
        @test Compiler.subtype_tfunc(INF_LATTICE, Compiler.Const(Int), Compiler.Const(Real)) === Compiler.Const(true)
        @test Compiler.subtype_tfunc(INF_LATTICE, Type{<:Real}, Compiler.Const(Number)) === Compiler.Const(true)
        @test Compiler.ifelse_tfunc(INF_LATTICE, Compiler.Const(true), Int, String) === Int
        @test Compiler.ifelse_tfunc(INF_LATTICE, Bool, Int, String) == Union{Int, String}
        @test Compiler.typeassert_tfunc(INF_LATTICE, Union{Int, String}, Compiler.Const(Int)) === Int

        # 3b. Monotonicity check: a ⊑ b => f(a) ⊑ f(b) on selected tfuncs
        ⊑ = Compiler.partialorder(INF_LATTICE)
        pairs_mono = Any[
            (Compiler.Const(1), Int),
            (Int, Union{Int, Float64}),
            (Union{Int, Float64}, Real),
            (Vector{Int}, Vector{T} where T),
            (Tuple{Int, String}, Tuple{Real, Any}),
            (MemoryRef{Int}, GenericMemoryRef),
        ]
        for (a, b) in pairs_mono
            @test a ⊑ b
            @test Compiler.typeof_tfunc(INF_LATTICE, a) ⊑ Compiler.typeof_tfunc(INF_LATTICE, b)
            @test Compiler.nfields_tfunc(INF_LATTICE, a) ⊑ Compiler.nfields_tfunc(INF_LATTICE, b)
            @test Compiler.isa_tfunc(INF_LATTICE, a, Compiler.Const(Real)) ⊑ Compiler.isa_tfunc(INF_LATTICE, b, Compiler.Const(Real))
        end

        # 3c. GenericMemory / GenericMemoryRef tfunc soundness
        @test Compiler.memoryref_tfunc(INF_LATTICE, Memory{Int}) === MemoryRef{Int}
        @test Compiler.memoryrefget_tfunc(INF_LATTICE, MemoryRef{Int}, Compiler.Const(:not_atomic), Compiler.Const(true)) === Int
        @test Compiler.memoryrefoffset_tfunc(INF_LATTICE, MemoryRef{Int}) === Int
        @test Compiler.memoryref_isassigned_tfunc(INF_LATTICE, MemoryRef{Int}, Compiler.Const(:not_atomic), Compiler.Const(true)) === Bool

        # 3d. Intrinsic tfunc & exct soundness on valid primitive inputs
        @test Compiler.bitcast_tfunc(INF_LATTICE, Compiler.Const(Float64), Int64) === Float64
        @test Compiler.intrinsic_exct(INF_LATTICE, Core.Intrinsics.bitcast, Any[Compiler.Const(Float64), Int64]) === Union{}
        @test Compiler.intrinsic_exct(INF_LATTICE, Core.Intrinsics.add_int, Any[Int64, Int64]) === Union{}
        @test Compiler.intrinsic_exct(INF_LATTICE, Core.Intrinsics.checked_sdiv_int, Any[Int64, Compiler.Const(2)]) === Union{}
        @test Compiler.intrinsic_exct(INF_LATTICE, Core.Intrinsics.checked_sdiv_int, Any[Int64, Compiler.Const(0)]) === DivideError
    end

    @testset "4. Live-verified Wave 5B soundness violations (tracked via @test_broken)" begin
        # Bug 1: `getfield_effects` (`tfuncs.jl:3166`) folds mutable Module globals as `:consistent`
        @test w5b_call_read_mod_x() === 10
        Wave5BMutGlobalMod.set_x(99)
        @test Wave5BMutGlobalMod.x === 99
        @test_broken w5b_call_read_mod_x() === 99
        @test_broken !Base.infer_effects(w5b_read_mod_x, (Module,)).consistent

        # Bug 2: `getfield_nothrow` (`tfuncs.jl:1117`) marks `getfield(m::Module, s::Symbol, false)` `:nothrow`
        @test_broken !Base.infer_effects(w5b_getfield_mod_unchecked, (Module, Symbol)).nothrow
        @test_broken (try w5b_getfield_mod_unchecked(Main, :__w5b_definitely_undef__); false catch e; e isa UndefVarError end)

        # Bug 3: `replacefield!_tfunc` & `modifyfield!_tfunc` (`tfuncs.jl:1522-1546`) infer `Union{}` on `Type{Int}`
        @test Core.replacefield!(Int, :types, nothing, Core.svec(), :sequentially_consistent) == (old = Core.svec(), success = false)
        @test Core.modifyfield!(Int, :types, (old, new) -> old, Core.svec(), :sequentially_consistent) == (Core.svec() => Core.svec())
        @test_broken Base.infer_return_type(w5b_replacefield_type, (Type{Int},)) !== Union{}
        @test_broken Base.infer_return_type(w5b_modifyfield_type, (Type{Int},)) !== Union{}

        # Bug 4: `known_is_valid_intrinsic_elptr` (`tfuncs.jl:3587`) passes `Ptr{T}` instead of `T`
        @test_broken !Compiler.known_is_valid_intrinsic_elptr(INF_LATTICE, Ptr{Number})
        @test_broken !Compiler.known_is_valid_intrinsic_elptr(INF_LATTICE, Int)
        @test_broken (try w5b_load_ptr_number(Ptr{Number}(0)); false catch e; e isa ErrorException end)
        @test_broken (try w5b_store_ptr_number_catch(Ptr{Number}(0)) == (:caught, ErrorException) catch; false end)
        @test_broken w5b_pointerset_typeconf(Ptr{1}(0)) == (ErrorException, false)

        # Bug 5: `ssa_substitute_op!` (`ssair/inlining.jl:1906-1915`) folds `@isdefined(T)` to `true` on `TypeVar`
        @test w5b_check_sp(1) === false
        @test_broken w5b_caller_sp_ref(Ref{Any}(1)) === false

        # Bug 6: `sroa_mutables!` (`ssair/passes.jl:1880-2065`) drops mutations inside inlined `try` on catch path
        @test w5b_sroa_try_catch(false) === 2
        @test_broken w5b_sroa_try_catch(true) === 2

        # Bug 7: `inline_splatnew!` (`ssair/inlining.jl:1054-1075`) accepts non-Tuple structs without `TypeError`
        @test_broken (try w5b_make_pairbox(W5BNotATuple(10, 20)); false catch e; e isa TypeError end)

        # Bug 8: `narrow_opaque_closure!` (`ssair/inlining.jl:1219-1240`) ignores `istype` from `instanceof_tfunc`
        @test_broken (try w5b_make_oc_narrow(false); false catch e; e isa TypeError end)

        # Bug 9: `ismutationfree(Core.TypeName)` lets ADCE delete `setfield!` mutations on `Core.TypeName`
        orig_mm = W5BDummyTN.name.max_methods
        new_mm = orig_mm == UInt8(0) ? UInt8(7) : UInt8(0)
        w5b_outer_tn(W5BDummyTN.name, new_mm)
        @test_broken W5BDummyTN.name.max_methods === new_mm
        W5BDummyTN.name.max_methods = orig_mm
    end
end

println("Wave 5B Deep Compiler TFuncs & SSAIR Passes contracts suite passed cleanly!")
