# This file is a part of Julia. License is MIT: https://julialang.org/license
#
# Wave 5A — Formalizing Deep Untouched Compiler Subsystems & Edge Cases with
# `Base.Experimental.Contracts` and `Compiler.ContractsPass`.
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave5_compiler_edge.jl
#
# Scope (Wave 5A Deep Untouched Compiler Internals):
#   - `Compiler/src/abstractlattice.jl` & `Compiler/src/typelattice.jl` (`⊑`, `tmeet`, `tmerge`, `PartialOpaque`, `PartialTask`)
#   - `Compiler/src/opaque_closure.jl`         (`compute_oc_signature`, `Core.OpaqueClosure(::IRCode)`)
#   - `Compiler/src/abstractinterpretation.jl` (`clear_slot_aliases!`, `intersect_alias_tables!`, `invoke_rewrite`,
#                                               `abstract_apply`, `abstract_call_opaque_closure`, `abstract_eval_get_binding_type`)
#   - `Compiler/src/tfuncs.jl`                 (`abstract_applicable`)
#   - `Compiler/src/effects.jl`                (`encode_effects`, `decode_effects`, `merge_effects`)
#   - `Compiler/src/bindinginvalidations.jl`   (`scan_edge_list`)
#   - `Compiler/src/linkpolicy.jl`             (`LinkPolicy`)
#   - `Compiler/src/verifytrim.jl`             (`get_verify_typeinf_trim`, `runtime_functions`)
#   - `Compiler/src/ssair/EscapeAnalysis.jl`   (`analyze_escapes`, `escape_new!`, `escape_invoke!`, `EscapeInfo` lattice)
#   - `Compiler/src/ssair/heap.jl`             (`heapleft`, `heapright`, `heapparent`, `percolate_up!`, `heappush!`, `heappop!`)
#   - `Compiler/src/ssair/legacy.jl`           (`replace_code_newstyle!`, `inflate_ir!`)
#   - `Compiler/src/ssair/basicblock.jl`       (`StmtRange`, `BasicBlock`)

using Test
using InteractiveUtils: @activate
using Compiler

@activate Compiler

if !isdefined(Base.Experimental, :Contracts)
    Base.include(Base.Experimental, joinpath(@__DIR__, "..", "..", "base", "contracts.jl"))
end
using Base.Experimental.Contracts
using Compiler.ContractsPass

const EA = Compiler.EscapeAnalysis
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
#         Real Wave 5A `Compiler` Functions
# ============================================================================

# 1.1 `Compiler.clear_slot_aliases!` (Compiler/src/abstractinterpretation.jl:5109)
@contract Compiler.clear_slot_aliases!(aliases::Vector{Int}, slot::Int) begin
    @requires 1 <= slot <= length(aliases)
    @ensures length(aliases) == @old(length(aliases))
end

# 1.2 `Compiler.intersect_alias_tables!` (Compiler/src/abstractinterpretation.jl:4671)
@contract Compiler.intersect_alias_tables!(dest::Vector{Int}, src::Vector{Int}) begin
    @requires length(dest) == length(src)
    @ensures length(dest) == @old(length(dest))
end

# 1.3 `Compiler.invoke_rewrite` (Compiler/src/abstractinterpretation.jl:2669)
@contract Compiler.invoke_rewrite(xs::Vector{Any}) begin
    @requires length(xs) >= 3
end

# 1.4 `Compiler.heapleft` / `heapright` / `heapparent` (Compiler/src/ssair/heap.jl:7-9)
# `heapparent` (`div(i, 2)`) is proved directly; `heapleft`/`heapright` probe Stage 1 `mul_int` handling.
@contract Compiler.heapleft(i::Integer) begin
    @requires 1 <= i <= 1_000_000
    @ensures r -> r > i
end

@contract Compiler.heapright(i::Integer) begin
    @requires 1 <= i <= 1_000_000
    @ensures r -> r > i
end

@contract Compiler.heapparent(i::Integer) begin
    @requires 1 <= i <= 1_000_000
    @ensures r -> 0 <= r < i
end

# 1.5 `Compiler.ReinferUtils.scan_edge_list` (Compiler/src/bindinginvalidations.jl:40)
# Probes real Compiler `while i <= length(edges)` boundscheck folding without preconditions.
@contract Compiler.ReinferUtils.scan_edge_list(ci::Core.CodeInstance, binding::Core.Binding) begin
    @ensures r -> r === true || r === false
end

# ============================================================================
# Part 2: Faithful Wave 5A Compiler Kernels for `ContractsPass` Dual-Entry
#         Handoff and Unchecked `@boundscheck` Folding
#
# `ContractsPass` intentionally ignores foreign `@contract`s across root
# modules for codegen soundness (`_trusted_contract_of`), so we mirror key
# Wave 5A kernels locally to exercise BOTH public `ContractVerifyingInterpreter`
# AND verified-caller `UncheckedContractCacheOwner` handoff + LLVM codegen.
# ============================================================================

# 2.1 Mirror of `Compiler.clear_slot_aliases!` (abstractinterpretation.jl:5109)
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

function proved_clear_slot_aliases_caller!(aliases::Vector{Int}, slot::Int)
    (1 <= slot <= length(aliases)) || throw(BoundsError(aliases, slot))
    return clear_slot_aliases_kernel!(aliases, slot)
end

# 2.2 Mirror of `Compiler.intersect_alias_tables!` (abstractinterpretation.jl:4671)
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

function proved_intersect_alias_tables_caller!(dest::Vector{Int}, src::Vector{Int})
    length(dest) == length(src) || throw(DimensionMismatch("alias table length mismatch"))
    return intersect_alias_tables_kernel!(dest, src)
end

# 2.3 Mirror of `Compiler.invoke_rewrite` (abstractinterpretation.jl:2669)
function invoke_rewrite_kernel(xs::Vector{Int})
    n = length(xs)
    out = Vector{Int}(undef, n - 2)
    out[1] = xs[2]
    for i in 2:(n - 2)
        out[i] = xs[i + 2]
    end
    return out
end
@contract invoke_rewrite_kernel(xs::Vector{Int}) begin
    @requires length(xs) >= 3
    @ensures r -> length(r) == length(xs) - 2
end

function proved_invoke_rewrite_caller(xs::Vector{Int})
    length(xs) >= 3 || throw(ArgumentError("invoke requires at least 3 arguments"))
    return invoke_rewrite_kernel(xs)
end

# 2.4 Mirror of `Compiler.heapleft` / `heapright` / `heapparent` + swap step (ssair/heap.jl:7-29)
function heap_sift_step_kernel!(xs::Vector{Int}, i::Int)
    p = div(i, 2)
    if xs[i] < xs[p]
        tmp = xs[i]
        xs[i] = xs[p]
        xs[p] = tmp
        return p
    end
    return i
end
@contract heap_sift_step_kernel!(xs::Vector{Int}, i::Int) begin
    @requires 2 <= i <= length(xs)
    @ensures r -> 1 <= r <= i
    @ensures length(xs) == @old(length(xs))
end

function proved_heap_sift_step_caller!(xs::Vector{Int}, i::Int)
    (2 <= i <= length(xs)) || throw(BoundsError(xs, i))
    return heap_sift_step_kernel!(xs, i)
end

# 2.5 Mirror of `Compiler.BindingInvalidations.scan_edge_list` (bindinginvalidations.jl:40)
function scan_edge_list_kernel(edges::Vector{Int}, target::Int)
    i = 1
    while i <= length(edges)
        if edges[i] === target
            return true
        end
        i += 1
    end
    return false
end
@contract scan_edge_list_kernel(edges::Vector{Int}, target::Int) begin
    @requires length(edges) >= 0
end

# 2.6 Mirror of `Compiler.compute_oc_signature` fixed-arg extraction (opaque_closure.jl:13)
function extract_oc_argtypes_kernel(ir_argtypes::Vector{Int}, nargs::Int)
    out = Vector{Int}(undef, nargs)
    for i in 1:nargs
        out[i] = ir_argtypes[i + 1]
    end
    return out
end
@contract extract_oc_argtypes_kernel(ir_argtypes::Vector{Int}, nargs::Int) begin
    @requires 0 <= nargs <= length(ir_argtypes) - 1
    @ensures r -> length(r) == nargs
end

function proved_extract_oc_argtypes_caller(ir_argtypes::Vector{Int}, nargs::Int)
    (0 <= nargs <= length(ir_argtypes) - 1) || throw(BoundsError(ir_argtypes, nargs + 1))
    return extract_oc_argtypes_kernel(ir_argtypes, nargs)
end

# ============================================================================
# Part 3: Helper Types & Functions for Wave 5A Bug Witnesses
# ============================================================================

# Bug 1 helper: PartialOpaque merged with PartialTask
f_w5_po_pt(cond::Bool) = cond ? (Base.Experimental.@opaque (y::Int) -> y + 1) : Task(() -> 1)

# Bug 2 helper: PartialOpaque intersected with Union of OpaqueClosure types
const W5_OC1 = Core.OpaqueClosure{Tuple{Int}, Int}
const W5_OC2 = Core.OpaqueClosure{Tuple{Int}, Float64}
function f_w5_po_union(x::Any)
    oc = Base.Experimental.@opaque (y::Int) -> x
    oc2 = oc::Union{W5_OC1, W5_OC2}
    return oc2(1)
end

# Bug 3 helper: Core.get_binding_type stale-world miscompilation via EFFECTS_TOTAL
module W5ModGBT end
@noinline w5_gbt_helper(m::Module, s::Symbol) = Core.get_binding_type(m, s)
w5_call_gbt() = w5_gbt_helper(W5ModGBT, :y)

# Bug 4 helper: applicable stale-world miscompilation via EFFECTS_TOTAL
@noinline w5_app_helper(p::Pair{Any, Any}) = applicable(p.first, p.second)
struct W5AppArg end
w5_app_target(::Int) = 1
w5_call_app() = w5_app_helper(Pair{Any, Any}(w5_app_target, W5AppArg()))

# Bug 5 helper: abstract_apply Vararg{Const} crash
struct W5OneConst end
Base.iterate(::W5OneConst) = (1, nothing)
Base.iterate(::W5OneConst, ::Nothing) = nothing
f_w5_apply_va_const(xs::Vararg{W5OneConst}) = Core._apply_iterate(Base.iterate, +, xs...)

# Bug 6 helper: opaque_closure.jl compute_oc_signature crash on UnionAll/Union Tuple
f_w5_oc_va_ua(x::Int, y::Tuple{T, Vararg{T}} where T) = y
f_w5_oc_va_un(x::Int, y::Union{Tuple{Int}, Tuple{Float64}}) = y

# Bug 7 helper: EscapeAnalysis :splatnew unsoundness
mutable struct W5EABox
    x::Int
end
struct W5EAPair
    a::W5EABox
    b::W5EABox
end
@eval function f_w5_ea_splatnew()
    a = $(Expr(:new, W5EABox, 1))
    b = $(Expr(:new, W5EABox, 2))
    t = (a, b)
    p = $(Expr(:splatnew, W5EAPair, :t))
    return getfield(p, :b)
end

# Bug 8 helper: EscapeAnalysis escape_invoke! vararg ArgAliasing crash & unsoundness
mutable struct W5BoxVA
    x::Any
end
@noinline function w5_va_store!(a::W5BoxVA, xs...)
    a.x = xs
    return nothing
end
function w5_caller_va_zero()
    a = W5BoxVA(nothing)
    w5_va_store!(a)
    return a
end
function w5_caller_va_many()
    a = W5BoxVA(nothing)
    b = W5BoxVA(1)
    c = W5BoxVA(2)
    w5_va_store!(a, b, c)
    return a
end

# Bug 10 helper: TrimVerifier runtime_functions denylist bypass via 2-tuple foreigncall
f_w5_trim_jlapply(x::Any) = ccall((:jl_apply, "libjulia-internal"), Any, (Any,), x)

# ============================================================================
# Part 4: Verification, Auditing, and Wave 5A Bug-Witness Suite
# ============================================================================

@testset "Wave 5A — Deep Untouched Compiler Contracts, ContractsPass & Edge-Case Witnesses" begin

    @testset "1. Direct verification & boundscheck folding on real Wave 5A Compiler functions" begin
        rep_csa = verify(Compiler.clear_slot_aliases!, (Vector{Int}, Int))
        @test rep_csa.rcjulia_ok
        @test count(o -> o.status === :proved, rep_csa.obligations) == 1
        @test all(o -> o.status === :proved, rep_csa.obligations)

        rep_iat = verify(Compiler.intersect_alias_tables!, (Vector{Int}, Vector{Int}))
        @test rep_iat.rcjulia_ok
        @test count(o -> o.status === :proved, rep_iat.obligations) == 1
        @test all(o -> o.status === :proved, rep_iat.obligations)

        rep_hp = verify(Compiler.heapparent, (Int,))
        @test rep_hp.rcjulia_ok
        @test all(o -> o.status === :proved, rep_hp.obligations)

        # Documented Stage 1 gap: `2i` (`mul_int`) in `heapleft`/`heapright`
        rep_hl = verify(Compiler.heapleft, (Int,))
        @test rep_hl.rcjulia_ok
        @test any(o -> o.status === :failed, rep_hl.obligations)

        rep_hr = verify(Compiler.heapright, (Int,))
        @test rep_hr.rcjulia_ok
        @test any(o -> o.status === :failed, rep_hr.obligations)

        # Public boundscheck folding on real Wave 5A Compiler functions
        for (f, tt, expected_pub_folded) in Any[
            (Compiler.clear_slot_aliases!, (Vector{Int}, Int), 2),
            (Compiler.intersect_alias_tables!, (Vector{Int}, Vector{Int}), 2),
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
    end

    @testset "2. ContractsPass folding & dual-CodeInstance handoff on Wave 5A kernels" begin
        # 2a. clear_slot_aliases_kernel!
        @test_verified clear_slot_aliases_kernel!(Vector{Int}, Int)
        tt_csa = (Vector{Int}, Int)
        nat_c = count_boundschecks(code_ircode_verified(clear_slot_aliases_kernel!, tt_csa; interp=Compiler.NativeInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(clear_slot_aliases_kernel!, tt_csa)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 3
            @test unc_c.bc_true == 0 && unc_c.bc_false == 3
            unc_comp = compile_unchecked(clear_slot_aliases_kernel!, tt_csa)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_csa = ContractVerifyingInterpreter()
        caller_ir_csa, _ = code_ircode_verified(proved_clear_slot_aliases_caller!, tt_csa; interp=interp_csa)
        @test any(t -> t[1] === :clear_slot_aliases_kernel! && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_csa))
        @test interp_csa.stats.dual_entry_handoffs >= 1
        comp_csa = compile_verified(proved_clear_slot_aliases_caller!, tt_csa; interp=ContractVerifyingInterpreter())
        @test invoke(proved_clear_slot_aliases_caller!, comp_csa.ci, [2, 1, 2, 3], 2) == [0, 0, 0, 3]
        @test_throws BoundsError invoke(proved_clear_slot_aliases_caller!, comp_csa.ci, [1, 2], 5)

        # 2b. intersect_alias_tables_kernel!
        @test_verified intersect_alias_tables_kernel!(Vector{Int}, Vector{Int})
        tt_iat = (Vector{Int}, Vector{Int})
        nat_c = count_boundschecks(code_ircode_verified(intersect_alias_tables_kernel!, tt_iat; interp=Compiler.NativeInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(intersect_alias_tables_kernel!, tt_iat)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 4
            @test unc_c.bc_true == 0 && unc_c.bc_false == 4
            unc_comp = compile_unchecked(intersect_alias_tables_kernel!, tt_iat)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_iat = ContractVerifyingInterpreter()
        caller_ir_iat, _ = code_ircode_verified(proved_intersect_alias_tables_caller!, tt_iat; interp=interp_iat)
        @test any(t -> t[1] === :intersect_alias_tables_kernel! && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_iat))
        comp_iat = compile_verified(proved_intersect_alias_tables_caller!, tt_iat; interp=ContractVerifyingInterpreter())
        d = [1, 2, 3]
        @test invoke(proved_intersect_alias_tables_caller!, comp_iat.ci, d, [1, 9, 3]) === true
        @test d == [1, 0, 3]
        @test_throws DimensionMismatch invoke(proved_intersect_alias_tables_caller!, comp_iat.ci, [1, 2], [1])

        # 2c. invoke_rewrite_kernel
        @test_verified invoke_rewrite_kernel(Vector{Int})
        tt_irw = (Vector{Int},)
        nat_c = count_boundschecks(code_ircode_verified(invoke_rewrite_kernel, tt_irw; interp=Compiler.NativeInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(invoke_rewrite_kernel, tt_irw)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 4
            @test unc_c.bc_true == 0 && unc_c.bc_false == 4
            unc_comp = compile_unchecked(invoke_rewrite_kernel, tt_irw)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_irw = ContractVerifyingInterpreter()
        caller_ir_irw, _ = code_ircode_verified(proved_invoke_rewrite_caller, tt_irw; interp=interp_irw)
        @test any(t -> t[1] === :invoke_rewrite_kernel && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_irw))
        comp_irw = compile_verified(proved_invoke_rewrite_caller, tt_irw; interp=ContractVerifyingInterpreter())
        @test invoke(proved_invoke_rewrite_caller, comp_irw.ci, [99, 10, 20, 30, 40]) == [10, 30, 40]
        @test_throws ArgumentError invoke(proved_invoke_rewrite_caller, comp_irw.ci, [1, 2])

        # 2d. heap_sift_step_kernel! (ssair/heap.jl)
        @test_verified heap_sift_step_kernel!(Vector{Int}, Int)
        tt_hs = (Vector{Int}, Int)
        nat_c = count_boundschecks(code_ircode_verified(heap_sift_step_kernel!, tt_hs; interp=Compiler.NativeInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(heap_sift_step_kernel!, tt_hs)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true >= 4
            @test unc_c.bc_true == 0 && unc_c.bc_false == nat_c.bc_true
            unc_comp = compile_unchecked(heap_sift_step_kernel!, tt_hs)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_hs = ContractVerifyingInterpreter()
        caller_ir_hs, _ = code_ircode_verified(proved_heap_sift_step_caller!, tt_hs; interp=interp_hs)
        @test any(t -> t[1] === :heap_sift_step_kernel! && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_hs))
        comp_hs = compile_verified(proved_heap_sift_step_caller!, tt_hs; interp=ContractVerifyingInterpreter())
        hv = [10, 5, 20, 1]
        @test invoke(proved_heap_sift_step_caller!, comp_hs.ci, hv, 4) === 2
        @test hv == [10, 1, 20, 5]
        @test_throws BoundsError invoke(proved_heap_sift_step_caller!, comp_hs.ci, [1], 1)

        # 2e. scan_edge_list_kernel (bindinginvalidations.jl:40, public folding without @requires)
        @test_verified scan_edge_list_kernel(Vector{Int}, Int)
        tt_se = (Vector{Int}, Int)
        nat_c = count_boundschecks(code_ircode_verified(scan_edge_list_kernel, tt_se; interp=Compiler.NativeInterpreter())[1])
        pub_c = count_boundschecks(code_ircode_verified(scan_edge_list_kernel, tt_se; interp=ContractVerifyingInterpreter())[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 1 && pub_c.bc_true == 0 && pub_c.bc_false == 1
            pub_comp = compile_verified(scan_edge_list_kernel, tt_se; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(pub_comp.mi, pub_comp.src)))
            @test invoke(scan_edge_list_kernel, pub_comp.ci, [3, 7, 11], 7) === true
            @test invoke(scan_edge_list_kernel, pub_comp.ci, [3, 7, 11], 5) === false
        end

        # 2f. extract_oc_argtypes_kernel (opaque_closure.jl:13)
        @test_verified extract_oc_argtypes_kernel(Vector{Int}, Int)
        tt_oc = (Vector{Int}, Int)
        nat_c = count_boundschecks(code_ircode_verified(extract_oc_argtypes_kernel, tt_oc; interp=Compiler.NativeInterpreter())[1])
        unc_c = count_boundschecks(code_ircode_unchecked(extract_oc_argtypes_kernel, tt_oc)[1])
        if !CHECK_BOUNDS_YES
            @test nat_c.bc_true == 2
            @test unc_c.bc_true == 0 && unc_c.bc_false == 2
            unc_comp = compile_unchecked(extract_oc_argtypes_kernel, tt_oc)
            @test !occursin("boundserror", lowercase(llvm_ir_for(unc_comp.mi, unc_comp.src)))
        end
        interp_oc = ContractVerifyingInterpreter()
        caller_ir_oc, _ = code_ircode_verified(proved_extract_oc_argtypes_caller, tt_oc; interp=interp_oc)
        @test any(t -> t[1] === :extract_oc_argtypes_kernel && t[2] isa UncheckedContractCacheOwner, invoked_targets(caller_ir_oc))
        comp_oc = compile_verified(proved_extract_oc_argtypes_caller, tt_oc; interp=ContractVerifyingInterpreter())
        @test invoke(proved_extract_oc_argtypes_caller, comp_oc.ci, [0, 10, 20], 2) == [10, 20]
        @test_throws BoundsError invoke(proved_extract_oc_argtypes_caller, comp_oc.ci, [0, 10], 2)
    end

    @testset "3. Verified Invariants: Effects encoding, EscapeInfo lattice, StmtRange, LinkPolicy" begin
        # Effects encode/decode round-trip bijection across all valid combinations
        for c in (Compiler.ALWAYS_TRUE, Compiler.ALWAYS_FALSE, Compiler.CONSISTENT_IF_NOTRETURNED,
                  Compiler.CONSISTENT_IF_INACCESSIBLEMEMONLY,
                  Compiler.CONSISTENT_IF_NOTRETURNED | Compiler.CONSISTENT_IF_INACCESSIBLEMEMONLY),
            e in (Compiler.ALWAYS_TRUE, Compiler.ALWAYS_FALSE, Compiler.EFFECT_FREE_IF_INACCESSIBLEMEMONLY),
            re in (Compiler.ALWAYS_TRUE, Compiler.ALWAYS_FALSE, Compiler.RESET_SAFE_IF_INACCESSIBLEMEMONLY),
            n in (false, true), t in (false, true), s in (false, true),
            m in (Compiler.ALWAYS_TRUE, Compiler.ALWAYS_FALSE, Compiler.INACCESSIBLEMEM_OR_ARGMEMONLY),
            u in (Compiler.ALWAYS_TRUE, Compiler.ALWAYS_FALSE, Compiler.NOUB_IF_NOINBOUNDS),
            o in (Compiler.ALWAYS_TRUE, Compiler.ALWAYS_FALSE, Compiler.CONSISTENT_OVERLAY),
            r in (false, true)
            eff = Compiler.Effects(c, e, re, n, t, s, m, u, o, r)
            @test Compiler.decode_effects(Compiler.encode_effects(eff)) === eff
        end

        # EscapeInfo lattice partial-order / join / hash consistency
        ea_elems = Any[
            EA.NotAnalyzed(), EA.NoEscape(), EA.ArgEscape(),
            EA.ReturnEscape(1), EA.ReturnEscape(2),
            EA.ThrownEscape(1), EA.ThrownEscape(2), EA.AllEscape(),
            EA.EscapeInfo(true, false, BitSet([1]), EA.IndexableFields(2), BitSet([1])),
            EA.EscapeInfo(true, false, BitSet([1]), EA.Unindexable(), BitSet([1])),
        ]
        for a in ea_elems, b in ea_elems
            @test (a == b) == (EA.:(⊑ₑ)(a, b) && EA.:(⊑ₑ)(b, a))
            if a == b
                @test hash(a) == hash(b)
            end
            j = EA.:(⊔ₑ)(a, b)
            @test EA.:(⊑ₑ)(a, j) && EA.:(⊑ₑ)(b, j)
        end

        # StmtRange iteration handles stop < start cleanly
        sr_valid = Compiler.StmtRange(2, 4)
        @test length(sr_valid) == 3
        @test collect(sr_valid) == [2, 3, 4]
        sr_empty = Compiler.StmtRange(5, 3)
        @test isempty(sr_empty)
        @test iterate(sr_empty) === nothing

        # LinkPolicy constructor invariants
        @test Compiler.LinkPolicy(:lazy).symbol === nothing
        @test Compiler.LinkPolicy(:dynamic, :foo).symbol === :foo
        @test_throws ArgumentError Compiler.LinkPolicy(:invalid)
        @test_throws ArgumentError Compiler.LinkPolicy(:lazy, :redirect)
    end

    @testset "4. Wave 5A Confirmed Bug Witnesses (All Live-Verified)" begin
        # Bug 1: `⊑(::PartialsLattice, ::PartialOpaque, ::PartialTask)` crashes with MethodError
        @test_throws MethodError Base.code_typed(f_w5_po_pt, (Bool,))

        # Bug 2: `tmeet(::PartialsLattice, ::PartialOpaque, Union{OC1, OC2})` violates PartialOpaque
        # DataType invariant and crashes `abstract_call_opaque_closure` with TypeError
        @test_throws TypeError Base.code_typed(f_w5_po_union, (Any,))

        # Bug 3: `abstract_eval_get_binding_type` marks dynamic `Core.get_binding_type(m, s)`
        # as EFFECTS_TOTAL without binding backedge, permanently folding stale `Any` across worlds
        gbt_before = w5_call_gbt()
        @test gbt_before === Any
        Core.eval(W5ModGBT, :(global y::Int = 42))
        @test Core.get_binding_type(W5ModGBT, :y) === Int
        @test_broken w5_call_gbt() === Int  # returns stale Any!

        # Bug 4: `abstract_applicable` returns EFFECTS_TOTAL even with NoCallInfo(),
        # permanently folding stale `false` across worlds after adding a method
        app_before = w5_call_app()
        @test app_before === false
        @eval w5_app_target(::W5AppArg) = 2
        @test applicable(w5_app_target, W5AppArg()) === true
        @test_broken w5_call_app() === true  # returns stale false!

        # Bug 5: `abstract_apply` passes non-Type lattice element (`Const(1)`) directly to
        # `Vararg{argt}` without `widenconst`, crashing type inference with TypeError
        @test_throws TypeError Base.code_typed(f_w5_apply_va_const, (Vararg{W5OneConst},))

        # Bug 6: `opaque_closure.jl:compute_oc_signature` accesses `.parameters` on UnionAll / Union Tuple
        ir_ua, _ = only(Base.code_ircode(f_w5_oc_va_ua, (Int, Tuple{T, Vararg{T}} where T)))
        @test_throws FieldError Core.OpaqueClosure(ir_ua; isva=true)
        ir_un, _ = only(Base.code_ircode(f_w5_oc_va_un, (Int, Union{Tuple{Int}, Tuple{Float64}})))
        @test_throws FieldError Core.OpaqueClosure(ir_un; isva=true)

        # Bug 7: `EscapeAnalysis.escape_new!` mishandles `:splatnew`, failing to propagate
        # ReturnEscape to field 2 (`%2`), which is directly returned by `f_w5_ea_splatnew`
        ir_sn, _ = only(Base.code_ircode(f_w5_ea_splatnew, (); optimize_until=2))
        est_sn = EA.analyze_escapes(ir_sn, 1, Compiler.optimizer_lattice(Compiler.NativeInterpreter()), mi -> false)
        @test_broken EA.has_return_escape(est_sn[Core.SSAValue(2)])

        # Bug 8: `EscapeAnalysis.escape_invoke!` fails on vararg `ArgAliasing`:
        # (a) 0 varargs throws BoundsError, (b) >=2 varargs misses return escape of 2nd vararg
        ir_c0, _ = only(Base.code_ircode(w5_va_store!, (W5BoxVA,)))
        cache_c0 = EA.ArgEscapeCache(EA.analyze_escapes(ir_c0, 3, Compiler.optimizer_lattice(Compiler.NativeInterpreter()), mi -> false))
        ir_z, _ = only(Base.code_ircode(w5_caller_va_zero, ()))
        @test_throws BoundsError EA.analyze_escapes(ir_z, 1, Compiler.optimizer_lattice(Compiler.NativeInterpreter()),
            ci -> ((ci isa Core.MethodInstance ? ci : ci.def).def.name === :w5_va_store! ? cache_c0 : false))

        ir_c2, _ = only(Base.code_ircode(w5_va_store!, (W5BoxVA, W5BoxVA, W5BoxVA)))
        cache_c2 = EA.ArgEscapeCache(EA.analyze_escapes(ir_c2, 3, Compiler.optimizer_lattice(Compiler.NativeInterpreter()), mi -> false))
        ir_m, _ = only(Base.code_ircode(w5_caller_va_many, ()))
        est_m = EA.analyze_escapes(ir_m, 1, Compiler.optimizer_lattice(Compiler.NativeInterpreter()),
            ci -> ((ci isa Core.MethodInstance ? ci : ci.def).def.name === :w5_va_store! ? cache_c2 : false))
        @test_broken EA.has_return_escape(est_m[Core.SSAValue(3)]) # %3 (c) stored in returned %1.x!

        # Bug 9: `Compiler.inflate_ir!` corrupts PhiNode virtual entry edge `0` into BB `1`,
        # breaking `replace_code_newstyle!` -> `inflate_ir` round-trip and failing `verify_ir`
        di = Compiler.DebugInfoStream(nothing, Core.DebugInfo(:w5_phi0), 4)
        di.def = :w5_phi0
        ir_phi0 = Compiler.IRCode(
            Compiler.InstructionStream(
                Any[Core.PhiNode(Int32[0, 1], Any[Core.Argument(2), Core.SSAValue(1)]),
                    Expr(:call, Core.Intrinsics.sle_int, Core.SSAValue(1), 0),
                    Core.GotoIfNot(Core.SSAValue(2), 1),
                    Core.ReturnNode(Core.SSAValue(1))],
                Any[Int, Bool, Any, Any],
                Compiler.CallInfo[Compiler.NoCallInfo() for _ in 1:4],
                di.codelocs,
                UInt32[0, 0, 0, 0]),
            Compiler.CFG(
                Compiler.BasicBlock[
                    Compiler.BasicBlock(Compiler.StmtRange(1, 3), Int[0, 1], Int[1, 2]),
                    Compiler.BasicBlock(Compiler.StmtRange(4, 4), Int[1], Int[])],
                Int[4]),
            di, Any[Any, Int], Expr[], Compiler.VarState[], Compiler.WorldRange(1, typemax(UInt)))
        @test (Compiler.verify_ir(ir_phi0); true)
        ci_rt = ccall(:jl_new_code_info_uninit, Ref{Core.CodeInfo}, ())
        ci_rt.slotnames = [:f, :x]
        ci_rt.slotflags = UInt8[0, 0]
        ci_rt.slottypes = Any[Any, Int]
        ci_rt.nargs = 2
        ci_rt.isva = false
        ci_rt.min_world = 1
        ci_rt.max_world = typemax(UInt)
        Compiler.replace_code_newstyle!(ci_rt, ir_phi0)
        @test (ci_rt.code[1]::Core.PhiNode).edges == Int32[0, 3]
        ir_back = Compiler.inflate_ir(ci_rt)
        @test_broken (ir_back.stmts.stmt[1]::Core.PhiNode).edges == Int32[0, 1] # corrupted to Int32[1, 1]!

        # Bug 10: `TrimVerifier` runtime_functions denylist (`:jl_apply`) only checks 1-arg tuple spec
        ci_ja, _ = only(Base.code_typed(f_w5_trim_jlapply, (Any,)))
        mi_ja = Base.method_instances(f_w5_trim_jlapply, (Any,), Base.get_world_counter())[1]
        w_ja = Base.get_world_counter()
        cinst_ja = Core.CodeInstance(mi_ja, :trim, Any, Any, nothing, ci_ja, Int32(0), w_ja, typemax(UInt), UInt32(0), nothing, nothing, Core.svec())
        trim_errs, _ = Compiler.TrimVerifier.get_verify_typeinf_trim(Any[cinst_ja, ci_ja])
        @test_broken !isempty(trim_errs) # 0 errors despite ccall((:jl_apply, "libjulia-internal"), ...)

        # Bug 11: `Compiler.StmtRange` allows `stop < start` without overriding `length`,
        # returning negative length (`-1`) and crashing `collect`/`Vector` with ArgumentError
        sr_neg = Compiler.StmtRange(5, 3)
        @test isempty(sr_neg)
        @test_broken length(sr_neg) == 0 # returns -1!
        @test_throws ArgumentError collect(sr_neg)
    end
end

println("Wave 5A Deep Compiler Edge-Case contracts & bug-witness suite passed cleanly!")
