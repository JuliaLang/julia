# This file is a part of Julia. License is MIT: https://julialang.org/license

# Native Compiler Pass for Contract Verification-Guided Optimization (`Compiler.ContractsPass`).
#
# Runs natively as `@pass "CC: CONTRACTS"` inside `Compiler.run_passes_ipo_safe` on
# `NativeInterpreter` (no separate `AbstractInterpreter` required!), consuming
# `Compiler.ContractsVerifier`'s single Stage 1 IRCode analyzer and
# `Base.Experimental.Contracts`'s out-of-line `@contract` / `@axiom` metadata.
#
# Same-`MethodInstance` dual-`CodeInstance` handoff:
# 1. Public compilation (normal cache owner):
#    - NEVER assumes `own_meta.requires`; folds ONLY `@boundscheck`s proved by internal
#      control flow (e.g. `eachindex`, `1:length(x)`, `checkbounds(x, perm)` in body).
#    - Preserves normal Julia safety and `:noub` effects for all unproved callers.
# 2. Proved-caller handoff (`UncheckedContractCacheOwner(mi, cmeta)`):
#    - When a caller statically proves a non-inlined callee's `@requires`,
#      `handoff_dual_entries!` compiles the SAME `MethodInstance` via
#      `typeinf_ext(interp, res, UncheckedContractCacheOwner(mi, cmeta), SOURCE_MODE_ABI)`,
#      which ingests `own_meta.requires`, folds proved `@boundscheck`s (disabled under
#      `--check-bounds=yes`), prunes redundant throw guards, and taints `noub = ALWAYS_FALSE`.
#    - Rewrites `Expr(:invoke, ci_pub, ...)` -> `Expr(:invoke, ci_unchk, ...)` while
#      preserving `ci_pub`'s `IR_FLAG_NOUB` on that proved call edge.

module ContractsPass

using Base
const CC = parentmodule(@__MODULE__)
const CV = CC.ContractsVerifier

using ..Compiler: IRCode, SSAValue, GotoNode, GotoIfNot, ReturnNode, PhiNode,
                  IR_FLAG_NOUB

export UncheckedContractCacheOwner, PassStats, with_pass_stats,
       has_contract_requires, count_boundschecks, contracts_pass!,
       code_ircode_unchecked, infer_effects_unchecked, compile_unchecked

@inline function _contracts_mod_or_nothing()
    return isdefined(Base.Experimental, :Contracts) ? Base.Experimental.Contracts : nothing
end

# ============================================================================
# 1. Contract Lookup, Invalidation Edges & Task-Local Pass State
# ============================================================================

struct UncheckedContractCacheOwner
    root::Core.MethodInstance
    contract::Any
    parent_owner::Any
end
UncheckedContractCacheOwner(root::Core.MethodInstance) = UncheckedContractCacheOwner(root, nothing, nothing)
UncheckedContractCacheOwner(root::Core.MethodInstance, contract) = UncheckedContractCacheOwner(root, contract, nothing)

mutable struct PassStats
    folded_boundschecks::Int
    folded_guards::Int
    dual_entry_handoffs::Int
    skipped_check_bounds_yes::Int
end
PassStats() = PassStats(0, 0, 0, 0)

const _UNCHECKED_ROOT_KEY = :_ContractsPass_unchecked_root
const _IN_PROGRESS_KEY    = :_ContractsPass_in_progress_methods
const _PASS_STATS_KEY     = :_ContractsPass_stats
const _SELF_INVOKING_FLAG = :_ContractsPass_self_invoking
const _SELF_INVOKING_LOCK = Base.ReentrantLock()
const _SELF_INVOKING_CIS  = Set{Core.CodeInstance}()

function _mark_self_invoking_ci!(ci::Core.CodeInstance)
    Base.@lock _SELF_INVOKING_LOCK begin
        length(_SELF_INVOKING_CIS) > 2048 && empty!(_SELF_INVOKING_CIS)
        push!(_SELF_INVOKING_CIS, ci)
    end
end

function _is_self_invoking_ci(ci::Core.CodeInstance)
    return Base.@lock _SELF_INVOKING_LOCK (ci in _SELF_INVOKING_CIS)
end

function _ircode_has_self_invoke(ir::IRCode, mi::Core.MethodInstance)
    for i in 1:length(ir.stmts)
        st = ir.stmts.stmt[i]
        if (Meta.isexpr(st, :invoke) || Meta.isexpr(st, :invoke_modify)) && !isempty(st.args)
            arg1 = st.args[1]
            if (arg1 isa Core.CodeInstance && CC.get_ci_mi(arg1) === mi) || arg1 === mi
                return true
            end
        end
    end
    return false
end

function _current_unchecked_root()
    return get(task_local_storage(), _UNCHECKED_ROOT_KEY, nothing)
end

function with_unchecked_root(f, mi::Union{Core.MethodInstance, Nothing})
    tls = task_local_storage()
    prev = get(tls, _UNCHECKED_ROOT_KEY, nothing)
    tls[_UNCHECKED_ROOT_KEY] = mi
    try
        return f()
    finally
        if prev === nothing
            delete!(tls, _UNCHECKED_ROOT_KEY)
        else
            tls[_UNCHECKED_ROOT_KEY] = prev
        end
    end
end

function _in_progress_methods()
    tls = task_local_storage()
    s = get(tls, _IN_PROGRESS_KEY, nothing)
    if s === nothing
        s = Set{Method}()
        tls[_IN_PROGRESS_KEY] = s
    end
    return s::Set{Method}
end

function _current_stats()
    return get(task_local_storage(), _PASS_STATS_KEY, nothing)
end

"""
    with_pass_stats(f) -> (result, stats::PassStats)

Run `f()` while collecting `ContractsPass` counters in a fresh `PassStats`.
"""
function with_pass_stats(f)
    tls = task_local_storage()
    prev = get(tls, _PASS_STATS_KEY, nothing)
    stats = PassStats()
    tls[_PASS_STATS_KEY] = stats
    try
        return f(), stats
    finally
        if prev === nothing
            delete!(tls, _PASS_STATS_KEY)
        else
            tls[_PASS_STATS_KEY] = prev
        end
    end
end

function _contract_of(m::Method; world::Union{UInt, Nothing}=nothing)
    w = world === nothing ? Base.get_world_counter() : world
    return CV._contract_of(m; world=w)
end

"""
    has_contract_requires(m::Method; world::Union{UInt, Nothing}=nothing) -> Bool

Return `true` if `m` has an out-of-line `@contract` or `@axiom` with at least
one `@requires` clause eligible for dual-`CodeInstance` handoff.
"""
function has_contract_requires(m::Method; world::Union{UInt, Nothing}=nothing)
    cmeta = _contract_of(m; world=world)
    return cmeta !== nothing && !isempty(cmeta.requires)
end

function _is_array_checkbounds(mi::Core.MethodInstance)
    mi.def isa Method || return false
    m = mi.def::Method
    (m.name === :checkbounds && m.module === Base) || return false
    ps = Base.unwrap_unionall(mi.specTypes).parameters
    length(ps) == 4 || return false
    return ps[2] <: Type{Bool} && ps[3] <: AbstractArray && ps[4] <: AbstractArray
end

# Used by `Compiler.src_inlining_policy` when `OptimizationParams(interp).preserve_contract_boundaries`
# is true (during `verify` and predicate IR summarization): keep `@axiom`, array `checkbounds`,
# and `Base.mightalias` uninlined so Stage 1 recognizes them directly.
function _should_preserve_boundary(interp::CC.AbstractInterpreter, mi::Core.MethodInstance, stmt_flag::UInt32)
    mi.def isa Method || return false
    CC.is_stmt_inline(stmt_flag) && return false
    m = mi.def::Method
    if m.name === :mightalias && m.module === Base
        return true
    end
    _is_array_checkbounds(mi) && return true
    if _contracts_mod_or_nothing() !== nothing
        cmeta = _contract_of(m; world=CC.get_inference_world(interp))
        cmeta !== nothing && cmeta.is_axiom && return true
    end
    return false
end

function _record_pred_ci_edge!(sv::CC.OptimizationState, interp::CC.AbstractInterpreter,
                               @nospecialize(fn), @nospecialize(argtypes::Tuple))
    fn === nothing && return nothing
    mt = CC.method_table(interp)
    tt = Tuple{Core.Typeof(fn), argtypes...}
    matches = try CC.findall(tt, mt) catch; nothing end
    matches === nothing || CC.narrow_valid_worlds!(sv, CC.get_inference_world(interp), matches.valid_worlds)
    (matches !== nothing && CC.length(matches) == 1) || return nothing
    mi = CC.specialize_method(matches[1])
    # Guard against self-referential predicates (e.g. `@axiom g(x) @ensures r -> r == g(x)`)
    active = get!(() -> Set{Core.MethodInstance}(), task_local_storage(), :_ContractsPass_active_pred_edges)::Set{Core.MethodInstance}
    if mi in active
        push!(sv.inlining.edges, mi)
        return nothing
    end
    push!(active, mi)
    ci = try
        # Infer via `typeinf_ext` so the predicate's own binding/method backedges (e.g. `const K`)
        # attach to a cached `CodeInstance` and cascade invalidation to callers & unchecked entries.
        CC.typeinf_ext(interp, mi, CC.SOURCE_MODE_NOT_REQUIRED)
    catch
        nothing
    finally
        delete!(active, mi)
    end
    if ci isa Core.CodeInstance
        push!(sv.inlining.edges, ci)
        return ci
    end
    push!(sv.inlining.edges, mi)
    return nothing
end

function _record_contract_edges!(sv::CC.OptimizationState, interp::CC.AbstractInterpreter,
                                 m::Method, cmeta, @nospecialize(pred_argtypes::Tuple)=(),
                                 @nospecialize(ret_t)=nothing)
    cmod = _contracts_mod_or_nothing()
    cmod === nothing && return nothing
    mt = CC.method_table(interp)
    world = CC.get_inference_world(interp)
    for fn in (cmod._axiom_for, cmod._contract_for)
        tt = Tuple{Core.Typeof(fn), Type{m.sig}}
        push!(sv.inlining.edges, tt, Core.methodtable)
        matches = try CC.findall(tt, mt) catch; nothing end
        matches === nothing || CC.narrow_valid_worlds!(sv, world, matches.valid_worlds)
        if matches !== nothing && CC.length(matches) == 1
            push!(sv.inlining.edges, CC.specialize_method(matches[1]))
        end
    end
    if cmeta !== nothing && !isempty(pred_argtypes)
        for cl in cmeta.requires
            _record_pred_ci_edge!(sv, interp, cl.pred_fn, pred_argtypes)
        end
        if ret_t !== nothing
            for cl in cmeta.ensures
                _record_pred_ci_edge!(sv, interp, cl.pred_fn, (ret_t, pred_argtypes...))
            end
        end
    end
    return nothing
end

# ============================================================================
# 2. `@boundscheck` Folding, Guard Pruning & Dual-`CodeInstance` Handoff
# ============================================================================

"""
    count_boundschecks(ir::IRCode) -> NamedTuple{(:bc_true, :bc_false, :bc_prop)}
    count_boundschecks(src::Core.CodeInfo) -> NamedTuple{(:bc_true, :bc_false, :bc_prop)}

Count `Expr(:boundscheck, true)`, `Expr(:boundscheck, false)`, and 0-arg
`Expr(:boundscheck)` statements in `ir` or `src`.
"""
function count_boundschecks(stmts)
    n_true = 0
    n_false = 0
    n_prop = 0
    for st in stmts
        if Meta.isexpr(st, :boundscheck)
            if isempty(st.args)
                n_prop += 1
            elseif st.args[1] === true
                n_true += 1
            elseif st.args[1] === false
                n_false += 1
            end
        end
    end
    return (bc_true=n_true, bc_false=n_false, bc_prop=n_prop)
end
count_boundschecks(ir::IRCode) = count_boundschecks(ir.stmts.stmt)
count_boundschecks(src::Core.CodeInfo) = count_boundschecks(src.code)

function _fold_proved_boundschecks_with_analysis!(ir::IRCode, stmt_states::Dict{Int, CV.FactState},
                                                  stats::Union{PassStats, Nothing})
    counts = count_boundschecks(ir)
    total_active = counts.bc_true + counts.bc_prop

    # SOUNDNESS INVARIANT: Under `--check-bounds=yes`, NEVER fold any bounds checks!
    if Base.JLOptions().check_bounds == 1
        if stats !== nothing && total_active > 0
            stats.skipped_check_bounds_yes += total_active
        end
        return (folded=0, total=total_active)
    end
    total_active == 0 && return (folded=0, total=0)

    use_counts = CV._compute_ssa_use_counts(ir)
    dt = CC.construct_domtree(ir)
    folded = 0
    for idx in 1:length(ir.stmts)
        stmt = ir.stmts.stmt[idx]
        Meta.isexpr(stmt, :boundscheck) || continue
        (isempty(stmt.args) || stmt.args[1] === true) || continue

        checks, has_unrec = CV._find_all_bounds_checks_in_region(ir, idx, stmt_states;
                                                                 use_counts=use_counts, domtree=dt)
        (isempty(checks) || has_unrec) && continue

        st_bc = get(stmt_states, idx, checks[1].state)
        all_proved = true
        for ch in checks
            st_use = get(stmt_states, ch.check_idx, st_bc)
            if !CV._proves_inbounds(st_use, ch.idx_term, ch.len_term)
                all_proved = false
                break
            end
        end

        if all_proved
            ir.stmts.stmt[idx] = Expr(:boundscheck, false)
            folded += 1
        end
    end

    if stats !== nothing && folded > 0
        stats.folded_boundschecks += folded
    end
    return (folded=folded, total=total_active)
end

function _is_simple_throw_bb(ir::IRCode, bb_idx::Int)
    (1 <= bb_idx <= length(ir.cfg.blocks)) || return false
    bb = ir.cfg.blocks[bb_idx]
    isempty(bb.stmts) && return false
    for i in bb.stmts
        ir.stmts.stmt[i] isa PhiNode && return false
    end
    last_st = ir.stmts.stmt[bb.stmts.stop]
    return last_st isa ReturnNode && !isdefined(last_st, :val)
end

function _eval_guard_fact(st::CV.FactState, fact, id_arg_map::Dict{Int, CV.AbstractTerm})
    ck = fact[1]
    if ck === :le
        CV._proves_le(st, fact[2], fact[3]) && return true
        CV._proves_lt(st, fact[3], fact[2]) && return false
    elseif ck === :lt
        CV._proves_lt(st, fact[2], fact[3]) && return true
        CV._proves_le(st, fact[3], fact[2]) && return false
    elseif ck === :eq
        (CV._proves_le(st, fact[2], fact[3]) && CV._proves_le(st, fact[3], fact[2])) && return true
        (CV._proves_lt(st, fact[2], fact[3]) || CV._proves_lt(st, fact[3], fact[2])) && return false
    elseif ck === :ne
        (CV._proves_lt(st, fact[2], fact[3]) || CV._proves_lt(st, fact[3], fact[2])) && return true
        (CV._proves_le(st, fact[2], fact[3]) && CV._proves_le(st, fact[3], fact[2])) && return false
    elseif ck === :checkbounds_arr
        Base.JLOptions().check_bounds == 1 && return nothing
        elT, hs, hd = fact[4], fact[5], fact[6]
        (hs == st.h_size && hd == CV._data_ver(st, elT)) || return nothing
        CV._proves_constraint(st, (:checkbounds_arr, fact[2], fact[3]), nothing, id_arg_map) && return true
    elseif ck === :checkbounds_scalar
        Base.JLOptions().check_bounds == 1 && return nothing
        hs = fact[4]
        hs == st.h_size || return nothing
        CV._proves_constraint(st, (:checkbounds_scalar, fact[2], fact[3]), nothing, id_arg_map) && return true
    end
    return nothing
end

# Prune statically decided precondition throw guards inside a trusted-root unchecked
# specialization (leaving `:ult_bounds` governed exclusively by `Expr(:boundscheck)`).
function _fold_proved_guards!(ir::IRCode, stmt_states::Dict{Int, CV.FactState},
                              stats::Union{PassStats, Nothing})
    folded = 0
    nbb = length(ir.cfg.blocks)
    use_counts = CV._compute_ssa_use_counts(ir)
    id_arg_map = Dict{Int, CV.AbstractTerm}(i => CV.ArgTerm(i) for i in 1:length(ir.argtypes))
    for bb_idx in 1:nbb
        bb = ir.cfg.blocks[bb_idx]
        isempty(bb.stmts) && continue
        idx = bb.stmts.stop
        stmt = ir.stmts.stmt[idx]
        stmt isa GotoIfNot && stmt.cond isa SSAValue || continue
        st = get(stmt_states, idx, nothing)
        st === nothing && continue
        fact = get(st.bool_exprs, stmt.cond.id, nothing)
        fact === nothing && continue
        fact[1] === :ult_bounds && continue

        known = _eval_guard_fact(st, fact, id_arg_map)
        known === nothing && continue

        if known === true && _is_simple_throw_bb(ir, stmt.dest) &&
           (stmt.dest in bb.succs) && (bb_idx + 1 in bb.succs)
            cond_id = stmt.cond.id
            ir.stmts.stmt[idx] = nothing
            CC.kill_edge!(ir, bb_idx, stmt.dest)
            use_counts[cond_id] -= 1
            if fact[1] === :checkbounds_arr && use_counts[cond_id] <= 0
                ir.stmts.stmt[cond_id] = true
            end
            folded += 1
        elseif known === false && _is_simple_throw_bb(ir, bb_idx + 1) &&
               (stmt.dest in bb.succs) && (bb_idx + 1 in bb.succs)
            ir.stmts.stmt[idx] = GotoNode(stmt.dest)
            CC.kill_edge!(ir, bb_idx, bb_idx + 1)
            folded += 1
        end
    end
    if stats !== nothing && folded > 0
        stats.folded_guards += folded
    end
    return folded
end

# SOUNDNESS: `src/codegen.cpp:6555` compiles any self-invoke (`:invoke` or `:invoke_modify`)
# to the function currently being compiled regardless of `CodeInstance` owner. Until codegen
# respects `CodeInstance` identity on self-calls, refuse unchecked handoff on self-recursion.
function _codeinfo_has_self_invoke(src::Core.CodeInfo, mi::Core.MethodInstance)
    for st in src.code
        if (Meta.isexpr(st, :invoke) || Meta.isexpr(st, :invoke_modify)) && !isempty(st.args)
            arg1 = st.args[1]
            if arg1 isa Core.CodeInstance && CC.get_ci_mi(arg1) === mi
                return true
            elseif arg1 === mi
                return true
            end
        end
    end
    return false
end

function _extract_ci_codeinfo(interp::CC.AbstractInterpreter, ci::Core.CodeInstance)
    codegen = CC.codegen_cache(interp)
    if codegen !== nothing && haskey(codegen, ci)
        return codegen[ci]
    end
    if isdefined(ci, :inferred) && ci.inferred !== nothing
        return ci.inferred isa Core.CodeInfo ? ci.inferred : Base._uncompressed_ir(ci, ci.inferred)
    end
    return nothing
end

function _handoff_dual_entries!(ir::IRCode, sv::CC.OptimizationState,
                                stmt_states::Dict{Int, CV.FactState},
                                in_progress::Set{Method},
                                stats::Union{PassStats, Nothing})
    interp = sv.inlining.interp
    world = CC.get_inference_world(interp)
    n_handoffs = 0

    for idx in 1:length(ir.stmts)
        stmt = ir.stmts.stmt[idx]
        st_call = get(stmt_states, idx, nothing)
        st_call === nothing && continue

        rc = CV._resolve_contract_call(stmt, ir, st_call, world)
        rc === nothing && continue
        mi_pub = rc.mi
        m_pub = rc.method
        cmeta = rc.meta
        ci_pub = rc.ci

        call_ret_t = CC.widenconst(ir.stmts.type[idx])
        _record_contract_edges!(sv, interp, m_pub, cmeta, rc.pred_argtypes, call_ret_t)

        isempty(cmeta.requires) && continue
        # Prevent self-handoff, mutual-recursion, and growing-type polymorphic recursion cycles
        (mi_pub === sv.linfo || m_pub in in_progress) && continue

        req_res = CV._check_callee_requires_at(st_call, cmeta, rc.pred_argtypes, rc.arg_map, idx, :unknown, 0; world=world)
        req_res.all_proved || continue

        # Compile ONLY `mi_pub` under `root_owner = UncheckedContractCacheOwner(mi_pub, cmeta, cache_owner(interp))`;
        # all callees of `mi_pub` remain under normal `cache_owner(interp)`.
        root_owner = UncheckedContractCacheOwner(mi_pub, cmeta, CC.cache_owner(interp))
        push!(in_progress, m_pub)
        ci_unchk = try
            res_unchk = CC.InferenceResult(mi_pub)
            CC.typeinf_ext(interp, res_unchk, root_owner, CC.SOURCE_MODE_ABI)
        finally
            delete!(in_progress, m_pub)
        end
        ci_unchk isa Core.CodeInstance || continue

        _is_self_invoking_ci(ci_unchk) && continue
        src_unchk = _extract_ci_codeinfo(interp, ci_unchk)
        (src_unchk !== nothing && _codeinfo_has_self_invoke(src_unchk, mi_pub)) && continue

        expected_rt = CC.widenconst(ir.stmts.type[idx])
        ci_unchk.rettype <: expected_rt || continue

        # Register the foreign-owner unchecked `CodeInstance` with the JIT immediately so
        # subsequent `NativeInterpreter` instances can invoke it even after tree discard.
        ci_unchk = CC.add_codeinsts_to_jit!(interp, ci_unchk, CC.SOURCE_MODE_ABI)

        new_args = Any[ci_unchk]
        append!(new_args, stmt.args[2:end])
        ir.stmts.stmt[idx] = Expr(:invoke, new_args...)
        push!(sv.inlining.edges, ci_unchk)

        pub_eff = CC.decode_effects(ci_pub.ipo_purity_bits)
        if CC.is_noub(pub_eff)
            ir.stmts.flag[idx] |= IR_FLAG_NOUB
        end
        n_handoffs += 1
    end

    if stats !== nothing && n_handoffs > 0
        stats.dual_entry_handoffs += n_handoffs
    end
    return n_handoffs
end

function _extract_sv_method_and_argtypes(sv::CC.OptimizationState)
    mi = sv.linfo
    m = mi.def isa Method ? mi.def::Method : nothing
    spec_params = Base.unwrap_unionall(mi.specTypes).parameters
    argtypes = length(spec_params) >= 2 ? Tuple(spec_params[2:end]) : ()
    return m, argtypes
end

# Fast pre-check so ordinary functions with no `@boundscheck` and no contracted own/callee
# methods bypass the abstract interpreter in a single linear scan.
function _ir_needs_contracts_pass(ir::IRCode, m::Union{Method, Nothing}, world::UInt)
    m !== nothing && _contract_of(m; world=world) !== nothing && return true
    for i in 1:length(ir.stmts)
        st = ir.stmts.stmt[i]
        Meta.isexpr(st, :boundscheck) && return true
        if Meta.isexpr(st, :invoke) && !isempty(st.args) && st.args[1] isa Core.CodeInstance
            mi = CC.get_ci_mi(st.args[1]::Core.CodeInstance)
            mi.def isa Method && _contract_of(mi.def::Method; world=world) !== nothing && return true
        end
    end
    return false
end

"""
    contracts_pass!(ir::IRCode, sv::CC.OptimizationState) -> IRCode

Native compiler optimization pass (`@pass "CC: CONTRACTS"` in `run_passes_ipo_safe`).
Performs proved-caller dual-`CodeInstance` handoff, `@boundscheck` folding, and
(strictly on `UncheckedContractCacheOwner` roots) precondition guard pruning.
"""
function contracts_pass!(ir::IRCode, sv::CC.OptimizationState)
    _contracts_mod_or_nothing() === nothing && return ir
    interp = sv.inlining.interp
    world = CC.get_inference_world(interp)
    m, argtypes = _extract_sv_method_and_argtypes(sv)
    _ir_needs_contracts_pass(ir, m, world) || return ir

    is_trusted_root = (_current_unchecked_root() === sv.linfo)
    if is_trusted_root && _ircode_has_self_invoke(ir, sv.linfo)
        task_local_storage()[_SELF_INVOKING_FLAG] = true
        is_trusted_root = false
    end
    fb_file = m === nothing ? :unknown : m.file
    fb_line = m === nothing ? 0 : Int(m.line)
    in_progress = _in_progress_methods()
    stats = _current_stats()

    # Clear unchecked root around any nested inference (predicate edges / handoff callees)
    tls = task_local_storage()
    prev_root = get(tls, _UNCHECKED_ROOT_KEY, nothing)
    tls[_UNCHECKED_ROOT_KEY] = nothing
    pushed_m = false
    try
        if m !== nothing
            own_cmeta = _contract_of(m; world=world)
            if own_cmeta !== nothing
                own_pred_at = own_cmeta.has_self_param ? Tuple(Base.unwrap_unionall(sv.linfo.specTypes).parameters) : argtypes
                own_ret_t = Base.Bottom
                for idx_r in 1:length(ir.stmts)
                    st_r = ir.stmts.stmt[idx_r]
                    if st_r isa ReturnNode && isdefined(st_r, :val)
                        own_ret_t = CC.tmerge(own_ret_t, CC.widenconst(CC.argextype(st_r.val, ir)))
                    end
                end
                own_ret_t === Base.Bottom && (own_ret_t = Any)
                _record_contract_edges!(sv, interp, m, own_cmeta, own_pred_at, own_ret_t)
            end
        end

        if m !== nothing && !(m in in_progress)
            push!(in_progress, m)
            pushed_m = true
        end
        analysis = CV._analyze_ircode(ir, m, argtypes, fb_file, fb_line;
                                      world=world,
                                      allow_own_requires=is_trusted_root)
        # Record invalidation edges for every contract/axiom consulted directly OR transitively
        # during analysis / recursive `verify` (including inlined callees' axioms!).
        seen_consulted = Set{Tuple{Method, Any, Tuple, Any}}()
        for entry_c in analysis.consulted_contracts
            entry_c in seen_consulted && continue
            push!(seen_consulted, entry_c)
            _record_contract_edges!(sv, interp, entry_c[1], entry_c[2], entry_c[3], entry_c[4])
        end
        n_handoffs = _handoff_dual_entries!(ir, sv, analysis.stmt_states, in_progress, stats)
        fres = _fold_proved_boundschecks_with_analysis!(ir, analysis.stmt_states, stats)
        n_guards = is_trusted_root ? _fold_proved_guards!(ir, analysis.stmt_states, stats) : 0
        if n_handoffs > 0 || fres.folded > 0 || n_guards > 0
            ir, adce2 = CC.adce_pass!(ir, sv.inlining)
            if adce2 || !isempty(ir.new_nodes) || n_guards > 0
                ir = CC.compact!(ir, true)
            end
            if n_guards > 0
                ir = CC.cfg_simplify!(ir)
            end
        end
    finally
        pushed_m && delete!(in_progress, m)
        if prev_root === nothing
            delete!(tls, _UNCHECKED_ROOT_KEY)
        else
            tls[_UNCHECKED_ROOT_KEY] = prev_root
        end
    end
    return ir
end

# ============================================================================
# 3. Thin Unchecked-Root Inspection Helpers (Standard `NativeInterpreter`)
# ============================================================================

function _specialize_unique(interp::CC.AbstractInterpreter, @nospecialize(f), @nospecialize(argtypes::Tuple))
    tt = Tuple{Core.Typeof(f), argtypes...}
    matches = CC.findall(tt, CC.method_table(interp))
    (matches === nothing || CC.length(matches) != 1) &&
        error("expected unique method match for `$(f)$(argtypes)`")
    return CC.specialize_method(matches[1])
end

function _root_owner_for(interp::CC.AbstractInterpreter, mi::Core.MethodInstance)
    cmeta = mi.def isa Method ? _contract_of(mi.def::Method; world=CC.get_inference_world(interp)) : nothing
    return UncheckedContractCacheOwner(mi, cmeta, CC.cache_owner(interp))
end

_default_contracts_interp() = CC.NativeInterpreter(; opt_params=CC.OptimizationParams(; contracts_pass=true))

"""
    code_ircode_unchecked(f, argtypes::Tuple; interp = NativeInterpreter(; opt_params=OptimizationParams(; contracts_pass=true))) -> Pair{IRCode, Any}

Compile `(f, argtypes)` as its proved-caller unchecked `CodeInstance`
(`UncheckedContractCacheOwner(mi, cmeta, cache_owner(interp))`) and return `ir => rettype`.
"""
function code_ircode_unchecked(@nospecialize(f), @nospecialize(argtypes::Tuple);
                               interp::CC.AbstractInterpreter = _default_contracts_interp())
    mi = _specialize_unique(interp, f, argtypes)
    ir, rt = with_unchecked_root(mi) do
        CC.typeinf_ircode(interp, mi, nothing)
    end
    return ir => rt
end

"""
    infer_effects_unchecked(f, argtypes::Tuple; interp = NativeInterpreter(; opt_params=OptimizationParams(; contracts_pass=true))) -> Effects

Run effect inference for `(f, argtypes)` under its proved-caller unchecked
`CodeInstance` (`UncheckedContractCacheOwner(mi, cmeta, cache_owner(interp))`).
"""
function infer_effects_unchecked(@nospecialize(f), @nospecialize(argtypes::Tuple);
                                 interp::CC.AbstractInterpreter = _default_contracts_interp())
    mi = _specialize_unique(interp, f, argtypes)
    res = CC.InferenceResult(mi)
    ci = CC.typeinf_ext(interp, res, _root_owner_for(interp, mi), CC.SOURCE_MODE_ABI)
    ci isa Core.CodeInstance || error("unchecked inference failed for `$(f)$(argtypes)`")
    return CC.decode_effects(ci.ipo_purity_bits)
end

"""
    compile_unchecked(f, argtypes::Tuple; interp = NativeInterpreter(; opt_params=OptimizationParams(; contracts_pass=true)))

Compile `(f, argtypes)` as its proved-caller unchecked `CodeInstance`
(`UncheckedContractCacheOwner(mi, cmeta, cache_owner(interp))`).
"""
function compile_unchecked(@nospecialize(f), @nospecialize(argtypes::Tuple);
                           interp::CC.AbstractInterpreter = _default_contracts_interp())
    mi = _specialize_unique(interp, f, argtypes)
    mi2 = ccall(:jl_normalize_to_compilable_mi, Any, (Any,), mi)::Core.MethodInstance
    res = CC.InferenceResult(mi2)
    ci = CC.typeinf_ext(interp, res, _root_owner_for(interp, mi2), CC.SOURCE_MODE_ABI)
    ci isa Core.CodeInstance || error("unchecked compilation failed for `$(f)$(argtypes)`")
    ci = CC.add_codeinsts_to_jit!(interp, ci, CC.SOURCE_MODE_ABI)
    src = _extract_ci_codeinfo(interp, ci)
    return (ci=ci, mi=mi2, src=src, interp=interp)
end

end # module ContractsPass
