# This file is a part of Julia. License is MIT: https://julialang.org/license

# Compiler Handoff & Verification-Guided Optimization Pass (`Compiler.ContractsPass`).
#
# Thin consumer of `Compiler.ContractsVerifier`'s single Stage 1 IRCode analyzer and
# `Base.Experimental.Contracts`'s out-of-line `@contract` / `@axiom` metadata.
#
# Architecture — same-`MethodInstance` dual-`CodeInstance` handoff (no wrapper macros!):
# 1. Public compilation (`ContractsCacheOwner`):
#    - NEVER assumes `own_meta.requires`; folds ONLY `@boundscheck`s proved by internal
#      control flow (e.g. `eachindex`, `1:length(x)`, `checkbounds(x, perm)` in body).
#    - Preserves normal Julia safety and `:noub` effects for all unproved callers.
# 2. Verified-caller handoff (`UncheckedContractCacheOwner(mi)`):
#    - When a caller statically proves a callee's `@requires`, `handoff_dual_entries!`
#      compiles the SAME `MethodInstance` under `UncheckedContractCacheOwner(mi)` with
#      `trusted_root_mi = mi`, which:
#        a) ingests `own_meta.requires` (strictly for `sv.linfo === trusted_root_mi`),
#        b) folds proved `Expr(:boundscheck, true)` -> `Expr(:boundscheck, false)`
#           (disabled under `--check-bounds=yes`),
#        c) prunes redundant precondition throw guards (e.g. `n >= 1 || throw(...)`),
#        d) taints `ci_unchk`'s `ipo_effects.noub = ALWAYS_FALSE` so inference can never
#           concrete-evaluate it on dead branches with invalid constants.
#    - Rewrites `Expr(:invoke, ci_pub, callee, args...)` -> `Expr(:invoke, ci_unchk, ...)`
#      while preserving `ci_pub`'s `IR_FLAG_NOUB` on that proved call edge.

module ContractsPass

using Base
const CC = parentmodule(@__MODULE__)
const CV = CC.ContractsVerifier

using ..Compiler: IRCode, SSAValue, GotoNode, GotoIfNot, ReturnNode, PhiNode,
                  Effects, ALWAYS_FALSE, IR_FLAG_NOUB

export ContractVerifyingInterpreter, ContractsCacheOwner, UncheckedContractCacheOwner, PassStats,
       has_contract_requires, count_boundschecks, fold_proved_boundschecks!, handoff_dual_entries!,
       code_ircode_verified, code_ircode_unchecked,
       infer_effects_verified, infer_effects_unchecked,
       compile_verified, compile_unchecked, llvm_ir_for

@inline function _contracts_mod_or_nothing()
    return isdefined(Base.Experimental, :Contracts) ? Base.Experimental.Contracts : nothing
end

# ============================================================================
# 1. Unified Out-of-Line Contract Metadata Queries
# ============================================================================

function _trusted_contract_of(m::Method; world::Union{UInt, Nothing}=nothing)
    cmod = _contracts_mod_or_nothing()
    cmod === nothing && return nothing
    cmeta = cmod.contract_of(m; world=world)
    cmeta === nothing && return nothing
    # Check-only `@law`s are NEVER assumed by codegen
    cmeta.is_law && return nothing
    # Ignore foreign `@contract`s in codegen (must share root module with `m`, unless `@axiom`)
    if !cmeta.is_axiom && Base.moduleroot(cmeta.mod) !== Base.moduleroot(m.module)
        return nothing
    end
    return cmeta
end

"""
    has_contract_requires(m::Method; world::Union{UInt, Nothing}=nothing) -> Bool

Return `true` if `m` has an out-of-line `@contract` (from its own root module) or
`@axiom` with at least one `@requires` clause eligible for dual-`CodeInstance` handoff.
"""
function has_contract_requires(m::Method; world::Union{UInt, Nothing}=nothing)
    cmeta = _trusted_contract_of(m; world=world)
    return cmeta !== nothing && !isempty(cmeta.requires)
end

# ============================================================================
# 2. `ContractVerifyingInterpreter` (Public & Unchecked-Root Cache Owners)
# ============================================================================

mutable struct PassStats
    folded_boundschecks::Int
    folded_guards::Int
    dual_entry_handoffs::Int
    skipped_check_bounds_yes::Int
end
PassStats() = PassStats(0, 0, 0, 0)

struct ContractsCacheOwner end

struct UncheckedContractCacheOwner
    root::Core.MethodInstance
    contract_hash::UInt
end
UncheckedContractCacheOwner(root::Core.MethodInstance) = UncheckedContractCacheOwner(root, UInt(0))

struct ContractVerifyingInterpreter <: CC.AbstractInterpreter
    world::UInt
    method_table::CC.CachedMethodTable{CC.InternalMethodTable}
    inf_cache::CC.InferenceCache
    codegen::IdDict{Core.CodeInstance, Core.CodeInfo}
    inf_params::CC.InferenceParams
    opt_params::CC.OptimizationParams
    owner::Any
    trusted_root_mi::Union{Core.MethodInstance, Nothing}
    stats::PassStats
    folded_with_requires::IdDict{Core.MethodInstance, Bool}
end

function ContractVerifyingInterpreter(world::UInt = Base.get_world_counter();
                                      inf_params::CC.InferenceParams = CC.InferenceParams(),
                                      opt_params::CC.OptimizationParams = CC.OptimizationParams(),
                                      codegen::IdDict{Core.CodeInstance, Core.CodeInfo} = IdDict{Core.CodeInstance, Core.CodeInfo}(),
                                      owner::Any = ContractsCacheOwner(),
                                      trusted_root_mi::Union{Core.MethodInstance, Nothing} = nothing,
                                      stats::PassStats = PassStats())
    curr_max_world = Base.get_world_counter()
    if world == typemax(UInt)
        world = curr_max_world
    end
    @assert world <= curr_max_world
    mt = CC.CachedMethodTable(CC.InternalMethodTable(world))
    return ContractVerifyingInterpreter(
        world, mt, CC.InferenceCache(), codegen,
        inf_params, opt_params, owner, trusted_root_mi, stats,
        IdDict{Core.MethodInstance, Bool}())
end

CC.InferenceParams(interp::ContractVerifyingInterpreter) = interp.inf_params
CC.OptimizationParams(interp::ContractVerifyingInterpreter) = interp.opt_params
CC.get_inference_world(interp::ContractVerifyingInterpreter) = interp.world
CC.get_inference_cache(interp::ContractVerifyingInterpreter) = interp.inf_cache
CC.cache_owner(interp::ContractVerifyingInterpreter) = interp.owner
CC.method_table(interp::ContractVerifyingInterpreter) = interp.method_table
CC.codegen_cache(interp::ContractVerifyingInterpreter) = interp.codegen
CC.may_discard_trees(::ContractVerifyingInterpreter) = false

function _is_array_checkbounds(mi::Core.MethodInstance)
    mi.def isa Method || return false
    m = mi.def::Method
    (m.name === :checkbounds && m.module === Base) || return false
    ps = Base.unwrap_unionall(mi.specTypes).parameters
    length(ps) == 4 || return false
    return ps[2] <: Type{Bool} && ps[3] <: AbstractArray && ps[4] <: AbstractArray
end

function _is_contracts_disjoint(mi::Core.MethodInstance)
    mi.def isa Method || return false
    m = mi.def::Method
    cmod = _contracts_mod_or_nothing()
    return cmod !== nothing && m.name === :disjoint && m.module === cmod
end

# Keep contracted callees with `@requires` (and array `Base.checkbounds(Bool, A, I)` /
# `Contracts.disjoint(A, B)` guards) as modular `:invoke` boundaries (unless explicitly
# `@inline` at the call site) so the Stage 1 analyzer can prove array bounds & disjointness
# facts and `handoff_dual_entries!` can rewrite proved edges to `UncheckedContractCacheOwner`.
function CC.src_inlining_policy(interp::ContractVerifyingInterpreter, mi::Core.MethodInstance,
                                @nospecialize(src), @nospecialize(info::CC.CallInfo), stmt_flag::UInt32)
    if mi.def isa Method
        if CC.hasgenerator(mi) && !CC.may_invoke_generator(mi)
            return false
        end
        if (has_contract_requires(mi.def::Method; world=interp.world) ||
            _is_array_checkbounds(mi) || _is_contracts_disjoint(mi)) && !CC.is_stmt_inline(stmt_flag)
            return false
        end
    end
    return CC.src_inlining_policy(interp, src, info, stmt_flag)
end

# ============================================================================
# 3. `@boundscheck` Folding, Guard Pruning & Dual-`CodeInstance` Handoff Passes
# ============================================================================

"""
    count_boundschecks(ir::IRCode) -> NamedTuple{(:bc_true, :bc_false, :bc_prop)}
    count_boundschecks(src::Core.CodeInfo) -> NamedTuple{(:bc_true, :bc_false, :bc_prop)}

Count `Expr(:boundscheck, true)`, `Expr(:boundscheck, false)`, and 0-arg
`Expr(:boundscheck)` statements in `ir` or `src`.
"""
function count_boundschecks(ir::IRCode)
    n_true = 0
    n_false = 0
    n_prop = 0
    for i in 1:length(ir.stmts)
        st = ir.stmts.stmt[i]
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

function count_boundschecks(src::Core.CodeInfo)
    n_true = 0
    n_false = 0
    n_prop = 0
    for st in src.code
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

function _fold_proved_boundschecks_with_analysis!(ir::IRCode, stmt_states::Dict{Int, CV.FactState},
                                                  interp::Union{ContractVerifyingInterpreter, Nothing})
    counts = count_boundschecks(ir)
    total_active = counts.bc_true + counts.bc_prop

    # SOUNDNESS INVARIANT: Under `--check-bounds=yes`, NEVER fold any bounds checks!
    if Base.JLOptions().check_bounds == 1
        if interp !== nothing && total_active > 0
            interp.stats.skipped_check_bounds_yes += total_active
        end
        return (folded=0, total=total_active)
    end

    folded = 0
    for idx in 1:length(ir.stmts)
        stmt = ir.stmts.stmt[idx]
        Meta.isexpr(stmt, :boundscheck) || continue
        is_active = isempty(stmt.args) || stmt.args[1] === true
        is_active || continue

        checks, has_unrec = CV._find_all_bounds_checks_in_region(ir, idx, stmt_states)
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

    if interp !== nothing && folded > 0
        interp.stats.folded_boundschecks += folded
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
        CV._proves_constraint(st, (:checkbounds_arr, fact[2], fact[3]), nothing, id_arg_map) && return true
    end
    return nothing
end

# Prune statically decided precondition throw guards inside a trusted-root unchecked
# specialization (e.g. `n >= 1 || throw(ArgumentError(...))` or `checkbounds(x, perm)`).
# Strictly leaves `:ult_bounds` untouched (governed exclusively by `Expr(:boundscheck)`).
function _fold_proved_guards!(ir::IRCode, stmt_states::Dict{Int, CV.FactState},
                              interp::Union{ContractVerifyingInterpreter, Nothing})
    folded = 0
    nbb = length(ir.cfg.blocks)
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
            if fact[1] === :checkbounds_arr && CV._count_ssa_uses(ir, cond_id) == 0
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
    if interp !== nothing && folded > 0
        interp.stats.folded_guards += folded
    end
    return folded
end

"""
    fold_proved_boundschecks!(ir::IRCode, m::Union{Method, Nothing}, argtypes::Tuple;
                              world::UInt = Base.get_world_counter(),
                              interp::Union{ContractVerifyingInterpreter, Nothing} = nothing,
                              allow_own_requires::Bool = false)

Run `ContractsVerifier`'s shared Stage 1 analyzer on `ir` in codegen mode and rewrite
statically proved `Expr(:boundscheck, true)` (or 0-arg `Expr(:boundscheck)`) statements
to `Expr(:boundscheck, false)`. Under `--check-bounds=yes`, folds 0 checks.
"""
function fold_proved_boundschecks!(ir::IRCode, m::Union{Method, Nothing}, @nospecialize(argtypes::Tuple);
                                   world::UInt = Base.get_world_counter(),
                                   interp::Union{ContractVerifyingInterpreter, Nothing} = nothing,
                                   allow_own_requires::Bool = false)
    if Base.JLOptions().check_bounds == 1
        counts = count_boundschecks(ir)
        total_active = counts.bc_true + counts.bc_prop
        if interp !== nothing && total_active > 0
            interp.stats.skipped_check_bounds_yes += total_active
        end
        return (folded=0, total=total_active, used_own_requires=false)
    end
    fb_file = m === nothing ? :unknown : m.file
    fb_line = m === nothing ? 0 : Int(m.line)
    res = CV._analyze_ircode(ir, m, argtypes, fb_file, fb_line;
                             world=world, for_codegen=true, allow_own_requires=allow_own_requires)
    fres = _fold_proved_boundschecks_with_analysis!(ir, res.stmt_states, interp)
    return (folded=fres.folded, total=fres.total,
            used_own_requires=(res.ingested_own_requires && fres.folded > 0))
end

# Prove every `@requires` clause of `cmeta` at the call site.
function _all_requires_proved(st_call::CV.FactState, cmeta, @nospecialize(pred_argtypes::Tuple),
                              arg_map::Dict{Int, CV.AbstractTerm}, world::UInt)
    cmod = _contracts_mod_or_nothing()
    cmod === nothing && return false
    isempty(cmeta.requires) && return false
    for cl in cmeta.requires
        pf = cmod.predicate_function(cmeta, cl)
        pf === nothing && return false
        pirs = try CV._get_ircode(pf, pred_argtypes; optimize_until="CC: COMPACT_1", world=world) catch; Any[] end
        (isempty(pirs) || !(pirs[1].first isa IRCode)) && return false
        pir = pirs[1].first::IRCode
        pres = CV._analyze_predicate_ir(pir, st_call.arg_names, cl.line, cl.expr_str; is_ensures=false)
        pres.sufficient === nothing && return false
        for cf in pres.sufficient
            CV._proves_constraint(st_call, cf, nothing, arg_map) || return false
        end
    end
    return true
end

"""
    handoff_dual_entries!(ir::IRCode, sv::CC.OptimizationState{ContractVerifyingInterpreter},
                          stmt_states::Dict{Int, CV.FactState}) -> Int

Rewrite proved `Expr(:invoke, ci_pub, f, args...)` call edges to an unchecked
`CodeInstance` (`owner = UncheckedContractCacheOwner(mi_pub)`) of the **same**
`MethodInstance` `mi_pub`, adding `ci_unchk` to `sv.inlining.edges` and preserving
the public entry's `:noub` effect flag on the rewritten instruction.
"""
function handoff_dual_entries!(ir::IRCode, sv::CC.OptimizationState{ContractVerifyingInterpreter},
                               stmt_states::Dict{Int, CV.FactState})
    _contracts_mod_or_nothing() === nothing && return 0
    interp = sv.inlining.interp
    world = CC.get_inference_world(interp)
    n_handoffs = 0

    for idx in 1:length(ir.stmts)
        stmt = ir.stmts.stmt[idx]
        Meta.isexpr(stmt, :invoke) && length(stmt.args) >= 2 && stmt.args[1] isa Core.CodeInstance || continue
        ci_pub = stmt.args[1]::Core.CodeInstance
        mi_pub = CC.get_ci_mi(ci_pub)
        mi_pub === sv.linfo && continue
        mi_pub.def isa Method || continue
        m_pub = mi_pub.def::Method
        cmeta = _trusted_contract_of(m_pub; world=world)
        (cmeta !== nothing && !isempty(cmeta.requires)) || continue

        st_call = get(stmt_states, idx, nothing)
        st_call === nothing && continue

        spec_params = Base.unwrap_unionall(mi_pub.specTypes).parameters
        callee_argtypes = Tuple(spec_params[2:end])
        cargs = stmt.args[3:end]
        arg_map = Dict{Int, CV.AbstractTerm}()

        if cmeta.has_self_param
            pred_argtypes = Tuple(spec_params[1:end])
            st_self = CV._val_to_term(stmt.args[2])
            st_self !== nothing && (arg_map[2] = CV._canon(st_call, st_self))
            for (ai, av) in enumerate(cargs)
                at = CV._val_to_term(av)
                at !== nothing && (arg_map[ai + 2] = CV._canon(st_call, at))
            end
        else
            pred_argtypes = callee_argtypes
            for (ai, av) in enumerate(cargs)
                at = CV._val_to_term(av)
                at !== nothing && (arg_map[ai + 1] = CV._canon(st_call, at))
            end
        end

        _all_requires_proved(st_call, cmeta, pred_argtypes, arg_map, world) || continue

        # Compile the SAME `mi_pub` under `UncheckedContractCacheOwner(mi_pub, hash(cmeta))`
        # so relaxing a `@contract` in place never reuses stale unchecked code.
        unchk_interp = ContractVerifyingInterpreter(
            world;
            inf_params = interp.inf_params,
            opt_params = interp.opt_params,
            codegen = interp.codegen,
            owner = UncheckedContractCacheOwner(mi_pub, hash(cmeta)),
            trusted_root_mi = mi_pub,
            stats = interp.stats)
        ci_unchk = CC.typeinf_ext(unchk_interp, mi_pub, CC.SOURCE_MODE_ABI)
        ci_unchk isa Core.CodeInstance || continue

        # Verify return type compatibility with caller's inferred SSA type
        expected_rt = CC.widenconst(ir.stmts.type[idx])
        ci_unchk.rettype <: expected_rt || continue

        new_args = Any[ci_unchk]
        append!(new_args, stmt.args[2:end])
        ir.stmts.stmt[idx] = Expr(:invoke, new_args...)
        # Original `ci_pub` edge stays in `sv.inlining.edges`; add `ci_unchk` as well.
        push!(sv.inlining.edges, ci_unchk)

        # Preserve public entry's `:noub` flag on this proved call edge so the
        # unchecked `CodeInstance`'s `!noub` never leaks upward into the caller!
        pub_eff = CC.decode_effects(ci_pub.ipo_purity_bits)
        if CC.is_noub(pub_eff)
            ir.stmts.flag[idx] |= IR_FLAG_NOUB
        end
        n_handoffs += 1
    end

    if n_handoffs > 0
        interp.stats.dual_entry_handoffs += n_handoffs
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

# Hook into Compiler's IR optimization pipeline for `ContractVerifyingInterpreter`
function CC.run_passes_ipo_safe(
    ci::Core.CodeInfo,
    sv::CC.OptimizationState{ContractVerifyingInterpreter},
    optimize_until::Union{Nothing, Int, String} = nothing)

    if optimize_until !== nothing
        return @invoke CC.run_passes_ipo_safe(ci::Core.CodeInfo, sv::CC.OptimizationState, optimize_until::Union{Nothing, Int, String})
    end

    ir = CC.convert_to_ircode!(ci, sv)
    ir = CC.slot2reg(ir, ci, sv)
    ir = CC.compact!(ir)
    ir = CC.ssa_inlining_pass!(ir, sv.inlining, ci.propagate_inbounds)
    ir = CC.compact!(ir)
    ir = CC.sroa_pass!(ir, sv.inlining)
    ir = CC.reformulate_globals_pass!(ir, sv)
    ir, made_changes = CC.adce_pass!(ir, sv.inlining)
    if made_changes || !isempty(ir.new_nodes)
        ir = CC.compact!(ir, true)
    end

    # Contracts optimization passes on clean compacted IR
    if _contracts_mod_or_nothing() !== nothing
        interp = sv.inlining.interp
        world = CC.get_inference_world(interp)
        m, argtypes = _extract_sv_method_and_argtypes(sv)
        fb_file = m === nothing ? :unknown : m.file
        fb_line = m === nothing ? 0 : Int(m.line)
        is_trusted_root = (interp.trusted_root_mi !== nothing && sv.linfo === interp.trusted_root_mi)

        analysis = CV._analyze_ircode(ir, m, argtypes, fb_file, fb_line;
                                      world=world, for_codegen=true,
                                      allow_own_requires=is_trusted_root)
        n_handoffs = handoff_dual_entries!(ir, sv, analysis.stmt_states)
        fres = _fold_proved_boundschecks_with_analysis!(ir, analysis.stmt_states, interp)
        n_guards = is_trusted_root ? _fold_proved_guards!(ir, analysis.stmt_states, interp) : 0

        if analysis.ingested_own_requires && (fres.folded > 0 || n_guards > 0)
            interp.folded_with_requires[sv.linfo] = true
        end

        if n_handoffs > 0 || fres.folded > 0 || n_guards > 0
            ir, adce2 = CC.adce_pass!(ir, sv.inlining)
            if adce2 || !isempty(ir.new_nodes) || n_guards > 0
                ir = CC.compact!(ir, true)
            end
            if n_guards > 0
                ir = CC.cfg_simplify!(ir)
            end
        end
    end

    if CC.is_asserts()
        CC.verify_ir(ir, true, false, CC.optimizer_lattice(sv.inlining.interp), sv.linfo)
        CC.verify_linetable(ir.debuginfo, length(ir.stmts))
    end
    return ir
end

function CC.optimize(interp::ContractVerifyingInterpreter,
                     opt::CC.OptimizationState{ContractVerifyingInterpreter},
                     caller::CC.InferenceResult)
    ir = CC.run_passes_ipo_safe(opt.src, opt)
    CC.ipo_dataflow_analysis!(interp, opt, ir, caller)

    # Enforce `:noub` soundness invariant:
    # Any unchecked-root `CodeInstance` (or method folded under unchecked `@requires`)
    # MUST NOT be marked `:noub`, preventing inference from concrete-evaluating it
    # unsafely on dead branches with invalid constants.
    must_taint_noub = (interp.trusted_root_mi !== nothing && opt.linfo === interp.trusted_root_mi) ||
                      get(interp.folded_with_requires, opt.linfo, false)
    if must_taint_noub
        caller.ipo_effects = Effects(caller.ipo_effects; noub = ALWAYS_FALSE)
    end

    CC.finishopt!(interp, opt, ir)
    return nothing
end

# ============================================================================
# 4. Reflection, Verified Native Compilation & LLVM IR Inspection Helpers
# ============================================================================

function _specialize_unique(interp::CC.AbstractInterpreter, @nospecialize(f), @nospecialize(argtypes::Tuple))
    tt = Tuple{Core.Typeof(f), argtypes...}
    matches = CC.findall(tt, CC.method_table(interp))
    (matches === nothing || CC.length(matches) != 1) &&
        error("expected unique method match for `$(f)$(argtypes)`")
    return CC.specialize_method(matches[1])
end

function _unchecked_interp_for(@nospecialize(f), @nospecialize(argtypes::Tuple);
                               world::UInt = Base.get_world_counter())
    base_interp = ContractVerifyingInterpreter(world)
    mi = _specialize_unique(base_interp, f, argtypes)
    cmeta = mi.def isa Method ? _trusted_contract_of(mi.def::Method; world=world) : nothing
    chash = cmeta === nothing ? UInt(0) : hash(cmeta)
    unchk_interp = ContractVerifyingInterpreter(
        world;
        owner = UncheckedContractCacheOwner(mi, chash),
        trusted_root_mi = mi)
    return unchk_interp, mi
end

"""
    code_ircode_verified(f, argtypes::Tuple; interp = ContractVerifyingInterpreter()) -> Pair{IRCode, Any}

Compile `(f, argtypes)` with `interp` (public safe entry) and return `ir => rettype`.
"""
function code_ircode_verified(@nospecialize(f), @nospecialize(argtypes::Tuple);
                              interp::CC.AbstractInterpreter = ContractVerifyingInterpreter())
    mi = _specialize_unique(interp, f, argtypes)
    ir, rt = CC.typeinf_ircode(interp, mi, nothing)
    return ir => rt
end

"""
    code_ircode_unchecked(f, argtypes::Tuple) -> Pair{IRCode, Any}

Compile `(f, argtypes)` as its proved-caller unchecked `CodeInstance`
(`UncheckedContractCacheOwner(mi)`) and return `ir => rettype`.
"""
function code_ircode_unchecked(@nospecialize(f), @nospecialize(argtypes::Tuple))
    interp, mi = _unchecked_interp_for(f, argtypes)
    ir, rt = CC.typeinf_ircode(interp, mi, nothing)
    return ir => rt
end

"""
    infer_effects_verified(f, argtypes::Tuple; interp = ContractVerifyingInterpreter()) -> Effects

Run effect inference for `(f, argtypes)` under `interp` (public safe entry).
"""
function infer_effects_verified(@nospecialize(f), @nospecialize(argtypes::Tuple);
                                interp::CC.AbstractInterpreter = ContractVerifyingInterpreter())
    tt = Tuple{Core.Typeof(f), argtypes...}
    return CC._infer_effects(interp, tt, true)
end

"""
    infer_effects_unchecked(f, argtypes::Tuple) -> Effects

Run effect inference for `(f, argtypes)` under its proved-caller unchecked
`CodeInstance` (`UncheckedContractCacheOwner(mi)`).
"""
function infer_effects_unchecked(@nospecialize(f), @nospecialize(argtypes::Tuple))
    interp, _ = _unchecked_interp_for(f, argtypes)
    tt = Tuple{Core.Typeof(f), argtypes...}
    return CC._infer_effects(interp, tt, true)
end

"""
    compile_verified(f, argtypes::Tuple; interp = ContractVerifyingInterpreter())

Compile `(f, argtypes)` to a JIT-executable `CodeInstance` under `interp`
(`SOURCE_MODE_ABI`). The returned `(ci, mi, src, interp)` supports both direct
native execution via `invoke(f, ci, args...)` and LLVM IR inspection via
`llvm_ir_for(mi, src)`.
"""
function compile_verified(@nospecialize(f), @nospecialize(argtypes::Tuple);
                          interp::CC.AbstractInterpreter = ContractVerifyingInterpreter())
    mi = _specialize_unique(interp, f, argtypes)
    ci = CC.typeinf_ext_toplevel(interp, mi, CC.SOURCE_MODE_ABI)
    ci isa Core.CodeInstance || error("compilation failed for `$(f)$(argtypes)`")
    codegen = CC.codegen_cache(interp)
    src = (codegen !== nothing && haskey(codegen, ci)) ? codegen[ci] :
          (isdefined(ci, :inferred) && ci.inferred !== nothing ?
              (ci.inferred isa Core.CodeInfo ? ci.inferred : Base._uncompressed_ir(ci, ci.inferred)) :
              nothing)
    return (ci=ci, mi=mi, src=src, interp=interp)
end

"""
    compile_unchecked(f, argtypes::Tuple)

Compile `(f, argtypes)` as its proved-caller unchecked `CodeInstance`
(`UncheckedContractCacheOwner(mi)`).
"""
function compile_unchecked(@nospecialize(f), @nospecialize(argtypes::Tuple))
    interp, _ = _unchecked_interp_for(f, argtypes)
    return compile_verified(f, argtypes; interp=interp)
end

struct _LLVMFDump
    tsm::Ptr{Cvoid}
    f::Ptr{Cvoid}
    pass_output::Cstring
end

"""
    llvm_ir_for(mi::Core.MethodInstance, src::Core.CodeInfo;
                optimize::Bool = true, debuginfo::Symbol = :none) -> String

Lower `(mi, src)` through Julia's LLVM codegen pipeline and return the emitted
LLVM IR string. Works for `CodeInfo` produced by either `NativeInterpreter` or
`ContractVerifyingInterpreter`.
"""
function llvm_ir_for(mi::Core.MethodInstance, src::Core.CodeInfo;
                     optimize::Bool = true, debuginfo::Symbol = :none)
    params = Base.CodegenParams(debug_info_kind=Cint(0), debug_info_level=Cint(0),
                                safepoint_on_entry=false, gcstack_arg=false)
    llvmf_dump = Ref{_LLVMFDump}()
    @ccall jl_get_llvmf_defn(llvmf_dump::Ptr{_LLVMFDump}, mi::Any, src::Any,
                             false::Bool, optimize::Bool, ""::Cstring,
                             params::Base.CodegenParams)::Cvoid
    llvmf_dump[].f == C_NULL && error("could not compile LLVM IR for $mi")
    return @ccall jl_dump_function_ir(llvmf_dump::Ptr{_LLVMFDump}, true::Bool,
                                      false::Bool, debuginfo::Ptr{UInt8})::Ref{String}
end

end # module ContractsPass
