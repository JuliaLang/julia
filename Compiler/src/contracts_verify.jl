# This file is a part of Julia. License is MIT: https://julialang.org/license

# Static `IRCode` → SMT-LIB2 (`AUFLIA` with exact modular two's-complement wraparound)
# Contract Verifier & `@inbounds` Auditor backed by Z3.
# Included inside `module ContractsVerifier` under `Compiler` (alongside `TrimVerifier`).
# NOTE: During bootstrap this file is loaded during `Compiler.load_irshow!()` BEFORE
# `Base.Experimental.Contracts` is defined, so `Base.Experimental.Contracts` is
# resolved dynamically via `_contracts_mod()` inside functions rather than at top-level.

using Base
using ..Compiler: IRCode, CFG, BasicBlock, SSAValue, Argument, PhiNode, PiNode,
                  GotoNode, GotoIfNot, ReturnNode, EnterNode, QuoteNode,
                  Effects, ALWAYS_TRUE, ALWAYS_FALSE,
                  IR_FLAG_INBOUNDS, IR_FLAG_EFFECT_FREE, IR_FLAG_NOTHROW,
                  has_flag, block_for_inst, argextype, singleton_type, widenconst,
                  get_ci_mi, decode_effects, construct_domtree, dominates,
                  NativeInterpreter, typeinf_ircode, userefs
using ..IRShow: buildLineInfoNode

@inline _contracts_mod() = Base.Experimental.Contracts

function _contract_of(m::Method; world::UInt=Base.get_world_counter())
    isdefined(Base.Experimental, :Contracts) || return nothing
    return _contracts_mod().contract_of(m; world=world)
end

function _callable_name(@nospecialize(f))
    f isa Function && return nameof(f)
    f isa Type && return nameof(f)
    return nameof(typeof(f))
end

function _get_ircode(@nospecialize(f), @nospecialize(argtypes::Tuple);
                     optimize_until::Union{Int, String, Nothing}=nothing,
                     world::UInt=Base.get_world_counter())
    return Base.code_ircode(f, argtypes; interp=NativeInterpreter(world), optimize_until=optimize_until)
end

function _get_ircode_for_mi(mi::Core.MethodInstance;
                            optimize_until::Union{Int, String, Nothing}=nothing,
                            world::UInt=Base.get_world_counter())
    interp = NativeInterpreter(world)
    res = typeinf_ircode(interp, mi, optimize_until)
    res === nothing && return nothing
    return res # Pair{IRCode, Any}
end

function _get_effects(@nospecialize(f), @nospecialize(argtypes::Tuple);
                      world::UInt=Base.get_world_counter())
    return Base.infer_effects(f, argtypes; interp=NativeInterpreter(world))
end

# ============================================================================
# 1. Public Report Types & Verification Context
# ============================================================================

struct VerificationObligation
    kind::Symbol              # :boundscheck | :inbounds_call | :callee_requires | :ensures | :modifies | :inference | :rcjulia
    status::Symbol            # :proved | :needs_precondition | :failed | :skipped | :trusted
    stmt_idx::Int
    file::Symbol
    line::Int
    need_desc::String
    suggestion::String
    provenance::Vector{String}
end

struct VerificationReport
    func_name::Symbol
    method::Union{Method, Nothing}
    argtypes::Tuple
    obligations::Vector{VerificationObligation}
    warnings::Vector{String}
    rcjulia_ok::Bool
end

struct VerifyContext
    world::UInt
    verify_stack::Set{Tuple{Method, Tuple}}
    memo::Dict{Tuple{Method, Tuple}, VerificationReport}
    hit_cycle::Base.RefValue{Bool}
    z3_path::String
    timeout_ms::Int
end

function VerifyContext(; world::UInt=Base.get_world_counter(),
                         z3_path::String=_find_z3(),
                         timeout_ms::Int=2000)
    return VerifyContext(world, Set{Tuple{Method, Tuple}}(),
                         Dict{Tuple{Method, Tuple}, VerificationReport}(),
                         Ref(false), z3_path, timeout_ms)
end

function Base.show(io::IO, r::VerificationReport)
    n_proved = count(o -> o.status === :proved, r.obligations)
    n_needs  = count(o -> o.status === :needs_precondition, r.obligations)
    n_failed = count(o -> o.status === :failed, r.obligations)
    n_skip   = count(o -> o.status === :skipped, r.obligations)
    n_trust  = count(o -> o.status === :trusted, r.obligations)
    trust_str = n_trust > 0 ? ", $n_trust trusted" : ""
    println(io, "VerificationReport for ", r.func_name, r.argtypes,
            " — ", length(r.obligations), " obligation(s): ",
            n_proved, " proved, ", n_needs, " needs precondition, ",
            n_failed, " failed, ", n_skip, " skipped", trust_str)
    for o in r.obligations
        tag, color = o.status === :proved             ? ("PROVED", :green) :
                     o.status === :needs_precondition ? ("NEEDS ", :yellow) :
                     o.status === :skipped            ? ("SKIP  ", :cyan) :
                     o.status === :trusted            ? ("TRUST ", :magenta) :
                                                        ("FAILED", :red)
        print(io, "  ")
        printstyled(io, tag; bold=true, color=color)
        println(io, "  ", o.file, ":", o.line, "  (", o.kind, " %", o.stmt_idx, ")  needs ", o.need_desc)
        if !isempty(o.suggestion)
            printstyled(io, "          suggest: "; color=:yellow)
            println(io, o.suggestion)
        end
        for p in o.provenance
            println(io, "          ", p)
        end
    end
    for w in r.warnings
        printstyled(io, "  NOTE    "; color=:light_black)
        println(io, w)
    end
end

# ============================================================================
# 2. Z3 SMT-LIB2 Subprocess Backend (One Persistent Session per Function)
# ============================================================================

function _find_z3()
    env_p = get(ENV, "JULIA_Z3_PATH", "")
    if !isempty(env_p) && isfile(env_p)
        return env_p
    end
    w = Sys.which("z3")
    w !== nothing && return w
    for candidate in ("/opt/homebrew/bin/z3", "/usr/local/bin/z3", "/usr/bin/z3")
        isfile(candidate) && return candidate
    end
    error("Z3 SMT solver not found; install `z3` or set `ENV[\"JULIA_Z3_PATH\"]`")
end

mutable struct Z3Session
    proc::Base.Process
    closed::Bool
end

const _Z3_PRELUDE = """
(set-option :produce-models true)
(define-fun wrap64 ((x Int)) Int (- (mod (+ x 9223372036854775808) 18446744073709551616) 9223372036854775808))
(define-fun wrap32 ((x Int)) Int (- (mod (+ x 2147483648) 4294967296) 2147483648))
(define-fun wrap16 ((x Int)) Int (- (mod (+ x 32768) 65536) 32768))
(define-fun wrap8  ((x Int)) Int (- (mod (+ x 128) 256) 128))
(define-fun u64 ((x Int)) Int (ite (>= x 0) x (+ x 18446744073709551616)))
(define-fun u32 ((x Int)) Int (ite (>= x 0) x (+ x 4294967296)))
(define-fun u16 ((x Int)) Int (ite (>= x 0) x (+ x 65536)))
(define-fun u8  ((x Int)) Int (ite (>= x 0) x (+ x 256)))
(define-fun sdiv_t ((a Int) (b Int)) Int (ite (>= a 0) (ite (>= b 0) (div a b) (- (div a (- b)))) (ite (>= b 0) (- (div (- a) b)) (div (- a) (- b)))))
(declare-fun mem_len (Int) Int)
(declare-fun mem_ptr (Int) Int)
(declare-fun bvand_u (Int Int) Int)
(declare-fun bvor_u (Int Int) Int)
(declare-fun bvxor_u (Int Int) Int)
(declare-fun bvshl_u (Int Int) Int)
(declare-fun bvlshr_u_64 (Int Int) Int)
(declare-fun bvlshr_u_32 (Int Int) Int)
(declare-fun bvlshr_u_16 (Int Int) Int)
(declare-fun bvlshr_u_8  (Int Int) Int)
(declare-fun bvashr_u (Int Int) Int)
"""

function Z3Session(z3_path::String, timeout_ms::Int)
    proc = open(`$z3_path -smt2 -in`, "r+")
    s = Z3Session(proc, false)
    write(s.proc, _Z3_PRELUDE)
    z3_send!(s, "(set-option :timeout $timeout_ms)")
    return s
end

function z3_send!(s::Z3Session, cmd::AbstractString)
    write(s.proc, cmd)
    write(s.proc, '\n')
    return nothing
end

function Base.close(s::Z3Session)
    s.closed && return nothing
    s.closed = true
    try
        write(s.proc, "(exit)\n")
        flush(s.proc)
    catch
    end
    try
        close(s.proc)
    catch
    end
    return nothing
end

function _z3_read_sexp(io::IO)
    buf = IOBuffer()
    depth = 0
    started = false
    while !eof(io)
        line = readline(io)
        sline = strip(line)
        isempty(sline) && !started && continue
        if !started && !startswith(sline, "(")
            return sline
        end
        started = true
        write(buf, line)
        write(buf, ' ')
        for c in line
            if c == '('
                depth += 1
            elseif c == ')'
                depth -= 1
            end
        end
        depth <= 0 && break
    end
    return strip(String(take!(buf)))
end

function _parse_z3_int(tok::AbstractString)
    s = strip(tok)
    if startswith(s, "(- ") && endswith(s, ")")
        inner = strip(s[4:end-1])
        v = tryparse(Int128, inner)
        v !== nothing && return -v
    end
    v = tryparse(Int128, s)
    return v !== nothing ? v : s
end

function _z3_parse_get_value(sexp::AbstractString)
    out = Vector{Tuple{String, String}}()
    s = strip(sexp)
    (startswith(s, "(") && endswith(s, ")")) || return out
    inner = strip(s[2:end-1])
    i = firstindex(inner)
    last_i = lastindex(inner)
    while i <= last_i
        while i <= last_i && isspace(inner[i])
            i = nextind(inner, i)
        end
        i > last_i && break
        inner[i] != '(' && break
        depth = 0
        start_p = i
        while i <= last_i
            c = inner[i]
            if c == '('
                depth += 1
            elseif c == ')'
                depth -= 1
                if depth == 0
                    pair_str = strip(inner[nextind(inner, start_p):prevind(inner, i)])
                    pi = firstindex(pair_str)
                    if pair_str[pi] == '('
                        pd = 0
                        while pi <= lastindex(pair_str)
                            if pair_str[pi] == '('
                                pd += 1
                            elseif pair_str[pi] == ')'
                                pd -= 1
                                pd == 0 && break
                            end
                            pi = nextind(pair_str, pi)
                        end
                        expr_part = strip(pair_str[1:pi])
                        val_part = strip(pair_str[nextind(pair_str, pi):end])
                    else
                        sp = findfirst(isspace, pair_str)
                        if sp !== nothing
                            expr_part = strip(pair_str[1:prevind(pair_str, sp)])
                            val_part = strip(pair_str[nextind(pair_str, sp):end])
                        else
                            expr_part = pair_str
                            val_part = ""
                        end
                    end
                    push!(out, (expr_part, val_part))
                    i = nextind(inner, i)
                    break
                end
            end
            i = nextind(inner, i)
        end
    end
    return out
end

function z3_check_sat!(s::Z3Session, query::AbstractString;
                       model_exprs::Vector{Tuple{String, String, Int}}=Tuple{String, String, Int}[])
    z3_send!(s, "(push 1)")
    z3_send!(s, "(assert $query)")
    z3_send!(s, "(check-sat)")
    flush(s.proc)
    res_line = _z3_read_sexp(s.proc)
    while startswith(res_line, "(error")
        res_line = _z3_read_sexp(s.proc)
    end
    status = res_line == "unsat" ? :unsat :
             res_line == "sat"   ? :sat : :unknown
    model = Dict{String, Any}()
    if status === :sat && !isempty(model_exprs)
        expr_list = join((e[2] for e in model_exprs), " ")
        z3_send!(s, "(get-value ($expr_list))")
        flush(s.proc)
        val_sexp = _z3_read_sexp(s.proc)
        if !startswith(val_sexp, "(error")
            pairs = _z3_parse_get_value(val_sexp)
            for (idx, (_, raw_val)) in enumerate(pairs)
                idx > length(model_exprs) && break
                lbl, _, bits = model_exprs[idx]
                model[lbl] = bits > 0 ? _parse_z3_int(raw_val) : raw_val
            end
        end
    end
    z3_send!(s, "(pop 1)")
    return status, model
end

# ============================================================================
# 3. Helper Utilities & RCJulia Per-Specialization Conformance Checker
# ============================================================================

function _stmt_location(ir::IRCode, idx::Int)
    try
        nodes = buildLineInfoNode(ir.debuginfo, ir.linetable, idx)
        if !isempty(nodes)
            ln = nodes[end]
            return (ln.file, Int(ln.line))
        end
    catch
    end
    try
        li = ir.debuginfo
        if isdefined(li, :def) && li.def isa Method
            return (li.def.file, Int(li.def.line))
        end
    catch
    end
    return (:unknown, 0)
end

function _resolve_callee(st, ir::IRCode)
    if Meta.isexpr(st, :call) && !isempty(st.args)
        f = st.args[1]
        st_f = try singleton_type(argextype(f, ir)) catch; nothing end
        st_f !== nothing && return st_f
        f isa GlobalRef && return isdefined(f.mod, f.name) ? getfield(f.mod, f.name) : nothing
        return f
    elseif Meta.isexpr(st, :invoke) && length(st.args) >= 2
        f = st.args[2]
        st_f = try singleton_type(argextype(f, ir)) catch; nothing end
        st_f !== nothing && return st_f
        f isa GlobalRef && return isdefined(f.mod, f.name) ? getfield(f.mod, f.name) : nothing
        return f
    end
    return nothing
end

function _call_args(st)
    if Meta.isexpr(st, :call) && length(st.args) >= 2
        return @view st.args[2:end]
    elseif Meta.isexpr(st, :invoke) && length(st.args) >= 3
        return @view st.args[3:end]
    end
    return Any[]
end

function _invoke_mi(st)
    Meta.isexpr(st, :invoke) && !isempty(st.args) || return nothing
    target = st.args[1]
    target isa Core.MethodInstance && return target
    target isa Core.CodeInstance && return get_ci_mi(target)
    return nothing
end

function _is_finite_quantifier_container(ir::IRCode, val)
    t = try widenconst(argextype(val, ir)) catch; Any end
    return t <: Array || t <: GenericMemory || t <: UnitRange
end

function _is_recognized_terminating_quantifier(st, ir::IRCode, @nospecialize(callee))
    args = _call_args(st)
    if callee === Base.checkbounds
        return length(args) >= 3 &&
               _is_finite_quantifier_container(ir, args[2]) &&
               (_is_finite_quantifier_container(ir, args[3]) ||
                (try widenconst(argextype(args[3], ir)) catch; Any end) <: Integer)
    elseif callee === Base.all || callee === Base.any
        if length(args) == 1
            return _is_finite_quantifier_container(ir, args[1])
        elseif length(args) == 2 && _is_finite_quantifier_container(ir, args[2])
            f_arg = try singleton_type(argextype(args[1], ir)) catch; nothing end
            f_arg === nothing && return false
            elT = try eltype(widenconst(argextype(args[2], ir))) catch; Any end
            elT === Any && return false
            peff = try _get_effects(f_arg, (elT,)) catch; return false end
            return peff.terminates
        end
    end
    return false
end

"""
    check_rcjulia(f, argtypes::Tuple) -> NamedTuple{(:ok, :reasons), Tuple{Bool, Vector{String}}}

Check whether the specialization `(f, argtypes)` conforms to the RCJulia static
specification subset (read-only, terminating, no task state, no runtime calls,
no `@ccall`/`foreigncall`). Recognizes finite-container `Base.checkbounds(Bool, A, I)`
and `Base.all`/`Base.any` over concrete `Array`/`Memory` containers with terminating
element predicates as terminating primitives.
"""
function check_rcjulia(@nospecialize(f), @nospecialize(argtypes::Tuple);
                       world::UInt=Base.get_world_counter())
    reasons = String[]
    eff = try
        _get_effects(f, argtypes; world=world)
    catch
        return (ok=false, reasons=["effect inference failed for specialization"])
    end
    if eff.effect_free !== ALWAYS_TRUE
        push!(reasons, "not provably effect-free (effect_free=$(eff.effect_free))")
    end
    if !eff.notaskstate
        push!(reasons, "depends on task state")
    end
    if !eff.nortcall
        push!(reasons, "contains runtime calls")
    end
    irs = try
        _get_ircode(f, argtypes; optimize_until="CC: COMPACT_1", world=world)
    catch
        Any[]
    end
    only_recognized_terminating = false
    if !isempty(irs) && irs[1].first isa IRCode
        ir = irs[1].first::IRCode
        has_foreign = false
        loops, irred, has_catch, _ = _analyze_cfg(ir)
        has_unrecognized_call = !isempty(loops) || !isempty(irred) || has_catch
        has_recognized_quant = false
        for i in 1:length(ir.stmts)
            st = ir.stmts.stmt[i]
            if Meta.isexpr(st, :foreigncall) || Meta.isexpr(st, :cfunction)
                has_foreign = true
                push!(reasons, "contains foreigncall/cfunction at %$i")
                break
            end
            callee = _resolve_callee(st, ir)
            if (Meta.isexpr(st, :call) || Meta.isexpr(st, :invoke)) &&
               _is_recognized_terminating_quantifier(st, ir, callee)
                has_recognized_quant = true
            elseif Meta.isexpr(st, :invoke)
                if !isempty(st.args) && st.args[1] isa Core.CodeInstance
                    ieff = decode_effects((st.args[1]::Core.CodeInstance).ipo_purity_bits)
                    ieff.terminates || (has_unrecognized_call = true)
                else
                    has_unrecognized_call = true
                end
            elseif Meta.isexpr(st, :call) && !(callee isa Core.Builtin || callee isa Core.IntrinsicFunction ||
                    callee === Base.mightalias || callee === Base.length || callee === Base.isempty ||
                    callee === Base.:(<=) || callee === Base.:(<) || callee === Base.:(>=) ||
                    callee === Base.:(>) || callee === Base.:(==) || callee === Base.:(!=) ||
                    callee === Base.:(!) || callee === Base.:(+) || callee === Base.:(-))
                has_unrecognized_call = true
            end
        end
        if !has_foreign && has_recognized_quant && !has_unrecognized_call
            only_recognized_terminating = true
        end
    end
    if !eff.terminates && !only_recognized_terminating
        push!(reasons, "not provably terminating")
    end
    return (ok=isempty(reasons), reasons=reasons)
end

# ============================================================================
# 4. CFG Natural Loop, Topological Order, Irreducible & `@boundscheck` Analysis
# ============================================================================

struct NaturalLoop
    header::Int
    blocks::Set{Int}
    entry_preds::Vector{Int}
    back_preds::Vector{Int}
end

function _analyze_cfg(ir::IRCode)
    cfg = ir.cfg
    nbb = length(cfg.blocks)
    dom = construct_domtree(cfg)

    # Detect try/catch (`EnterNode` or virtual catch predecessor `0` on any block after entry block 1)
    has_catch = false
    for bb_idx in 1:nbb
        bb = cfg.blocks[bb_idx]
        if bb_idx > 1 && any(p -> p <= 0, bb.preds)
            has_catch = true
        end
        for idx in bb.stmts
            if ir.stmts.stmt[idx] isa EnterNode
                has_catch = true
            end
        end
    end

    # Identify all back-edges `(u => v)` where `dominates(dom, v, u)`
    back_edges = Set{Tuple{Int, Int}}()
    header_backs = Dict{Int, Vector{Int}}()
    for u in 1:nbb
        for v in cfg.blocks[u].succs
            if v >= 1 && dominates(dom, v, u)
                push!(back_edges, (u, v))
                push!(get!(header_backs, v, Int[]), u)
            end
        end
    end

    loops = NaturalLoop[]
    for (h, backs) in header_backs
        body = Set{Int}((h,))
        work = copy(backs)
        while !isempty(work)
            b = pop!(work)
            if !(b in body)
                push!(body, b)
                for p in cfg.blocks[b].preds
                    p <= 0 && continue
                    p in body || push!(work, p)
                end
            end
        end
        entries = Int[p for p in cfg.blocks[h].preds if p >= 1 && !(p in body)]
        push!(loops, NaturalLoop(h, body, entries, backs))
    end
    sort!(loops; by = l -> length(l.blocks))

    # Detect irreducible cycles via iterative 3-color DFS from block 1
    color = zeros(Int8, nbb)
    irred = Set{Int}()
    stack = Tuple{Int, Int}[(1, 1)]
    color[1] = 1
    while !isempty(stack)
        u, si = stack[end]
        succs = cfg.blocks[u].succs
        if si <= length(succs)
            stack[end] = (u, si + 1)
            v = succs[si]
            v <= 0 && continue
            if color[v] == 0
                color[v] = 1
                push!(stack, (v, 1))
            elseif color[v] == 1 && !dominates(dom, v, u)
                push!(irred, v)
                for k in length(stack):-1:1
                    b = stack[k][1]
                    push!(irred, b)
                    b == v && break
                end
            end
        else
            color[u] = 2
            pop!(stack)
        end
    end

    return loops, irred, has_catch, back_edges
end

# Topological order of `allowed_blocks` on the DAG (CFG with `back_edges` removed)
function _topo_sort_blocks(cfg::CFG, allowed::Set{Int}, back_edges::Set{Tuple{Int, Int}}, start_bb::Int)
    indeg = Dict{Int, Int}()
    for b in allowed
        indeg[b] = 0
    end
    for b in allowed
        for s in cfg.blocks[b].succs
            s in allowed || continue
            (b, s) in back_edges && continue
            indeg[s] += 1
        end
    end
    # Kahn's algorithm preferring `start_bb` first, then ascending block index
    ready = Int[]
    if haskey(indeg, start_bb) && indeg[start_bb] == 0
        push!(ready, start_bb)
    end
    for b in sort!(collect(allowed))
        b == start_bb && continue
        indeg[b] == 0 && push!(ready, b)
    end
    order = Int[]
    while !isempty(ready)
        u = popfirst!(ready)
        push!(order, u)
        for s in cfg.blocks[u].succs
            s in allowed || continue
            (u, s) in back_edges && continue
            indeg[s] -= 1
            if indeg[s] == 0
                push!(ready, s)
            end
        end
    end
    return order, length(order) == length(allowed)
end

struct BoundscheckSite
    stmt_idx::Int
    bb::Int
    merge_bb::Int
    region_blocks::Set{Int}
    throw_blocks::Vector{Int}
    is_checked::Bool
end

function _is_pure_nonthrowing_region_stmt(ir::IRCode, idx::Int)
    st = ir.stmts.stmt[idx]
    (st isa GotoNode || st isa GotoIfNot || st isa PhiNode || st isa PiNode ||
     st isa SSAValue || st isa Argument || st isa QuoteNode || st isa Bool ||
     st isa Integer || st === nothing) && return true
    if st isa ReturnNode
        return !isdefined(st, :val) # `unreachable` only
    end
    res_t = try widenconst(ir.stmts.type[idx]) catch; Any end
    res_t === Union{} && return true
    # Any non-`Union{}` call/invoke inside a `@boundscheck` region MUST be provably
    # effect-free AND nothrow (otherwise skipping it could skip a hidden throw like `chk(w, j)`!).
    if Meta.isexpr(st, :call)
        callee = _resolve_callee(st, ir)
        if callee === Core.getfield || callee === Core.tuple || callee === Core.:(===) ||
           callee === Core.ifelse || callee === Core.Intrinsics.bitcast ||
           callee === Core.Intrinsics.add_int || callee === Core.Intrinsics.sub_int ||
           callee === Core.Intrinsics.mul_int || callee === Core.Intrinsics.slt_int ||
           callee === Core.Intrinsics.sle_int || callee === Core.Intrinsics.ult_int ||
           callee === Core.Intrinsics.ule_int || callee === Core.Intrinsics.and_int ||
           callee === Core.Intrinsics.or_int || callee === Core.Intrinsics.xor_int ||
           callee === Core.Intrinsics.not_int || callee === Core.Intrinsics.neg_int ||
           callee === Core.Intrinsics.lshr_int || callee === Core.Intrinsics.ashr_int ||
           callee === Core.Intrinsics.shl_int || callee === Core.Intrinsics.sext_int ||
           callee === Core.Intrinsics.zext_int || callee === Core.Intrinsics.trunc_int
            return true
        end
    end
    return has_flag(ir.stmts.flag[idx], IR_FLAG_NOTHROW) &&
           has_flag(ir.stmts.flag[idx], IR_FLAG_EFFECT_FREE)
end

function _find_boundscheck_sites(ir::IRCode)
    cfg = ir.cfg
    sites = Dict{Int, BoundscheckSite}()
    region_of_bb = Dict{Int, Int}()
    # Count uses of every SSAValue so we require single-use for structured `@boundscheck` sites
    use_counts = zeros(Int, length(ir.stmts))
    for i in 1:length(ir.stmts)
        for u in userefs(ir.stmts.stmt[i])
            v = u[]
            if v isa SSAValue && 1 <= v.id <= length(use_counts)
                use_counts[v.id] += 1
            end
        end
    end

    for (bb_idx, bb) in enumerate(cfg.blocks)
        for idx in bb.stmts
            st = ir.stmts.stmt[idx]
            Meta.isexpr(st, :boundscheck) || continue
            is_checked = isempty(st.args) ? true : (st.args[1] === true)
            # Single-use guard: if `%bc` is used elsewhere too, do not treat as structured bypass
            use_counts[idx] == 1 || continue
            last_idx = last(bb.stmts)
            term = ir.stmts.stmt[last_idx]
            if term isa GotoIfNot && term.cond === SSAValue(idx) && bb_idx + 1 <= length(cfg.blocks)
                merge_bb = term.dest
                start_bb = bb_idx + 1
                region = Set{Int}()
                throws = Int[]
                work = Int[start_bb]
                valid = true
                while !isempty(work)
                    b = pop!(work)
                    b == merge_bb && continue
                    b in region && continue
                    push!(region, b)
                    for si in cfg.blocks[b].stmts
                        if !_is_pure_nonthrowing_region_stmt(ir, si)
                            valid = false
                            break
                        end
                    end
                    valid || break
                    succs = cfg.blocks[b].succs
                    if isempty(succs)
                        lt = ir.stmts.stmt[last(cfg.blocks[b].stmts)]
                        if lt isa ReturnNode && !isdefined(lt, :val)
                            push!(throws, b)
                        else
                            valid = false
                        end
                    else
                        for s in succs
                            s == merge_bb || push!(work, s)
                        end
                    end
                end
                # Ensure no PhiNode in `merge_bb` depends on a value computed inside `region`
                if valid && !is_checked
                    for si in cfg.blocks[merge_bb].stmts
                        mst = ir.stmts.stmt[si]
                        mst isa PhiNode || continue
                        for (ei, e) in enumerate(mst.edges)
                            if e in region
                                valid = false
                                break
                            end
                        end
                        valid || break
                    end
                end
                if valid && !isempty(throws)
                    site = BoundscheckSite(idx, bb_idx, merge_bb, region, throws, is_checked)
                    sites[idx] = site
                    if !is_checked
                        for rb in region
                            region_of_bb[rb] = idx
                        end
                    end
                end
            end
        end
    end
    return sites, region_of_bb
end

# ============================================================================
# 5. Faithful `Memory` + `Array` Heap Model & `IRCode` Symbolic Encoder
# ============================================================================

struct SymVal
    kind::Symbol      # :int | :bool | :arr | :mem | :tuple | :struct | :memref | :unknown
    expr::String
    bits::Int         # bit width for :int (8, 16, 32, 64), 0 otherwise
    const_val::Union{Nothing, Int128}
    eltype::Any
    ndims::Int        # for :arr (1, 2, ...), 0 otherwise
    fields::Union{Nothing, Vector{SymVal}}
    fnames::Union{Nothing, Vector{Symbol}}
    ref_mem::String   # for :memref: SMT expr of backing Memory ID
    ref_off::String   # for :memref: SMT expr of 1-based absolute element offset in Memory
end

sym_int(expr::String, bits::Int=64, cv::Union{Nothing, Int128}=nothing) =
    SymVal(:int, expr, bits, cv, nothing, 0, nothing, nothing, "", "")
sym_bool(expr::String) = SymVal(:bool, expr, 0, nothing, nothing, 0, nothing, nothing, "", "")
sym_arr(expr::String, @nospecialize(elT)=Any, nd::Int=1) = SymVal(:arr, expr, 0, nothing, elT, nd, nothing, nothing, "", "")
sym_mem(expr::String, @nospecialize(elT)=Any) = SymVal(:mem, expr, 0, nothing, elT, 1, nothing, nothing, "", "")
sym_tuple(fields::Vector{SymVal}) = SymVal(:tuple, "", 0, nothing, nothing, 0, fields, nothing, "", "")
sym_struct(fields::Vector{SymVal}, fnames::Vector{Symbol}) = SymVal(:struct, "", 0, nothing, nothing, 0, fields, fnames, "", "")
sym_memref(mem::String, off::String, @nospecialize(elT)=Any) = SymVal(:memref, "", 0, nothing, elT, 0, nothing, nothing, mem, off)
sym_unknown() = SymVal(:unknown, "", 0, nothing, nothing, 0, nothing, nothing, "", "")

function _canonical_signed(val::Integer, bits::Int)
    val isa Int64  && return Int128(val)
    val isa Int32  && return Int128(val)
    val isa Int16  && return Int128(val)
    val isa Int8   && return Int128(val)
    val isa UInt64 && return Int128(reinterpret(Int64, val))
    val isa UInt32 && return Int128(reinterpret(Int32, val))
    val isa UInt16 && return Int128(reinterpret(Int16, val))
    val isa UInt8  && return Int128(reinterpret(Int8, val))
    return Int128(val)
end

function int_lit(val::Integer, bits::Int=64)
    s = _canonical_signed(val, bits)
    return s < 0 ? "(- $(abs(s)))" : string(s)
end

_wrap_fn(bits::Int) = bits == 64 ? "wrap64" : bits == 32 ? "wrap32" : bits == 16 ? "wrap16" : "wrap8"
_u_fn(bits::Int) = bits == 64 ? "u64" : bits == 32 ? "u32" : bits == 16 ? "u16" : "u8"
_lshr_u_fn(bits::Int) = bits == 64 ? "bvlshr_u_64" : bits == 32 ? "bvlshr_u_32" : bits == 16 ? "bvlshr_u_16" : "bvlshr_u_8"

function _signed_bounds(bits::Int)
    bits == 64 ? ("(- 9223372036854775808)", "9223372036854775807") :
    bits == 32 ? ("(- 2147483648)", "2147483647") :
    bits == 16 ? ("(- 32768)", "32767") :
                 ("(- 128)", "127")
end

function _int_bits(@nospecialize(T))
    T === Int64 || T === UInt64 ? 64 :
    T === Int32 || T === UInt32 ? 32 :
    T === Int16 || T === UInt16 ? 16 :
    T === Int8  || T === UInt8  ? 8 : 0
end

function _max_elems_for_eltype(@nospecialize(elT))
    if isconcretetype(elT) && isbitstype(elT) && sizeof(elT) > 0
        return div(typemax(Int64), Int64(sizeof(elT)))
    end
    return typemax(Int64)
end

function _array_eltype(@nospecialize(T))
    if T <: Array || T <: GenericMemory
        return try eltype(T) catch; Any end
    end
    return Any
end

# Heap state modeling Julia `Array` and `Memory` faithfully:
# - `arr_mem[a]`: backing `Memory` ID of Array `a`
# - `arr_off[a]`: 1-based starting element offset of `a.ref` inside `arr_mem[a]` (`>= 1`)
# - `arr_len[a]`: logical `length(a)` (`0 <= arr_len[a] <= mem_len(arr_mem[a]) - arr_off[a] + 1`)
# - `arr_dim[a][d]`: heap-versioned d-th dimension of Array `a` (`>= 0`)
# - `data[m][abs_off]`: 64-bit element payload in Memory `m` at absolute 1-based offset `abs_off`
struct HeapState
    arr_mem::String   # (Array Int Int)
    arr_off::String   # (Array Int Int)
    arr_len::String   # (Array Int Int)
    arr_dim::String   # (Array Int (Array Int Int))
    data::String      # (Array Int (Array Int Int))
end

mutable struct SMTEncoder
    z3::Z3Session
    ctx::VerifyContext
    ir::IRCode
    prefix::String
    counter::Int
    # Tracked Arrays: (arr_sym, arg_label_or_empty)
    arrays::Vector{Tuple{SymVal, String}}
    # Tracked Memories: (mem_sym, arg_label_or_empty)
    memories::Vector{Tuple{SymVal, String}}
    model_vars::Vector{Tuple{String, String, Int}}
    arg_vals::Vector{SymVal}
    ssa_vals::Vector{SymVal}
    bb_reach::Vector{String}
    bb_threw::Vector{String}
    bb_exit_heap::Vector{HeapState}
    edge_cond::Dict{Tuple{Int, Int}, String}
    entry_heap::HeapState
    loops::Vector{NaturalLoop}
    loop_by_header::Dict{Int, NaturalLoop}
    irred_blocks::Set{Int}
    back_edges::Set{Tuple{Int, Int}}
    bc_sites::Dict{Int, BoundscheckSite}
    region_of_bb::Dict{Int, Int}
    # Direct `@inbounds` memoryref bounds checks: (bc_idx, reach, mem_expr, abs_off_expr)
    direct_memref_checks::Vector{Tuple{Int, String, String, String}}
    obligations::Vector{VerificationObligation}
    # Mutations tracked for `@modifies` verification:
    resized_arrs::Vector{Tuple{String, String}}         # (arr_expr, reach)
    written_mems::Vector{Tuple{String, String, String}} # (mem_expr, reach, arr_mem_heap)
    unknown_mutation::Bool
    unknown_mutation_cond::String
    has_unmodeled::Bool
    unmodeled_reasons::Vector{String}
    cfg_unsupported::Bool
    returns::Vector{Tuple{Int, String, SymVal, HeapState}}
    is_predicate::Bool
    old_heap::Union{Nothing, HeapState}
    audit_only::Bool
end

function assume!(enc::SMTEncoder, reach::String, fact::String)
    if reach == "true"
        z3_send!(enc.z3, "(assert $fact)")
    elseif reach != "false"
        z3_send!(enc.z3, "(assert (=> $reach $fact))")
    end
    return nothing
end

function fresh_name!(enc::SMTEncoder, base::AbstractString)
    enc.counter += 1
    return string(enc.prefix, "_", base, "_", enc.counter)
end

function fresh_int!(enc::SMTEncoder, base::AbstractString, bits::Int=64)
    nm = fresh_name!(enc, base)
    z3_send!(enc.z3, "(declare-const $nm Int)")
    if bits > 0
        lo, hi = _signed_bounds(bits)
        z3_send!(enc.z3, "(assert (and (>= $nm $lo) (<= $nm $hi)))")
    end
    return nm
end

function fresh_bool!(enc::SMTEncoder, base::AbstractString)
    nm = fresh_name!(enc, base)
    z3_send!(enc.z3, "(declare-const $nm Bool)")
    return nm
end

function fresh_obj_id!(enc::SMTEncoder, base::AbstractString)
    nm = fresh_name!(enc, base)
    z3_send!(enc.z3, "(declare-const $nm Int)")
    return nm
end

function fresh_arr_int!(enc::SMTEncoder, base::AbstractString)
    nm = fresh_name!(enc, base)
    z3_send!(enc.z3, "(declare-const $nm (Array Int Int))")
    return nm
end

function fresh_arr_arr_int!(enc::SMTEncoder, base::AbstractString)
    nm = fresh_name!(enc, base)
    z3_send!(enc.z3, "(declare-const $nm (Array Int (Array Int Int)))")
    return nm
end

function _assert_arr_invariants!(enc::SMTEncoder, reach::String, heap::HeapState, a::SymVal)
    ae = a.expr
    me = "(select $(heap.arr_mem) $ae)"
    oe = "(select $(heap.arr_off) $ae)"
    le = "(select $(heap.arr_len) $ae)"
    max_e = _max_elems_for_eltype(a.eltype)
    assume!(enc, reach, "(and (>= $oe 1) (>= $le 0) (<= $le $max_e) (>= (mem_len $me) 0) (<= (mem_len $me) $max_e) (<= (+ $oe (- $le 1)) (mem_len $me)))")
    if a.ndims == 1
        assume!(enc, reach, "(= (select (select $(heap.arr_dim) $ae) 1) $le)")
    elseif a.ndims == 2
        d1 = "(select (select $(heap.arr_dim) $ae) 1)"
        d2 = "(select (select $(heap.arr_dim) $ae) 2)"
        assume!(enc, reach, "(and (>= $d1 0) (<= $d1 9223372036854775807) (>= $d2 0) (<= $d2 9223372036854775807) (= $le (wrap64 (* $d1 $d2))))")
    elseif a.ndims >= 3
        for d in 1:a.ndims
            dd = "(select (select $(heap.arr_dim) $ae) $d)"
            assume!(enc, reach, "(and (>= $dd 0) (<= $dd 9223372036854775807))")
        end
    end
end

function _assert_mem_tbaa!(enc::SMTEncoder, reach::String, m1_expr::String, @nospecialize(elT1),
                           m2_expr::String, @nospecialize(elT2))
    # Distinct concrete element types cannot share a Memory or its pointer
    if isconcretetype(elT1) && isconcretetype(elT2) && elT1 !== elT2
        assume!(enc, reach, "(not (= $m1_expr $m2_expr))")
        assume!(enc, reach, "(not (= (mem_ptr $m1_expr) (mem_ptr $m2_expr)))")
    else
        # For same-eltype non-empty memories, `mem_ptr` is injective (`mem_ptr(m1) == mem_ptr(m2) <=> m1 == m2`)
        assume!(enc, reach, "(=> (and (> (mem_len $m1_expr) 0) (> (mem_len $m2_expr) 0)) (= (= (mem_ptr $m1_expr) (mem_ptr $m2_expr)) (= $m1_expr $m2_expr)))")
    end
end

function register_memory!(enc::SMTEncoder, m::SymVal, label::String, reach::String;
                          is_fresh::Bool=false, fresh_len_expr::String="")
    max_e = _max_elems_for_eltype(m.eltype)
    assume!(enc, reach, "(and (>= (mem_len $(m.expr)) 0) (<= (mem_len $(m.expr)) $max_e))")
    for (pm, _) in enc.memories
        if is_fresh
            # Empty `Memory{T}(undef, 0)` may share a singleton empty instance! Only non-empty fresh memories are distinct.
            guard = isempty(fresh_len_expr) ? "(and $reach (> (mem_len $(m.expr)) 0))" : "(and $reach (> $fresh_len_expr 0))"
            assume!(enc, guard, "(and (not (= $(m.expr) $(pm.expr))) (not (= (mem_ptr $(m.expr)) (mem_ptr $(pm.expr)))))")
        else
            _assert_mem_tbaa!(enc, reach, m.expr, m.eltype, pm.expr, pm.eltype)
        end
    end
    for (pa, _) in enc.arrays
        pme = "(select $(enc.entry_heap.arr_mem) $(pa.expr))"
        if is_fresh
            guard = isempty(fresh_len_expr) ? "(and $reach (> (mem_len $(m.expr)) 0))" : "(and $reach (> $fresh_len_expr 0))"
            assume!(enc, guard, "(and (not (= $(m.expr) $pme)) (not (= (mem_ptr $(m.expr)) (mem_ptr $pme))))")
        else
            _assert_mem_tbaa!(enc, reach, m.expr, m.eltype, pme, pa.eltype)
        end
    end
    push!(enc.memories, (m, label))
    if !isempty(label) && !enc.is_predicate
        push!(enc.model_vars, ("length($label)", "(mem_len $(m.expr))", 64))
        push!(enc.model_vars, ("mem($label)", m.expr, 64))
    end
    return nothing
end

function register_array!(enc::SMTEncoder, a::SymVal, label::String, reach::String, heap::HeapState)
    _assert_arr_invariants!(enc, reach, heap, a)
    me = "(select $(heap.arr_mem) $(a.expr))"
    for (pa, _) in enc.arrays
        if isconcretetype(a.eltype) && isconcretetype(pa.eltype) && a.eltype !== pa.eltype
            assume!(enc, reach, "(not (= $(a.expr) $(pa.expr)))")
        end
        pme = "(select $(heap.arr_mem) $(pa.expr))"
        _assert_mem_tbaa!(enc, reach, me, a.eltype, pme, pa.eltype)
    end
    for (pm, _) in enc.memories
        _assert_mem_tbaa!(enc, reach, me, a.eltype, pm.expr, pm.eltype)
    end
    push!(enc.arrays, (a, label))
    if !isempty(label) && !enc.is_predicate
        push!(enc.model_vars, ("length($label)", "(select $(heap.arr_len) $(a.expr))", 64))
        push!(enc.model_vars, ("mem($label)", "(select $(heap.arr_mem) $(a.expr))", 64))
        push!(enc.model_vars, ("id($label)", a.expr, 0))
    end
    return nothing
end

function _make_arg_names(ir::IRCode, m::Union{Method, Nothing})
    nargs = length(ir.argtypes)
    names = String["arg$i" for i in 1:nargs]
    if m !== nothing
        try
            snames = Base.method_argnames(m)
            for i in 1:min(nargs, length(snames))
                nm = string(snames[i])
                if !isempty(nm) && !startswith(nm, "#")
                    names[i] = nm
                end
            end
        catch
        end
    end
    return names
end

function _make_sym_for_type!(enc::SMTEncoder, @nospecialize(T), label::String, heap::HeapState)
    WT = widenconst(T)
    if WT === Bool
        nm = fresh_bool!(enc, label)
        !enc.is_predicate && push!(enc.model_vars, (label, nm, 0))
        return sym_bool(nm)
    end
    bits = _int_bits(WT)
    if bits > 0
        nm = fresh_int!(enc, label, bits)
        !enc.is_predicate && push!(enc.model_vars, (label, nm, bits))
        return sym_int(nm, bits)
    end
    if WT isa DataType && WT <: Array
        nm = fresh_obj_id!(enc, label)
        elT = _array_eltype(WT)
        nd = try ndims(WT) catch; 1 end
        a = sym_arr(nm, elT, nd)
        register_array!(enc, a, label, "true", heap)
        return a
    end
    if WT isa DataType && WT <: GenericMemory
        nm = fresh_obj_id!(enc, label)
        elT = _array_eltype(WT)
        m = sym_mem(nm, elT)
        register_memory!(enc, m, label, "true")
        return m
    end
    if WT isa DataType && WT <: Tuple && !WT.isva && isconcretetype(WT) && length(WT.parameters) <= 8
        flds = SymVal[_make_sym_for_type!(enc, WT.parameters[k], "$(label)_$k", heap) for k in 1:length(WT.parameters)]
        return sym_tuple(flds)
    end
    if WT isa DataType && isconcretetype(WT) && !ismutabletype(WT) && fieldcount(WT) > 0 && fieldcount(WT) <= 8
        fnames = Symbol[fieldname(WT, k) for k in 1:fieldcount(WT)]
        flds = SymVal[_make_sym_for_type!(enc, fieldtype(WT, k), "$(label)_$(fnames[k])", heap) for k in 1:fieldcount(WT)]
        return sym_struct(flds, fnames)
    end
    return sym_unknown()
end

function _resolve_val(enc::SMTEncoder, val, heap::HeapState)
    if val isa SSAValue
        id = val.id
        if 1 <= id <= length(enc.ssa_vals)
            sv = enc.ssa_vals[id]
            sv.kind !== :unknown && return sv
        end
        return sym_unknown()
    elseif val isa Argument
        n = val.n
        1 <= n <= length(enc.arg_vals) && return enc.arg_vals[n]
        return sym_unknown()
    elseif val isa Bool
        return sym_bool(val ? "true" : "false")
    elseif val isa Integer
        bits = _int_bits(typeof(val))
        if bits > 0
            cv = _canonical_signed(val, bits)
            return sym_int(int_lit(val, bits), bits, cv)
        end
        return sym_unknown()
    elseif val isa QuoteNode
        return _resolve_val(enc, val.value, heap)
    elseif val isa PiNode
        return _resolve_val(enc, val.val, heap)
    elseif val isa GlobalRef
        if isdefined(val.mod, val.name)
            v = getfield(val.mod, val.name)
            if v isa Bool || v isa Integer
                return _resolve_val(enc, v, heap)
            end
        end
    end
    return sym_unknown()
end

function _is_unchecked_bc_ssa(enc::SMTEncoder, val)
    val isa SSAValue || return false
    st = enc.ir.stmts.stmt[val.id]
    return Meta.isexpr(st, :boundscheck) && !isempty(st.args) && st.args[1] === false && !haskey(enc.bc_sites, val.id)
end

function _is_known_pure_builtin(@nospecialize(callee))
    return callee === Core.getfield || callee === Core.tuple || callee === Core.ifelse ||
           callee === Core.:(===) || callee === Core.memoryrefnew ||
           callee === Core.memoryrefoffset || callee === Core.memoryrefget ||
           callee === Core.Intrinsics.bitcast || callee === Core.Intrinsics.not_int ||
           callee === Core.Intrinsics.neg_int || callee === Core.Intrinsics.sext_int ||
           callee === Core.Intrinsics.zext_int || callee === Core.Intrinsics.trunc_int ||
           callee === Core.Intrinsics.add_int || callee === Core.Intrinsics.sub_int ||
           callee === Core.Intrinsics.mul_int || callee === Core.Intrinsics.slt_int ||
           callee === Core.Intrinsics.sle_int || callee === Core.Intrinsics.ult_int ||
           callee === Core.Intrinsics.ule_int || callee === Core.Intrinsics.and_int ||
           callee === Core.Intrinsics.or_int || callee === Core.Intrinsics.xor_int ||
           callee === Core.Intrinsics.sdiv_int || callee === Core.Intrinsics.srem_int ||
           callee === Core.Intrinsics.udiv_int || callee === Core.Intrinsics.urem_int ||
           callee === Core.Intrinsics.lshr_int || callee === Core.Intrinsics.ashr_int ||
           callee === Core.Intrinsics.shl_int || callee === Core.Intrinsics.checked_sdiv_int ||
           callee === Core.Intrinsics.checked_srem_int || callee === Core.Intrinsics.checked_sadd_int ||
           callee === Core.Intrinsics.checked_ssub_int || callee === Core.Intrinsics.checked_smul_int ||
           callee === Core.Intrinsics.checked_uadd_int || callee === Core.Intrinsics.checked_usub_int ||
           callee === Core.Intrinsics.checked_umul_int ||
           callee === Core.isa || callee === Core.typeof || callee === Core.isdefined ||
           callee === Core.nfields || callee === Core.fieldtype || callee === Core.sizeof ||
           callee === Core.apply_type || callee === Core.svec ||
           callee === Core.Intrinsics.add_float || callee === Core.Intrinsics.sub_float ||
           callee === Core.Intrinsics.mul_float || callee === Core.Intrinsics.div_float ||
           callee === Core.Intrinsics.neg_float || callee === Core.Intrinsics.abs_float ||
           callee === Core.Intrinsics.lt_float || callee === Core.Intrinsics.le_float ||
           callee === Core.Intrinsics.eq_float || callee === Core.Intrinsics.ne_float ||
           callee === Core.Intrinsics.sitofp || callee === Core.Intrinsics.uitofp ||
           callee === Core.Intrinsics.fptosi || callee === Core.Intrinsics.fptoui ||
           callee === Core.Intrinsics.fpext || callee === Core.Intrinsics.fptrunc ||
           callee === Core.Intrinsics.sqrt_llvm || callee === Core.Intrinsics.fma_float ||
           callee === Core.Intrinsics.muladd_float || callee === Core.Intrinsics.copysign_float ||
           callee === Core.Intrinsics.flipsign_int || callee === Core.Intrinsics.ctlz_int ||
           callee === Core.Intrinsics.cttz_int || callee === Core.Intrinsics.ctpop_int ||
           callee === Core.Intrinsics.bswap_int ||
           callee === Core.Intrinsics.pointerref || callee === Core.Intrinsics.cglobal
end

function _havoc_all_heap!(enc::SMTEncoder, idx::Int, reach::String)
    nam = fresh_arr_int!(enc, "ham$idx")
    nao = fresh_arr_int!(enc, "hao$idx")
    nal = fresh_arr_int!(enc, "hal$idx")
    nad = fresh_arr_arr_int!(enc, "had$idx")
    nd  = fresh_arr_arr_int!(enc, "hdata$idx")
    h = HeapState(nam, nao, nal, nad, nd)
    for (a, _) in enc.arrays
        _assert_arr_invariants!(enc, reach, h, a)
        # Re-establish TBAA between distinct concrete eltypes on the new heap
        me = "(select $nam $(a.expr))"
        for (pa, _) in enc.arrays
            pa.expr == a.expr && continue
            _assert_mem_tbaa!(enc, reach, me, a.eltype, "(select $nam $(pa.expr))", pa.eltype)
        end
        for (pm, _) in enc.memories
            _assert_mem_tbaa!(enc, reach, me, a.eltype, pm.expr, pm.eltype)
        end
    end
    enc.unknown_mutation = true
    enc.unknown_mutation_cond = "(or $(enc.unknown_mutation_cond) $reach)"
    return h
end

function _encode_builtin_or_intrinsic(enc::SMTEncoder, @nospecialize(callee), raw_args,
                                      svs::Vector{SymVal}, idx::Int, heap::HeapState,
                                      reach::String, allow_mutate::Bool)
    new_heap = heap
    throw_cond = "false"
    res_t = try widenconst(enc.ir.stmts.type[idx]) catch; Any end

    # Core.getfield (2-arg or 3-arg)
    if callee === Core.getfield && length(raw_args) >= 2
        obj = svs[1]
        fld = raw_args[2]
        fld = fld isa QuoteNode ? fld.value : fld
        if obj.kind === :arr
            if fld === :size
                nd = obj.ndims
                if nd == 1
                    return sym_tuple(SymVal[sym_int("(select $(heap.arr_len) $(obj.expr))", 64)]), new_heap, throw_cond
                elseif nd >= 2
                    flds = SymVal[sym_int("(select (select $(heap.arr_dim) $(obj.expr)) $d)", 64) for d in 1:nd]
                    return sym_tuple(flds), new_heap, throw_cond
                end
            elseif fld === :ref
                return sym_memref("(select $(heap.arr_mem) $(obj.expr))",
                                  "(select $(heap.arr_off) $(obj.expr))", obj.eltype), new_heap, throw_cond
            end
        elseif obj.kind === :mem
            if fld === :length
                return sym_int("(mem_len $(obj.expr))", 64), new_heap, throw_cond
            elseif fld === :ptr
                return sym_int("(mem_ptr $(obj.expr))", 64), new_heap, throw_cond
            end
        elseif obj.kind === :memref
            if fld === :mem && !isempty(obj.ref_mem)
                return sym_mem(obj.ref_mem, obj.eltype), new_heap, throw_cond
            end
            # `ptr_or_offset` is a raw byte/pointer offset (NOT the 1-based element offset!) -> fresh unconstrained
            return _fresh_for_stmt!(enc, res_t, "mrf$idx"), new_heap, throw_cond
        elseif obj.kind === :tuple && fld isa Integer && obj.fields !== nothing
            1 <= fld <= length(obj.fields) && return obj.fields[fld], new_heap, throw_cond
        elseif obj.kind === :struct && obj.fields !== nothing && obj.fnames !== nothing
            if fld isa Integer && 1 <= fld <= length(obj.fields)
                return obj.fields[fld], new_heap, throw_cond
            elseif fld isa Symbol
                fi = findfirst(==(fld), obj.fnames)
                fi !== nothing && return obj.fields[fi], new_heap, throw_cond
            end
        end
        return _fresh_for_stmt!(enc, res_t, "gf$idx"), new_heap, throw_cond
    end

    # Core.setfield!
    if callee === Core.setfield! && length(raw_args) >= 3 && allow_mutate
        obj = svs[1]
        fld = raw_args[2]
        fld = fld isa QuoteNode ? fld.value : fld
        val = svs[3]
        if obj.kind === :arr && fld === :size
            nl = fresh_arr_int!(enc, "len$idx")
            ndm = fresh_arr_arr_int!(enc, "dim$idx")
            if val.kind === :tuple && val.fields !== nothing && !isempty(val.fields) && all(f -> f.kind === :int && f.bits == 64, val.fields)
                k = length(val.fields)
                new_len = k == 1 ? val.fields[1].expr :
                          k == 2 ? "(wrap64 (* $(val.fields[1].expr) $(val.fields[2].expr)))" :
                                   fresh_int!(enc, "setlen$idx", 64)
                z3_send!(enc.z3, "(assert (= $nl (store $(heap.arr_len) $(obj.expr) $new_len)))")
                cur_d = "(select $(heap.arr_dim) $(obj.expr))"
                for d in 1:k
                    cur_d = "(store $cur_d $d $(val.fields[d].expr))"
                end
                z3_send!(enc.z3, "(assert (= $ndm (store $(heap.arr_dim) $(obj.expr) $cur_d)))")
            else
                fl = fresh_int!(enc, "setlen$idx", 64)
                z3_send!(enc.z3, "(assert (= $nl (store $(heap.arr_len) $(obj.expr) $fl)))")
            end
            push!(enc.resized_arrs, (obj.expr, reach))
            new_heap = HeapState(heap.arr_mem, heap.arr_off, nl, ndm, heap.data)
            return val, new_heap, throw_cond
        elseif obj.kind === :arr && fld === :ref && val.kind === :memref && !isempty(val.ref_mem)
            nam = fresh_arr_int!(enc, "am$idx")
            nao = fresh_arr_int!(enc, "ao$idx")
            z3_send!(enc.z3, "(assert (= $nam (store $(heap.arr_mem) $(obj.expr) $(val.ref_mem))))")
            z3_send!(enc.z3, "(assert (= $nao (store $(heap.arr_off) $(obj.expr) $(val.ref_off))))")
            push!(enc.resized_arrs, (obj.expr, reach))
            new_heap = HeapState(nam, nao, heap.arr_len, heap.arr_dim, heap.data)
            return val, new_heap, throw_cond
        else
            new_heap = _havoc_all_heap!(enc, idx, reach)
            return val, new_heap, throw_cond
        end
    end

    # Core.tuple
    if callee === Core.tuple
        return sym_tuple(svs), new_heap, throw_cond
    end

    # Core.memorynew(Memory{T}, n)
    if callee === Core.memorynew && length(raw_args) >= 2
        n_sv = svs[2]
        nm = fresh_obj_id!(enc, "mem$idx")
        elT = _array_eltype(res_t)
        m = sym_mem(nm, elT)
        if n_sv.kind === :int && n_sv.bits == 64
            throw_cond = "(< $(n_sv.expr) 0)"
            post_reach = "(and $reach (not $throw_cond))"
            assume!(enc, post_reach, "(= (mem_len $nm) $(n_sv.expr))")
            register_memory!(enc, m, "", post_reach; is_fresh=true, fresh_len_expr=n_sv.expr)
        else
            register_memory!(enc, m, "", reach; is_fresh=true)
        end
        return m, new_heap, throw_cond
    end

    # Core.memoryrefnew
    if callee === Core.memoryrefnew && length(raw_args) >= 1
        base = svs[1]
        if length(raw_args) == 1 && base.kind === :mem
            return sym_memref(base.expr, "1", base.eltype), new_heap, throw_cond
        elseif length(raw_args) >= 2
            idx_sv = svs[2]
            mem_e = base.kind === :memref ? base.ref_mem : (base.kind === :mem ? base.expr : "")
            base_off = base.kind === :memref ? base.ref_off : "1"
            if !isempty(mem_e) && idx_sv.kind === :int && idx_sv.bits == 64
                abs_off = base_off == "1" ? idx_sv.expr :
                          "(+ $base_off (- $(idx_sv.expr) 1))"
                if length(raw_args) >= 3
                    if raw_args[3] === true
                        # `memoryrefnew(ref, i, true)` checks against backing Memory capacity (`mem_len`), NOT `Array` length!
                        throw_cond = "(not (< (u64 (wrap64 (- $abs_off 1))) (u64 (mem_len $mem_e))))"
                    elseif !enc.is_predicate && _is_unchecked_bc_ssa(enc, raw_args[3])
                        push!(enc.direct_memref_checks, ((raw_args[3]::SSAValue).id, reach, mem_e, abs_off))
                    end
                end
                return sym_memref(mem_e, abs_off, base.eltype), new_heap, throw_cond
            end
        end
        return sym_unknown(), new_heap, throw_cond
    end

    # Core.memoryrefoffset
    if callee === Core.memoryrefoffset && length(raw_args) >= 1
        ref = svs[1]
        if ref.kind === :memref && !isempty(ref.ref_off)
            return sym_int(ref.ref_off, 64), new_heap, throw_cond
        end
        return _fresh_for_stmt!(enc, res_t, "mroff$idx"), new_heap, throw_cond
    end

    # Core.memoryrefget
    if callee === Core.memoryrefget && length(raw_args) >= 1
        ref = svs[1]
        if length(raw_args) >= 3 && !enc.is_predicate && _is_unchecked_bc_ssa(enc, raw_args[3]) &&
           ref.kind === :memref && !isempty(ref.ref_mem)
            push!(enc.direct_memref_checks, ((raw_args[3]::SSAValue).id, reach, ref.ref_mem, ref.ref_off))
        end
        bits = _int_bits(res_t)
        if ref.kind === :memref && !isempty(ref.ref_mem) && bits == 64
            # Constrain read element to `[-2^63, 2^63-1]` via fresh alias so `u64(rv)` is exact!
            rv = fresh_int!(enc, "mrget$idx", 64)
            assume!(enc, reach, "(= $rv (select (select $(heap.data) $(ref.ref_mem)) $(ref.ref_off)))")
            return sym_int(rv, 64), new_heap, throw_cond
        end
        return _fresh_for_stmt!(enc, res_t, "mrget$idx"), new_heap, throw_cond
    end

    # Core.memoryrefset!
    if callee === Core.memoryrefset! && length(raw_args) >= 2 && allow_mutate
        ref = svs[1]
        val = svs[2]
        if length(raw_args) >= 4 && !enc.is_predicate && _is_unchecked_bc_ssa(enc, raw_args[4]) &&
           ref.kind === :memref && !isempty(ref.ref_mem)
            push!(enc.direct_memref_checks, ((raw_args[4]::SSAValue).id, reach, ref.ref_mem, ref.ref_off))
        end
        if ref.kind === :memref && !isempty(ref.ref_mem)
            nd = fresh_arr_arr_int!(enc, "data_set$idx")
            wval = (val.kind === :int && val.bits == 64) ? val.expr : fresh_int!(enc, "wrval$idx", 64)
            z3_send!(enc.z3, "(assert (= $nd (store $(heap.data) $(ref.ref_mem) (store (select $(heap.data) $(ref.ref_mem)) $(ref.ref_off) $wval))))")
            push!(enc.written_mems, (ref.ref_mem, reach, heap.arr_mem))
            new_heap = HeapState(heap.arr_mem, heap.arr_off, heap.arr_len, heap.arr_dim, nd)
            return val, new_heap, throw_cond
        else
            new_heap = _havoc_all_heap!(enc, idx, reach)
            return val, new_heap, throw_cond
        end
    end

    # Core.memoryrefunset!
    if callee === Core.memoryrefunset! && length(raw_args) >= 1 && allow_mutate
        ref = svs[1]
        if length(raw_args) >= 3 && !enc.is_predicate && _is_unchecked_bc_ssa(enc, raw_args[3]) &&
           ref.kind === :memref && !isempty(ref.ref_mem)
            push!(enc.direct_memref_checks, ((raw_args[3]::SSAValue).id, reach, ref.ref_mem, ref.ref_off))
        end
        if ref.kind === :memref && !isempty(ref.ref_mem)
            nd = fresh_arr_arr_int!(enc, "data_unset$idx")
            fv = fresh_int!(enc, "unsetval$idx", 64)
            z3_send!(enc.z3, "(assert (= $nd (store $(heap.data) $(ref.ref_mem) (store (select $(heap.data) $(ref.ref_mem)) $(ref.ref_off) $fv))))")
            push!(enc.written_mems, (ref.ref_mem, reach, heap.arr_mem))
            new_heap = HeapState(heap.arr_mem, heap.arr_off, heap.arr_len, heap.arr_dim, nd)
        else
            new_heap = _havoc_all_heap!(enc, idx, reach)
        end
        return sym_unknown(), new_heap, throw_cond
    end

    # Core.ifelse
    if callee === Core.ifelse && length(raw_args) == 3
        c, a, b = svs[1], svs[2], svs[3]
        if c.kind === :bool
            if a.kind === :int && b.kind === :int && a.bits == b.bits
                return sym_int("(ite $(c.expr) $(a.expr) $(b.expr))", a.bits), new_heap, throw_cond
            elseif a.kind === :bool && b.kind === :bool
                return sym_bool("(ite $(c.expr) $(a.expr) $(b.expr))"), new_heap, throw_cond
            elseif a.kind === :arr && b.kind === :arr
                nd = a.ndims == b.ndims ? a.ndims : 0
                return sym_arr("(ite $(c.expr) $(a.expr) $(b.expr))", a.eltype === b.eltype ? a.eltype : Any, nd), new_heap, throw_cond
            elseif a.kind === :mem && b.kind === :mem
                return sym_mem("(ite $(c.expr) $(a.expr) $(b.expr))", a.eltype === b.eltype ? a.eltype : Any), new_heap, throw_cond
            end
        end
        return _fresh_for_stmt!(enc, res_t, "ite$idx"), new_heap, throw_cond
    end

    # Core.:(===)
    if callee === Core.:(===) && length(raw_args) == 2
        a, b = svs[1], svs[2]
        if a.kind === :int && b.kind === :int && a.bits == b.bits
            return sym_bool("(= $(a.expr) $(b.expr))"), new_heap, throw_cond
        elseif a.kind === :bool && b.kind === :bool
            return sym_bool("(= $(a.expr) $(b.expr))"), new_heap, throw_cond
        elseif (a.kind === :arr && b.kind === :arr) || (a.kind === :mem && b.kind === :mem)
            return sym_bool("(= $(a.expr) $(b.expr))"), new_heap, throw_cond
        end
        return sym_bool(fresh_bool!(enc, "eq$idx")), new_heap, throw_cond
    end

    # Core.Intrinsics.bitcast
    if callee === Core.Intrinsics.bitcast && length(raw_args) == 2
        x = svs[2]
        dst_bits = _int_bits(res_t)
        if x.kind === :int && dst_bits > 0 && x.bits == dst_bits
            return sym_int(x.expr, dst_bits, x.const_val), new_heap, throw_cond
        end
        return _fresh_for_stmt!(enc, res_t, "bc$idx"), new_heap, throw_cond
    end

    # Unary integer/boolean intrinsics
    if callee === Core.Intrinsics.not_int && length(raw_args) == 1
        x = svs[1]
        x.kind === :bool && return sym_bool("(not $(x.expr))"), new_heap, throw_cond
        x.kind === :int && return sym_int("(- (- 1) $(x.expr))", x.bits), new_heap, throw_cond
    elseif callee === Core.Intrinsics.neg_int && length(raw_args) == 1
        x = svs[1]
        x.kind === :int && return sym_int("($(_wrap_fn(x.bits)) (- $(x.expr)))", x.bits), new_heap, throw_cond
    elseif (callee === Core.Intrinsics.sext_int || callee === Core.Intrinsics.zext_int || callee === Core.Intrinsics.trunc_int) && length(raw_args) == 2
        x = svs[2]
        dst_bits = _int_bits(res_t)
        if x.kind === :int && dst_bits > 0
            if callee === Core.Intrinsics.sext_int && dst_bits >= x.bits
                return sym_int(x.expr, dst_bits, x.const_val), new_heap, throw_cond
            elseif callee === Core.Intrinsics.zext_int && dst_bits > x.bits
                return sym_int("($(_u_fn(x.bits)) $(x.expr))", dst_bits), new_heap, throw_cond
            elseif callee === Core.Intrinsics.trunc_int && dst_bits < x.bits
                return sym_int("($(_wrap_fn(dst_bits)) $(x.expr))", dst_bits), new_heap, throw_cond
            elseif dst_bits == x.bits
                return sym_int(x.expr, dst_bits, x.const_val), new_heap, throw_cond
            end
        end
    elseif length(raw_args) == 2
        a, b = svs[1], svs[2]
        if a.kind === :bool && b.kind === :bool
            callee === Core.Intrinsics.and_int && return sym_bool("(and $(a.expr) $(b.expr))"), new_heap, throw_cond
            callee === Core.Intrinsics.or_int  && return sym_bool("(or $(a.expr) $(b.expr))"), new_heap, throw_cond
            callee === Core.Intrinsics.xor_int && return sym_bool("(xor $(a.expr) $(b.expr))"), new_heap, throw_cond
        elseif a.kind === :int && b.kind === :int
            if callee === Core.Intrinsics.lshr_int || callee === Core.Intrinsics.ashr_int || callee === Core.Intrinsics.shl_int
                bits = a.bits
                wf = _wrap_fn(bits)
                uf = _u_fn(bits)
                if b.const_val !== nothing && 0 <= b.const_val < bits
                    k = Int(b.const_val)
                    k == 0 && return a, new_heap, throw_cond
                    pow2 = string(Int128(1) << k)
                    if callee === Core.Intrinsics.lshr_int
                        return sym_int("(div ($uf $(a.expr)) $pow2)", bits), new_heap, throw_cond
                    elseif callee === Core.Intrinsics.ashr_int
                        return sym_int("(div $(a.expr) $pow2)", bits), new_heap, throw_cond
                    else
                        return sym_int("($wf (* $(a.expr) $pow2))", bits), new_heap, throw_cond
                    end
                else
                    # Separate uninterpreted `bvlshr_u_<width>` per bit width (fixes cross-width lshr unsoundness!)
                    fn = callee === Core.Intrinsics.lshr_int ? _lshr_u_fn(bits) :
                         callee === Core.Intrinsics.ashr_int ? "bvashr_u" : "bvshl_u"
                    return sym_int("($wf ($fn $(a.expr) $(b.expr)))", bits), new_heap, throw_cond
                end
            end
            if a.bits == b.bits
                bits = a.bits
                wf = _wrap_fn(bits)
                uf = _u_fn(bits)
                lo_b, hi_b = _signed_bounds(bits)
                callee === Core.Intrinsics.add_int && return sym_int("($wf (+ $(a.expr) $(b.expr)))", bits), new_heap, throw_cond
                callee === Core.Intrinsics.sub_int && return sym_int("($wf (- $(a.expr) $(b.expr)))", bits), new_heap, throw_cond
                callee === Core.Intrinsics.mul_int && return sym_int("($wf (* $(a.expr) $(b.expr)))", bits), new_heap, throw_cond
                callee === Core.Intrinsics.slt_int && return sym_bool("(< $(a.expr) $(b.expr))"), new_heap, throw_cond
                callee === Core.Intrinsics.sle_int && return sym_bool("(<= $(a.expr) $(b.expr))"), new_heap, throw_cond
                callee === Core.Intrinsics.ult_int && return sym_bool("(< ($uf $(a.expr)) ($uf $(b.expr)))"), new_heap, throw_cond
                callee === Core.Intrinsics.ule_int && return sym_bool("(<= ($uf $(a.expr)) ($uf $(b.expr)))"), new_heap, throw_cond
                callee === Core.Intrinsics.sdiv_int && return sym_int("($wf (sdiv_t $(a.expr) $(b.expr)))", bits), new_heap, throw_cond
                callee === Core.Intrinsics.srem_int && return sym_int("(- $(a.expr) (* $(b.expr) (sdiv_t $(a.expr) $(b.expr))))", bits), new_heap, throw_cond
                callee === Core.Intrinsics.udiv_int && return sym_int("($wf (div ($uf $(a.expr)) ($uf $(b.expr))))", bits), new_heap, throw_cond
                callee === Core.Intrinsics.urem_int && return sym_int("($wf (mod ($uf $(a.expr)) ($uf $(b.expr))))", bits), new_heap, throw_cond
                if callee === Core.Intrinsics.and_int
                    if b.const_val !== nothing && b.const_val > 0 && (b.const_val & (b.const_val + 1)) == 0
                        return sym_int("(mod ($uf $(a.expr)) $(b.const_val + 1))", bits), new_heap, throw_cond
                    end
                    return sym_int("($wf (bvand_u $(a.expr) $(b.expr)))", bits), new_heap, throw_cond
                elseif callee === Core.Intrinsics.or_int
                    return sym_int("($wf (bvor_u $(a.expr) $(b.expr)))", bits), new_heap, throw_cond
                elseif callee === Core.Intrinsics.xor_int
                    return sym_int("($wf (bvxor_u $(a.expr) $(b.expr)))", bits), new_heap, throw_cond
                elseif callee === Core.Intrinsics.checked_sdiv_int
                    throw_cond = "(or (= $(b.expr) 0) (and (= $(a.expr) $lo_b) (= $(b.expr) (- 1))))"
                    return sym_int("(sdiv_t $(a.expr) $(b.expr))", bits), new_heap, throw_cond
                elseif callee === Core.Intrinsics.checked_srem_int
                    throw_cond = "(= $(b.expr) 0)"
                    return sym_int("(- $(a.expr) (* $(b.expr) (sdiv_t $(a.expr) $(b.expr))))", bits), new_heap, throw_cond
                elseif callee === Core.Intrinsics.checked_sadd_int
                    raw = "(+ $(a.expr) $(b.expr))"
                    ovf = "(or (< $raw $lo_b) (> $raw $hi_b))"
                    return sym_tuple(SymVal[sym_int("($wf $raw)", bits), sym_bool(ovf)]), new_heap, throw_cond
                elseif callee === Core.Intrinsics.checked_ssub_int
                    raw = "(- $(a.expr) $(b.expr))"
                    ovf = "(or (< $raw $lo_b) (> $raw $hi_b))"
                    return sym_tuple(SymVal[sym_int("($wf $raw)", bits), sym_bool(ovf)]), new_heap, throw_cond
                elseif callee === Core.Intrinsics.checked_smul_int
                    raw = "(* $(a.expr) $(b.expr))"
                    ovf = "(or (< $raw $lo_b) (> $raw $hi_b))"
                    return sym_tuple(SymVal[sym_int("($wf $raw)", bits), sym_bool(ovf)]), new_heap, throw_cond
                elseif callee === Core.Intrinsics.checked_uadd_int
                    maxu = string((Int128(1) << bits) - 1)
                    raw = "(+ ($uf $(a.expr)) ($uf $(b.expr)))"
                    ovf = "(> $raw $maxu)"
                    return sym_tuple(SymVal[sym_int("($wf $raw)", bits), sym_bool(ovf)]), new_heap, throw_cond
                elseif callee === Core.Intrinsics.checked_usub_int
                    raw = "(- ($uf $(a.expr)) ($uf $(b.expr)))"
                    ovf = "(< $raw 0)"
                    return sym_tuple(SymVal[sym_int("($wf $raw)", bits), sym_bool(ovf)]), new_heap, throw_cond
                elseif callee === Core.Intrinsics.checked_umul_int
                    maxu = string((Int128(1) << bits) - 1)
                    raw = "(* ($uf $(a.expr)) ($uf $(b.expr)))"
                    ovf = "(> $raw $maxu)"
                    return sym_tuple(SymVal[sym_int("($wf $raw)", bits), sym_bool(ovf)]), new_heap, throw_cond
                end
            end
        end
    end

    # Default-to-havoc for any unmodeled builtin/intrinsic NOT allow-listed as pure and NOT IR_FLAG_EFFECT_FREE!
    # Covers `invokelatest`, `_apply_iterate`, `invoke_in_world`, `pointerset`, `memoryrefswap!`, `swapfield!`, etc.
    if allow_mutate && !_is_known_pure_builtin(callee) && !has_flag(enc.ir.stmts.flag[idx], IR_FLAG_EFFECT_FREE)
        new_heap = _havoc_all_heap!(enc, idx, reach)
    end
    if callee isa Core.IntrinsicFunction || !_is_known_pure_builtin(callee)
        enc.has_unmodeled = true
        push!(enc.unmodeled_reasons, string("unmodeled op ", callee))
    end
    return _fresh_for_stmt!(enc, res_t, "op$idx"), new_heap, throw_cond
end

function _fresh_for_stmt!(enc::SMTEncoder, @nospecialize(T), base::String)
    WT = widenconst(T)
    if WT === Bool
        return sym_bool(fresh_bool!(enc, base))
    end
    bits = _int_bits(WT)
    if bits > 0
        return sym_int(fresh_int!(enc, base, bits), bits)
    end
    if WT isa DataType && WT <: Array
        nm = fresh_obj_id!(enc, base)
        nd = try ndims(WT) catch; 1 end
        return sym_arr(nm, _array_eltype(WT), nd)
    end
    if WT isa DataType && WT <: GenericMemory
        nm = fresh_obj_id!(enc, base)
        return sym_mem(nm, _array_eltype(WT))
    end
    return sym_unknown()
end

# ============================================================================
# 6. Inline Predicate & `@old` Sub-IR Encoding (Shared Encoder!)
# ============================================================================

function _encode_sub_ir(enc::SMTEncoder, sub_fn, sub_argtypes::Tuple,
                        bound_args::Vector{SymVal},
                        pre_heap::HeapState, post_heap::HeapState)
    irs = try
        _get_ircode(sub_fn, sub_argtypes; world=enc.ctx.world)
    catch
        Any[]
    end
    if length(irs) != 1 || !(irs[1].first isa IRCode)
        return nothing, "sub-IR inference did not return a unique IRCode"
    end
    sub_ir = irs[1].first::IRCode
    sub_pfx = fresh_name!(enc, "pred")
    nbb = length(sub_ir.cfg.blocks)
    loops, irred, has_catch, back_edges = _analyze_cfg(sub_ir)
    if has_catch || !isempty(irred)
        return nothing, "predicate contains try/catch or irreducible CFG"
    end
    bc_sites, region_of_bb = _find_boundscheck_sites(sub_ir)

    p_args = SymVal[sym_unknown()]
    append!(p_args, bound_args)
    while length(p_args) < length(sub_ir.argtypes)
        push!(p_args, sym_unknown())
    end

    sub = SMTEncoder(
        enc.z3, enc.ctx, sub_ir, sub_pfx, 0,
        copy(enc.arrays), copy(enc.memories), Tuple{String, String, Int}[],
        p_args, SymVal[sym_unknown() for _ in 1:length(sub_ir.stmts)],
        fill("false", nbb), fill("false", nbb), fill(post_heap, nbb),
        Dict{Tuple{Int, Int}, String}(),
        post_heap, loops, Dict(l.header => l for l in loops), irred, back_edges,
        bc_sites, region_of_bb, Tuple{Int, String, String, String}[],
        VerificationObligation[],
        Tuple{String, String}[], Tuple{String, String, String}[], false, "false",
        false, String[], false, Tuple{Int, String, SymVal, HeapState}[],
        true, pre_heap, false
    )
    _encode_cfg!(sub)
    if sub.cfg_unsupported
        return nothing, "unsupported CFG in predicate"
    end
    if sub.has_unmodeled
        enc.has_unmodeled = true
        append!(enc.unmodeled_reasons, sub.unmodeled_reasons)
    end
    return sub, ""
end

function _encode_predicate_clause(enc::SMTEncoder, pred_fn, pred_argtypes::Tuple,
                                  bound_args::Vector{SymVal},
                                  pre_heap::HeapState, post_heap::HeapState)
    sub, err = _encode_sub_ir(enc, pred_fn, pred_argtypes, bound_args, pre_heap, post_heap)
    sub === nothing && return nothing, err
    isempty(sub.returns) && return nothing, "predicate has no reachable normal return"
    parts = String[]
    for (_, rcond, rval, _) in sub.returns
        if rval.kind === :bool
            push!(parts, "(and $rcond $(rval.expr))")
        else
            return nothing, "predicate return value is not statically a Bool"
        end
    end
    expr = length(parts) == 1 ? parts[1] : "(or " * join(parts, " ") * ")"
    return expr, ""
end

function _encode_old_call_value(enc::SMTEncoder, old_fn, old_argtypes::Tuple,
                                bound_args::Vector{SymVal}, pre_heap::HeapState,
                                @nospecialize(res_t), idx::Int)
    sub, _ = _encode_sub_ir(enc, old_fn, old_argtypes, bound_args, pre_heap, pre_heap)
    if sub === nothing || isempty(sub.returns)
        return _fresh_for_stmt!(enc, res_t, "old$idx"), "false"
    end
    # Combine all normal returns of the `@old(...)` expression on `pre_heap`
    r_sv = _fresh_for_stmt!(enc, res_t, "old$idx")
    any_ret = String[]
    for (_, rcond, rval, _) in sub.returns
        push!(any_ret, rcond)
        if r_sv.kind === rval.kind && r_sv.bits == rval.bits &&
           (r_sv.kind === :int || r_sv.kind === :bool || r_sv.kind === :arr || r_sv.kind === :mem)
            z3_send!(enc.z3, "(assert (=> $rcond (= $(r_sv.expr) $(rval.expr))))")
        end
    end
    # If `@old(...)` could throw (no normal return reached), propagate throw condition!
    throw_cond = "(not $(_or_expr(any_ret)))"
    return r_sv, throw_cond
end

# ============================================================================
# 7. CFG Encoding (True Topological Order) & Houdini Loop Invariants
# ============================================================================

function _or_expr(xs::Vector{String})
    isempty(xs) && return "false"
    length(xs) == 1 && return xs[1]
    return "(or " * join(xs, " ") * ")"
end

function _and_expr(xs::Vector{String})
    isempty(xs) && return "true"
    length(xs) == 1 && return xs[1]
    return "(and " * join(xs, " ") * ")"
end

function _merge_heaps!(enc::SMTEncoder, preds::Vector{Int}, bb::Int)
    isempty(preds) && return enc.entry_heap
    first_h = enc.bb_exit_heap[preds[1]]
    same_am = true; same_ao = true; same_al = true; same_ad = true; same_dt = true
    for p in preds
        ph = enc.bb_exit_heap[p]
        ph.arr_mem != first_h.arr_mem && (same_am = false)
        ph.arr_off != first_h.arr_off && (same_ao = false)
        ph.arr_len != first_h.arr_len && (same_al = false)
        ph.arr_dim != first_h.arr_dim && (same_ad = false)
        ph.data    != first_h.data    && (same_dt = false)
    end
    am = first_h.arr_mem
    if !same_am
        am = fresh_arr_int!(enc, "mam_b$bb")
        for p in preds
            ec = get(enc.edge_cond, (p, bb), "false")
            ec == "false" && continue
            z3_send!(enc.z3, "(assert (=> $ec (= $am $(enc.bb_exit_heap[p].arr_mem))))")
        end
    end
    ao = first_h.arr_off
    if !same_ao
        ao = fresh_arr_int!(enc, "mao_b$bb")
        for p in preds
            ec = get(enc.edge_cond, (p, bb), "false")
            ec == "false" && continue
            z3_send!(enc.z3, "(assert (=> $ec (= $ao $(enc.bb_exit_heap[p].arr_off))))")
        end
    end
    al = first_h.arr_len
    if !same_al
        al = fresh_arr_int!(enc, "mal_b$bb")
        for p in preds
            ec = get(enc.edge_cond, (p, bb), "false")
            ec == "false" && continue
            z3_send!(enc.z3, "(assert (=> $ec (= $al $(enc.bb_exit_heap[p].arr_len))))")
        end
    end
    ad = first_h.arr_dim
    if !same_ad
        ad = fresh_arr_arr_int!(enc, "mad_b$bb")
        for p in preds
            ec = get(enc.edge_cond, (p, bb), "false")
            ec == "false" && continue
            z3_send!(enc.z3, "(assert (=> $ec (= $ad $(enc.bb_exit_heap[p].arr_dim))))")
        end
    end
    dt = first_h.data
    if !same_dt
        dt = fresh_arr_arr_int!(enc, "mdata_b$bb")
        for p in preds
            ec = get(enc.edge_cond, (p, bb), "false")
            ec == "false" && continue
            z3_send!(enc.z3, "(assert (=> $ec (= $dt $(enc.bb_exit_heap[p].data))))")
        end
    end
    return HeapState(am, ao, al, ad, dt)
end

function _merge_phis!(enc::SMTEncoder, bb_idx::Int, active_preds::Vector{Int}, heap::HeapState)
    bb = enc.ir.cfg.blocks[bb_idx]
    for idx in bb.stmts
        st = enc.ir.stmts.stmt[idx]
        st isa PhiNode || continue
        res_t = try widenconst(enc.ir.stmts.type[idx]) catch; Any end
        sv = _fresh_for_stmt!(enc, res_t, "phi$idx")
        enc.ssa_vals[idx] = sv
        for p in active_preds
            ec = get(enc.edge_cond, (p, bb_idx), "false")
            ec == "false" && continue
            pos = findfirst(==(p), st.edges)
            if pos !== nothing && isassigned(st.values, pos)
                val_sv = _resolve_val(enc, st.values[pos], enc.bb_exit_heap[p])
                if sv.kind === val_sv.kind && sv.bits == val_sv.bits &&
                   (sv.kind === :int || sv.kind === :bool || sv.kind === :arr || sv.kind === :mem)
                    z3_send!(enc.z3, "(assert (=> $ec (= $(sv.expr) $(val_sv.expr))))")
                end
            end
        end
    end
end

function _encode_block_stmts!(enc::SMTEncoder, bb_idx::Int, reach::String, heap::HeapState)
    bb = enc.ir.cfg.blocks[bb_idx]
    threw = "false"
    cur_heap = heap
    in_unchecked_bc = haskey(enc.region_of_bb, bb_idx)

    for idx in bb.stmts
        st = enc.ir.stmts.stmt[idx]
        st isa PhiNode && continue
        st isa GotoNode && continue
        st isa GotoIfNot && continue
        if st isa ReturnNode
            if isdefined(st, :val)
                rv = _resolve_val(enc, st.val, cur_heap)
                r_active = threw == "false" ? reach : "(and $reach (not $threw))"
                push!(enc.returns, (bb_idx, r_active, rv, cur_heap))
            else
                threw = "true"
            end
            continue
        end
        if st isa EnterNode
            enc.cfg_unsupported = true
            continue
        end
        if st isa PiNode
            enc.ssa_vals[idx] = _resolve_val(enc, st.val, cur_heap)
            continue
        end
        if st isa SSAValue || st isa Argument || st isa QuoteNode || st isa Bool || st isa Integer
            enc.ssa_vals[idx] = _resolve_val(enc, st, cur_heap)
            continue
        end

        stmt_reach = threw == "false" ? reach : "(and $reach (not $threw))"
        res_t = try widenconst(enc.ir.stmts.type[idx]) catch; Any end

        if Meta.isexpr(st, :boundscheck)
            is_checked = isempty(st.args) ? true : (st.args[1] === true)
            enc.ssa_vals[idx] = sym_bool(haskey(enc.bc_sites, idx) ? "true" : (is_checked ? "true" : "false"))
            continue
        end

        if Meta.isexpr(st, :new) && !isempty(st.args)
            if res_t isa DataType && res_t <: Array && length(st.args) >= 3
                ref_sv = _resolve_val(enc, st.args[2], cur_heap)
                sz_sv = _resolve_val(enc, st.args[3], cur_heap)
                nm = fresh_obj_id!(enc, "arr$idx")
                elT = _array_eltype(res_t)
                nd = try ndims(res_t) catch; 1 end
                arr = sym_arr(nm, elT, nd)
                nam = fresh_arr_int!(enc, "am_new$idx")
                nao = fresh_arr_int!(enc, "ao_new$idx")
                nal = fresh_arr_int!(enc, "al_new$idx")
                nad = fresh_arr_arr_int!(enc, "ad_new$idx")
                mem_e = (ref_sv.kind === :memref && !isempty(ref_sv.ref_mem)) ? ref_sv.ref_mem : fresh_obj_id!(enc, "newmem$idx")
                off_e = (ref_sv.kind === :memref && !isempty(ref_sv.ref_off)) ? ref_sv.ref_off : fresh_int!(enc, "newoff$idx", 64)
                z3_send!(enc.z3, "(assert (= $nam (store $(cur_heap.arr_mem) $nm $mem_e)))")
                z3_send!(enc.z3, "(assert (= $nao (store $(cur_heap.arr_off) $nm $off_e)))")
                if sz_sv.kind === :tuple && sz_sv.fields !== nothing && !isempty(sz_sv.fields) && all(f -> f.kind === :int && f.bits == 64, sz_sv.fields)
                    k = length(sz_sv.fields)
                    new_len = k == 1 ? sz_sv.fields[1].expr :
                              k == 2 ? "(wrap64 (* $(sz_sv.fields[1].expr) $(sz_sv.fields[2].expr)))" :
                                       fresh_int!(enc, "newarrlen$idx", 64)
                    z3_send!(enc.z3, "(assert (= $nal (store $(cur_heap.arr_len) $nm $new_len)))")
                    cur_d = "(select $(cur_heap.arr_dim) $nm)"
                    for d in 1:k
                        cur_d = "(store $cur_d $d $(sz_sv.fields[d].expr))"
                    end
                    z3_send!(enc.z3, "(assert (= $nad (store $(cur_heap.arr_dim) $nm $cur_d)))")
                else
                    fl = fresh_int!(enc, "newarrlen$idx", 64)
                    z3_send!(enc.z3, "(assert (= $nal (store $(cur_heap.arr_len) $nm $fl)))")
                    z3_send!(enc.z3, "(assert (= $nad $(cur_heap.arr_dim)))")
                end
                # Fresh Array wrapper object (distinct ID from all existing Arrays on this path!)
                for (pa, _) in enc.arrays
                    assume!(enc, stmt_reach, "(not (= $nm $(pa.expr)))")
                end
                cur_heap = HeapState(nam, nao, nal, nad, cur_heap.data)
                register_array!(enc, arr, "", stmt_reach, cur_heap)
                enc.ssa_vals[idx] = arr
            elseif res_t isa DataType && isconcretetype(res_t) && !ismutabletype(res_t) && fieldcount(res_t) == length(st.args) - 1
                fnames = Symbol[fieldname(res_t, k) for k in 1:fieldcount(res_t)]
                flds = SymVal[_resolve_val(enc, st.args[k + 1], cur_heap) for k in 1:fieldcount(res_t)]
                enc.ssa_vals[idx] = sym_struct(flds, fnames)
            else
                enc.ssa_vals[idx] = _fresh_for_stmt!(enc, res_t, "new$idx")
            end
            continue
        end

        if Meta.isexpr(st, :call) || Meta.isexpr(st, :invoke)
            callee = _resolve_callee(st, enc.ir)
            raw_args = _call_args(st)
            # `Contracts._old_call(old_fn, args...)` inside `@ensures` predicate IR
            if enc.is_predicate && enc.old_heap !== nothing && isdefined(Base.Experimental, :Contracts) &&
               callee === _contracts_mod()._old_call && length(raw_args) >= 1
                old_fn = try singleton_type(argextype(raw_args[1], enc.ir)) catch; nothing end
                if old_fn !== nothing
                    old_raw = raw_args[2:end]
                    old_ts = Tuple(try widenconst(argextype(a, enc.ir)) catch; Any end for a in old_raw)
                    old_svs = SymVal[_resolve_val(enc, a, enc.old_heap::HeapState) for a in old_raw]
                    sv, tcond = _encode_old_call_value(enc, old_fn, old_ts, old_svs, enc.old_heap::HeapState, res_t, idx)
                    enc.ssa_vals[idx] = sv
                    if tcond != "false"
                        threw = threw == "false" ? tcond : "(or $threw $tcond)"
                    end
                else
                    enc.ssa_vals[idx] = _fresh_for_stmt!(enc, res_t, "old$idx")
                    enc.has_unmodeled = true
                    push!(enc.unmodeled_reasons, "unresolved `@old` helper at %$idx")
                end
                continue
            end
            if res_t === Union{}
                threw = "true"
                continue
            end
            if Meta.isexpr(st, :call)
                svs = SymVal[_resolve_val(enc, a, cur_heap) for a in raw_args]
                if callee isa Core.Builtin || callee isa Core.IntrinsicFunction
                    sv, cur_heap, tcond = _encode_builtin_or_intrinsic(enc, callee, raw_args, svs, idx, cur_heap, stmt_reach, !in_unchecked_bc)
                    enc.ssa_vals[idx] = sv
                    if tcond != "false"
                        threw = threw == "false" ? tcond : "(or $threw $tcond)"
                    end
                else
                    enc.ssa_vals[idx] = _fresh_for_stmt!(enc, res_t, "dyn$idx")
                    if !has_flag(enc.ir.stmts.flag[idx], IR_FLAG_EFFECT_FREE) && !in_unchecked_bc
                        cur_heap = _havoc_all_heap!(enc, idx, stmt_reach)
                    end
                    enc.has_unmodeled = true
                    push!(enc.unmodeled_reasons, "dynamic call at %$idx")
                end
            else
                cur_heap = _encode_invoke!(enc, st, idx, res_t, stmt_reach, cur_heap, in_unchecked_bc)
            end
            continue
        end

        if Meta.isexpr(st, :foreigncall) || Meta.isexpr(st, :invoke_modify)
            enc.ssa_vals[idx] = _fresh_for_stmt!(enc, res_t, "fc$idx")
            if !has_flag(enc.ir.stmts.flag[idx], IR_FLAG_EFFECT_FREE) && !in_unchecked_bc
                cur_heap = _havoc_all_heap!(enc, idx, stmt_reach)
            end
            enc.has_unmodeled = true
            push!(enc.unmodeled_reasons, "$(st.head) at %$idx")
            continue
        end

        # Default: any other potentially effectful Expr havocs heap conservatively!
        enc.ssa_vals[idx] = _fresh_for_stmt!(enc, res_t, "st$idx")
        if st isa Expr && !has_flag(enc.ir.stmts.flag[idx], IR_FLAG_EFFECT_FREE) && !in_unchecked_bc
            cur_heap = _havoc_all_heap!(enc, idx, stmt_reach)
        end
    end

    enc.bb_threw[bb_idx] = threw
    enc.bb_exit_heap[bb_idx] = cur_heap
    live = threw == "false" ? reach : "(and $reach (not $threw))"
    last_idx = last(bb.stmts)
    term = enc.ir.stmts.stmt[last_idx]
    if term isa GotoNode
        enc.edge_cond[(bb_idx, term.label)] = live
    elseif term isa GotoIfNot
        c_sv = _resolve_val(enc, term.cond, cur_heap)
        c_expr = c_sv.kind === :bool ? c_sv.expr : fresh_bool!(enc, "br$last_idx")
        fall = bb_idx + 1
        if term.cond isa SSAValue && haskey(enc.bc_sites, (term.cond::SSAValue).id)
            site = enc.bc_sites[(term.cond::SSAValue).id]
            enc.edge_cond[(bb_idx, fall)] = live
            enc.edge_cond[(bb_idx, term.dest)] = site.is_checked ? "false" : live
        else
            enc.edge_cond[(bb_idx, fall)] = "(and $live $c_expr)"
            enc.edge_cond[(bb_idx, term.dest)] = "(and $live (not $c_expr))"
        end
    elseif !(term isa ReturnNode) && bb_idx + 1 <= length(enc.ir.cfg.blocks)
        enc.edge_cond[(bb_idx, bb_idx + 1)] = live
    end
    return nothing
end

function _encode_invoke!(enc::SMTEncoder, st::Expr, idx::Int, @nospecialize(res_t),
                         reach::String, pre_heap::HeapState, in_unchecked_bc::Bool)
    ret_sv = _fresh_for_stmt!(enc, res_t, "inv$idx")
    enc.ssa_vals[idx] = ret_sv
    mi = _invoke_mi(st)
    callee = _resolve_callee(st, enc.ir)
    raw_args = _call_args(st)
    svs = SymVal[_resolve_val(enc, a, pre_heap) for a in raw_args]

    is_effect_free = has_flag(enc.ir.stmts.flag[idx], IR_FLAG_EFFECT_FREE)
    if !is_effect_free && st.args[1] isa Core.CodeInstance
        ieff = decode_effects((st.args[1]::Core.CodeInstance).ipo_purity_bits)
        is_effect_free = (ieff.effect_free === ALWAYS_TRUE)
    end

    cmeta = (mi !== nothing && mi.def isa Method) ? _contract_of(mi.def::Method; world=enc.ctx.world) : nothing

    if cmeta === nothing
        enc.has_unmodeled = true
        push!(enc.unmodeled_reasons, string("uncontracted call to ", callee))
        if !enc.is_predicate && has_flag(enc.ir.stmts.flag[idx], IR_FLAG_INBOUNDS)
            file, line = _stmt_location(enc.ir, idx)
            push!(enc.obligations, VerificationObligation(
                :inbounds_call, :skipped, idx, file, line,
                "unverified `@inbounds` call to $(callee)",
                "", String["non-inlined `@inbounds` call has no verified `@contract`"]))
        end
        if !is_effect_free && !in_unchecked_bc
            return _havoc_all_heap!(enc, idx, reach)
        end
        return pre_heap
    end

    arg_ts = Tuple(try widenconst(argextype(a, enc.ir)) catch; Any end for a in raw_args)
    pred_arg_ts = cmeta.has_self_param ? (typeof(callee), arg_ts...) : arg_ts
    pred_svs = cmeta.has_self_param ? SymVal[sym_unknown(), svs...] : svs

    # Check every `@requires` clause at this call site!
    # Inside predicates (`enc.is_predicate`), NEVER assume callee `@ensures` if callee has unchecked `@requires`!
    all_req_proved = true
    if !isempty(cmeta.requires)
        if enc.is_predicate
            all_req_proved = false
        else
            for cl in cmeta.requires
                p_expr, err = _encode_predicate_clause(enc, cl.pred_fn, pred_arg_ts, pred_svs, pre_heap, pre_heap)
                file, line = _stmt_location(enc.ir, idx)
                if p_expr === nothing
                    all_req_proved = false
                    push!(enc.obligations, VerificationObligation(
                        :callee_requires, :skipped, idx, file, line,
                        "$(cmeta.func_name) `@requires $(cl.expr_str)`", "", String[err]))
                else
                    status, model = z3_check_sat!(enc.z3, "(and $reach (not $p_expr))"; model_exprs=enc.model_vars)
                    if status === :unsat
                        push!(enc.obligations, VerificationObligation(
                            :callee_requires, :proved, idx, file, line,
                            "$(cmeta.func_name) `@requires $(cl.expr_str)`", "", String[]))
                    elseif status === :sat
                        all_req_proved = false
                        ce = _format_counterexample(enc, model)
                        push!(enc.obligations, VerificationObligation(
                            :callee_requires, :failed, idx, file, line,
                            "$(cmeta.func_name) `@requires $(cl.expr_str)`", "",
                            isempty(ce) ? String[] : String[ce]))
                    else
                        all_req_proved = false
                        push!(enc.obligations, VerificationObligation(
                            :callee_requires, :skipped, idx, file, line,
                            "$(cmeta.func_name) `@requires $(cl.expr_str)`", "", String["Z3 returned unknown/timeout"]))
                    end
                end
            end
        end
    end

    # Verify the EXACT invoked `MethodInstance` `mi` (never re-dispatch via `which(callee, arg_ts)`!)
    established = false
    if all_req_proved && mi !== nothing
        if cmeta.is_axiom
            established = true
        else
            sub_rep = _verify_mi(enc.ctx, mi, callee; audit_only=false)
            established = _is_report_clean(sub_rep)
        end
    end

    if !enc.is_predicate && has_flag(enc.ir.stmts.flag[idx], IR_FLAG_INBOUNDS)
        file, line = _stmt_location(enc.ir, idx)
        push!(enc.obligations, VerificationObligation(
            :inbounds_call, established ? :proved : :needs_precondition, idx, file, line,
            "`@inbounds` call to $(cmeta.func_name)", "", String[]))
    end

    # Apply heap transition (`@modifies` framing ONLY if ALL listed modified targets are tracked arrays/memories!)
    post_heap = pre_heap
    if !is_effect_free && !in_unchecked_bc
        if established && cmeta.modifies !== nothing
            mod_arrs = SymVal[]
            mod_mems = SymVal[]
            all_targets_tracked = true
            for midx in cmeta.modifies
                pi = midx - 1
                if 1 <= pi <= length(pred_svs)
                    sv = pred_svs[pi]
                    if sv.kind === :arr
                        push!(mod_arrs, sv)
                    elseif sv.kind === :mem
                        push!(mod_mems, sv)
                    else
                        # Non-array mutable struct (e.g. `Box` holding a `Vector`) -> cannot frame, must havoc!
                        all_targets_tracked = false
                        break
                    end
                else
                    all_targets_tracked = false
                    break
                end
            end
            if !all_targets_tracked
                post_heap = _havoc_all_heap!(enc, idx, reach)
            elseif isempty(mod_arrs) && isempty(mod_mems)
                post_heap = pre_heap
            else
                nam = fresh_arr_int!(enc, "mam_c$idx")
                nao = fresh_arr_int!(enc, "mao_c$idx")
                nal = fresh_arr_int!(enc, "mal_c$idx")
                nad = fresh_arr_arr_int!(enc, "mad_c$idx")
                ndt = fresh_arr_arr_int!(enc, "mdata_c$idx")
                post_heap = HeapState(nam, nao, nal, nad, ndt)
                mod_mem_exprs = String[]
                for ma in mod_arrs
                    push!(enc.resized_arrs, (ma.expr, reach))
                    push!(enc.written_mems, ("(select $(pre_heap.arr_mem) $(ma.expr))", reach, pre_heap.arr_mem))
                    push!(mod_mem_exprs, "(select $(pre_heap.arr_mem) $(ma.expr))")
                end
                for mm in mod_mems
                    push!(enc.written_mems, (mm.expr, reach, pre_heap.arr_mem))
                    push!(mod_mem_exprs, mm.expr)
                end
                for (a, _) in enc.arrays
                    _assert_arr_invariants!(enc, reach, post_heap, a)
                    neq_arr = isempty(mod_arrs) ? "true" : _and_expr(["(not (= $(a.expr) $(ma.expr)))" for ma in mod_arrs])
                    assume!(enc, "(and $reach $neq_arr)",
                            "(and (= (select $nam $(a.expr)) (select $(pre_heap.arr_mem) $(a.expr))) (= (select $nao $(a.expr)) (select $(pre_heap.arr_off) $(a.expr))) (= (select $nal $(a.expr)) (select $(pre_heap.arr_len) $(a.expr))) (= (select $nad $(a.expr)) (select $(pre_heap.arr_dim) $(a.expr))))")
                    a_mem = "(select $(pre_heap.arr_mem) $(a.expr))"
                    neq_mem = _and_expr(["(not (= $a_mem $mm))" for mm in mod_mem_exprs])
                    assume!(enc, "(and $reach $neq_mem)",
                            "(= (select $ndt $a_mem) (select $(pre_heap.data) $a_mem))")
                    # Re-establish TBAA on post_heap
                    a_post_mem = "(select $nam $(a.expr))"
                    for (pa, _) in enc.arrays
                        pa.expr == a.expr && continue
                        _assert_mem_tbaa!(enc, reach, a_post_mem, a.eltype, "(select $nam $(pa.expr))", pa.eltype)
                    end
                end
                for (m, _) in enc.memories
                    neq_mem = _and_expr(["(not (= $(m.expr) $mm))" for mm in mod_mem_exprs])
                    assume!(enc, "(and $reach $neq_mem)",
                            "(= (select $ndt $(m.expr)) (select $(pre_heap.data) $(m.expr)))")
                end
            end
        else
            post_heap = _havoc_all_heap!(enc, idx, reach)
        end
    end

    if established && !isempty(cmeta.ensures)
        ens_arg_ts = (res_t, pred_arg_ts...)
        ens_svs = SymVal[ret_sv, pred_svs...]
        for cl in cmeta.ensures
            p_expr, _ = _encode_predicate_clause(enc, cl.pred_fn, ens_arg_ts, ens_svs, pre_heap, post_heap)
            if p_expr !== nothing
                assume!(enc, reach, p_expr)
            end
        end
    end

    return post_heap
end

# ============================================================================
# 8. Houdini Inductive Loop Invariant Synthesis & Loop Encoding
# ============================================================================

function _trace_memref_owner_arr(enc::SMTEncoder, val)
    seen = Set{Int}()
    cur = val
    for _ in 1:8
        if cur isa Argument
            sv = _resolve_val(enc, cur, enc.entry_heap)
            return (sv.kind === :arr || sv.kind === :mem) ? sv : nothing
        elseif cur isa SSAValue
            cur.id in seen && return nothing
            push!(seen, cur.id)
            sv = enc.ssa_vals[cur.id]
            (sv.kind === :arr || sv.kind === :mem) && return sv
            st = enc.ir.stmts.stmt[cur.id]
            if Meta.isexpr(st, :call)
                callee = _resolve_callee(st, enc.ir)
                args = _call_args(st)
                if (callee === Core.memoryrefnew || callee === Core.getfield) && !isempty(args)
                    cur = args[1]
                    continue
                end
            elseif st isa PiNode
                cur = st.val
                continue
            end
            return nothing
        else
            return nothing
        end
    end
    return nothing
end

function _loop_mutations(enc::SMTEncoder, loop::NaturalLoop)
    resized_arrs = Set{String}()
    written_objs = SymVal[]
    resized_any = false
    written_any = false
    for bb_idx in loop.blocks
        haskey(enc.region_of_bb, bb_idx) && continue
        bb = enc.ir.cfg.blocks[bb_idx]
        for idx in bb.stmts
            st = enc.ir.stmts.stmt[idx]
            if Meta.isexpr(st, :call)
                callee = _resolve_callee(st, enc.ir)
                args = _call_args(st)
                if callee === Core.setfield! && length(args) >= 2
                    fld = args[2] isa QuoteNode ? args[2].value : args[2]
                    sv = _resolve_val(enc, args[1], enc.entry_heap)
                    if (fld === :size || fld === :ref) && sv.kind === :arr
                        push!(resized_arrs, sv.expr)
                    else
                        resized_any = true; written_any = true
                    end
                elseif callee === Core.memoryrefset! || callee === Core.memoryrefunset!
                    owner = _trace_memref_owner_arr(enc, args[1])
                    if owner !== nothing
                        push!(written_objs, owner)
                    else
                        written_any = true
                    end
                elseif callee === Core.memorynew
                    # allocates fresh memory only
                elseif _is_known_pure_builtin(callee) || has_flag(enc.ir.stmts.flag[idx], IR_FLAG_EFFECT_FREE)
                    # pure
                else
                    # Default-to-havoc for any unmodeled builtin/intrinsic/dynamic call!
                    resized_any = true; written_any = true
                end
            elseif Meta.isexpr(st, :invoke)
                res_t = try widenconst(enc.ir.stmts.type[idx]) catch; Any end
                res_t === Union{} && continue
                is_ef = has_flag(enc.ir.stmts.flag[idx], IR_FLAG_EFFECT_FREE)
                if !is_ef && st.args[1] isa Core.CodeInstance
                    is_ef = (decode_effects((st.args[1]::Core.CodeInstance).ipo_purity_bits).effect_free === ALWAYS_TRUE)
                end
                if !is_ef
                    mi = _invoke_mi(st)
                    cmeta = (mi !== nothing && mi.def isa Method) ? _contract_of(mi.def::Method; world=enc.ctx.world) : nothing
                    if cmeta !== nothing && cmeta.modifies !== nothing && cmeta.is_axiom
                        raw_args = _call_args(st)
                        for midx in cmeta.modifies
                            ai = cmeta.has_self_param ? midx - 2 : midx - 1
                            if 1 <= ai <= length(raw_args)
                                sv = _resolve_val(enc, raw_args[ai], enc.entry_heap)
                                if sv.kind === :arr
                                    push!(resized_arrs, sv.expr); push!(written_objs, sv)
                                elseif sv.kind === :mem
                                    push!(written_objs, sv)
                                else
                                    resized_any = true; written_any = true
                                end
                            else
                                resized_any = true; written_any = true
                            end
                        end
                    else
                        resized_any = true; written_any = true
                    end
                end
            elseif Meta.isexpr(st, :foreigncall) || Meta.isexpr(st, :invoke_modify)
                if !has_flag(enc.ir.stmts.flag[idx], IR_FLAG_EFFECT_FREE)
                    resized_any = true; written_any = true
                end
            elseif st isa Expr && !(st.head === :boundscheck || st.head === :new || st.head === :meta)
                if !has_flag(enc.ir.stmts.flag[idx], IR_FLAG_EFFECT_FREE)
                    resized_any = true; written_any = true
                end
            end
        end
    end
    return resized_arrs, written_objs, resized_any, written_any
end

function _collect_houdini_candidates(enc::SMTEncoder, loop::NaturalLoop,
                                     phi_ids::Vector{Int},
                                     pre_heap::HeapState, loop_heap::HeapState,
                                     resized_arrs::Set{String}, resized_any::Bool)
    cands = String[]
    cand_set = Set{String}()
    add_cand!(s::String) = (s in cand_set || (push!(cand_set, s); push!(cands, s)))

    int64_phis = Int[]
    bool_phis = Int[]
    for pid in phi_ids
        sv = enc.ssa_vals[pid]
        if sv.kind === :int && sv.bits == 64
            push!(int64_phis, pid)
        elseif sv.kind === :bool
            push!(bool_phis, pid)
        end
    end

    anchors = String["0", "1", "2"]
    anchor_set = Set{String}(anchors)
    add_anchor!(e::String) = (e in anchor_set || (push!(anchor_set, e); push!(anchors, e)))

    for av in enc.arg_vals
        if av.kind === :int && av.bits == 64
            add_anchor!(av.expr)
            add_anchor!("(+ $(av.expr) 1)")
        end
    end
    if !resized_any
        for (a, _) in enc.arrays
            if !(a.expr in resized_arrs)
                le = "(select $(loop_heap.arr_len) $(a.expr))"
                add_anchor!(le)
                add_anchor!("(+ $le 1)")
            end
        end
    end
    for (m, _) in enc.memories
        le = "(mem_len $(m.expr))"
        add_anchor!(le)
        add_anchor!("(+ $le 1)")
    end

    init_of = Dict{Int, String}()
    for pid in int64_phis
        st = enc.ir.stmts.stmt[pid]::PhiNode
        e_vals = String[]
        for ep in loop.entry_preds
            pos = findfirst(==(ep), st.edges)
            if pos !== nothing && isassigned(st.values, pos)
                sv = _resolve_val(enc, st.values[pos], enc.bb_exit_heap[ep])
                if sv.kind === :int && sv.bits == 64
                    push!(e_vals, sv.expr)
                end
            end
        end
        if length(e_vals) == 1 && length(loop.entry_preds) == 1
            init_of[pid] = e_vals[1]
            add_anchor!(e_vals[1])
            add_anchor!("(+ $(e_vals[1]) 1)")
        end
    end

    for bb_idx in loop.blocks
        for idx in enc.ir.cfg.blocks[bb_idx].stmts
            st = enc.ir.stmts.stmt[idx]
            Meta.isexpr(st, :call) || continue
            callee = _resolve_callee(st, enc.ir)
            if callee === Core.Intrinsics.slt_int || callee === Core.Intrinsics.sle_int ||
               callee === Core.Intrinsics.ult_int || callee === Core.Intrinsics.ule_int ||
               callee === Core.:(===)
                for a in _call_args(st)
                    if a isa SSAValue && !(block_for_inst(enc.ir.cfg, a.id) in loop.blocks)
                        sv = _resolve_val(enc, a, loop_heap)
                        if sv.kind === :int && sv.bits == 64
                            add_anchor!(sv.expr)
                            add_anchor!("(+ $(sv.expr) 1)")
                        end
                    end
                end
            end
        end
    end

    # 1. Unary bounds: `phi >= a`, `phi <= a`
    for pid in int64_phis
        pe = enc.ssa_vals[pid].expr
        for a in anchors
            add_cand!("(>= $pe $a)")
            add_cand!("(<= $pe $a)")
        end
    end

    # 2. Relational pair invariants between Int64 phis
    nphi = length(int64_phis)
    for i in 1:nphi
        p1 = int64_phis[i]
        e1 = enc.ssa_vals[p1].expr
        for j in (i + 1):nphi
            p2 = int64_phis[j]
            e2 = enc.ssa_vals[p2].expr
            add_cand!("(= $e1 $e2)")
            add_cand!("(= $e1 (+ $e2 1))")
            add_cand!("(= $e2 (+ $e1 1))")
            add_cand!("(<= $e1 $e2)")
            add_cand!("(<= $e2 $e1)")
            add_cand!("(< $e1 $e2)")
            add_cand!("(< $e2 $e1)")
            add_cand!("(<= $e1 (+ $e2 1))")
            add_cand!("(<= $e2 (+ $e1 1))")
            if haskey(init_of, p1) && haskey(init_of, p2)
                s_init = "(+ $(init_of[p1]) $(init_of[p2]))"
                s_cur = "(+ $e1 $e2)"
                add_cand!("(= $s_cur $s_init)")
                add_cand!("(<= $s_cur $s_init)")
                add_cand!("(>= $s_cur $s_init)")
            end
        end
    end

    # 3. Array-iterator element & quantified prefix-accumulator candidates (`checkbounds(Bool, x, perm)`!)
    read_arrs = SymVal[]
    read_seen = Set{String}()
    has_ult = false
    for bb_idx in loop.blocks
        for idx in enc.ir.cfg.blocks[bb_idx].stmts
            st = enc.ir.stmts.stmt[idx]
            Meta.isexpr(st, :call) || continue
            callee = _resolve_callee(st, enc.ir)
            args = _call_args(st)
            if callee === Core.memoryrefget && !isempty(args)
                ow = _trace_memref_owner_arr(enc, args[1])
                if ow !== nothing && ow.kind === :arr && !(ow.expr in read_seen)
                    push!(read_seen, ow.expr)
                    push!(read_arrs, ow)
                end
            elseif callee === Core.Intrinsics.ult_int
                has_ult = true
            end
        end
    end

    if !isempty(read_arrs) && !isempty(bool_phis)
        for ra in read_arrs
            rmem = "(select $(loop_heap.arr_mem) $(ra.expr))"
            roff = "(select $(loop_heap.arr_off) $(ra.expr))"
            for pid in int64_phis
                pe = enc.ssa_vals[pid].expr
                for jid in int64_phis
                    jid == pid && continue
                    je = enc.ssa_vals[jid].expr
                    # Element at logical index `je - 1` sits at absolute offset `roff + (je - 2)`
                    add_cand!("(= $pe (select (select $(loop_heap.data) $rmem) (+ $roff (- $je 2))))")
                end
            end
            if has_ult
                for bpid in bool_phis
                    bpe = enc.ssa_vals[bpid].expr
                    st = enc.ir.stmts.stmt[bpid]::PhiNode
                    all_true = !isempty(loop.entry_preds)
                    for ep in loop.entry_preds
                        pos = findfirst(==(ep), st.edges)
                        if pos === nothing || !isassigned(st.values, pos) || st.values[pos] !== true
                            all_true = false
                            break
                        end
                    end
                    all_true || continue
                    for jid in int64_phis
                        je = enc.ssa_vals[jid].expr
                        for (oa, _) in enc.arrays
                            oa.expr == ra.expr && continue
                            len_o = "(select $(loop_heap.arr_len) $(oa.expr))"
                            q = "(=> $bpe (forall ((_k Int)) (=> (and (<= 1 _k) (< _k (- $je 1))) (< (u64 (wrap64 (- (select (select $(loop_heap.data) $rmem) (+ $roff (- _k 1))) 1))) (u64 $len_o)))))"
                            add_cand!(q)
                        end
                    end
                end
            end
        end
    end

    return cands
end

function _subst_smt_tokens(expr::String, mapping::Dict{String, String})
    isempty(mapping) && return expr
    buf = IOBuffer()
    i = firstindex(expr)
    last_i = lastindex(expr)
    while i <= last_i
        c = expr[i]
        if c == '(' || c == ')' || isspace(c)
            write(buf, c)
            i = nextind(expr, i)
        else
            j = i
            while j <= last_i && !(expr[j] == '(' || expr[j] == ')' || isspace(expr[j]))
                j = nextind(expr, j)
            end
            tok = expr[i:prevind(expr, j)]
            write(buf, get(mapping, tok, tok))
            i = j
        end
    end
    return String(take!(buf))
end

function _phi_edge_mapping(enc::SMTEncoder, phi_ids::Vector{Int}, pred_bb::Int,
                           loop_heap::HeapState, edge_heap::HeapState)
    mapping = Dict{String, String}()
    loop_heap.arr_mem != edge_heap.arr_mem && (mapping[loop_heap.arr_mem] = edge_heap.arr_mem)
    loop_heap.arr_off != edge_heap.arr_off && (mapping[loop_heap.arr_off] = edge_heap.arr_off)
    loop_heap.arr_len != edge_heap.arr_len && (mapping[loop_heap.arr_len] = edge_heap.arr_len)
    loop_heap.arr_dim != edge_heap.arr_dim && (mapping[loop_heap.arr_dim] = edge_heap.arr_dim)
    loop_heap.data    != edge_heap.data    && (mapping[loop_heap.data]    = edge_heap.data)
    for pid in phi_ids
        psv = enc.ssa_vals[pid]
        (psv.kind === :int || psv.kind === :bool || psv.kind === :arr || psv.kind === :mem) || continue
        st = enc.ir.stmts.stmt[pid]::PhiNode
        pos = findfirst(==(pred_bb), st.edges)
        if pos !== nothing && isassigned(st.values, pos)
            vsv = _resolve_val(enc, st.values[pos], edge_heap)
            if vsv.kind === psv.kind && vsv.bits == psv.bits
                mapping[psv.expr] = vsv.expr
                continue
            end
        end
        if psv.kind === :int
            mapping[psv.expr] = fresh_int!(enc, "undef_phi$pid", psv.bits)
        elseif psv.kind === :bool
            mapping[psv.expr] = fresh_bool!(enc, "undef_phi$pid")
        else
            mapping[psv.expr] = fresh_obj_id!(enc, "undef_phi$pid")
        end
    end
    return mapping
end

function _encode_natural_loop!(enc::SMTEncoder, loop::NaturalLoop, encoded::BitVector)
    h = loop.header
    if h == 1
        entry_reach = "true"
        pre_heap = enc.entry_heap
    else
        entry_edges = String[get(enc.edge_cond, (ep, h), "false") for ep in loop.entry_preds]
        entry_reach = _or_expr(entry_edges)
        pre_heap = _merge_heaps!(enc, loop.entry_preds, h)
    end
    enc.bb_reach[h] = entry_reach

    resized_arrs, written_objs, resized_any, written_any = _loop_mutations(enc, loop)
    am = pre_heap.arr_mem
    ao = pre_heap.arr_off
    al = pre_heap.arr_len
    ad = pre_heap.arr_dim
    if resized_any || !isempty(resized_arrs)
        am = fresh_arr_int!(enc, "lam_h$h")
        ao = fresh_arr_int!(enc, "lao_h$h")
        al = fresh_arr_int!(enc, "lal_h$h")
        ad = fresh_arr_arr_int!(enc, "lad_h$h")
    end
    dt = pre_heap.data
    if written_any || !isempty(written_objs)
        dt = fresh_arr_arr_int!(enc, "ldata_h$h")
    end
    loop_heap = HeapState(am, ao, al, ad, dt)

    if resized_any || !isempty(resized_arrs)
        for (a, _) in enc.arrays
            _assert_arr_invariants!(enc, entry_reach, loop_heap, a)
            if !resized_any && !isempty(resized_arrs)
                neq = _and_expr(["(not (= $(a.expr) $r))" for r in resized_arrs])
                assume!(enc, "(and $entry_reach $neq)",
                        "(and (= (select $am $(a.expr)) (select $(pre_heap.arr_mem) $(a.expr))) (= (select $ao $(a.expr)) (select $(pre_heap.arr_off) $(a.expr))) (= (select $al $(a.expr)) (select $(pre_heap.arr_len) $(a.expr))) (= (select $ad $(a.expr)) (select $(pre_heap.arr_dim) $(a.expr))))")
            end
            me = "(select $am $(a.expr))"
            for (pa, _) in enc.arrays
                pa.expr == a.expr && continue
                _assert_mem_tbaa!(enc, entry_reach, me, a.eltype, "(select $am $(pa.expr))", pa.eltype)
            end
            for (pm, _) in enc.memories
                _assert_mem_tbaa!(enc, entry_reach, me, a.eltype, pm.expr, pm.eltype)
            end
        end
    end
    if !written_any && !isempty(written_objs)
        w_mems = String[wo.kind === :arr ? "(select $(pre_heap.arr_mem) $(wo.expr))" : wo.expr for wo in written_objs]
        for (a, _) in enc.arrays
            a_mem = "(select $am $(a.expr))"
            neq = _and_expr(["(not (= $a_mem $wm))" for wm in w_mems])
            assume!(enc, "(and $entry_reach $neq)",
                    "(= (select $dt $a_mem) (select $(pre_heap.data) $a_mem))")
        end
        for (m, _) in enc.memories
            neq = _and_expr(["(not (= $(m.expr) $wm))" for wm in w_mems])
            assume!(enc, "(and $entry_reach $neq)",
                    "(= (select $dt $(m.expr)) (select $(pre_heap.data) $(m.expr)))")
        end
    end

    phi_ids = Int[]
    for idx in enc.ir.cfg.blocks[h].stmts
        st = enc.ir.stmts.stmt[idx]
        st isa PhiNode || continue
        res_t = try widenconst(enc.ir.stmts.type[idx]) catch; Any end
        enc.ssa_vals[idx] = _fresh_for_stmt!(enc, res_t, "lphi$idx")
        push!(phi_ids, idx)
    end

    _encode_block_stmts!(enc, h, entry_reach, loop_heap)
    encoded[h] = true

    # Encode remaining blocks in `loop.blocks` in TRUE topological order (DAG with back-edges removed)!
    inner_order, ok = _topo_sort_blocks(enc.ir.cfg, loop.blocks, enc.back_edges, h)
    if !ok
        enc.cfg_unsupported = true
        return nothing
    end
    for b in inner_order
        encoded[b] && continue
        if haskey(enc.loop_by_header, b)
            _encode_natural_loop!(enc, enc.loop_by_header[b], encoded)
        else
            _encode_single_block!(enc, b, encoded)
        end
    end

    # Houdini fixed-point over candidate loop invariants (runs to a REAL fixpoint; drops all if cap hit!)
    if !isempty(phi_ids) && (!isempty(loop.entry_preds) || h == 1)
        cands = _collect_houdini_candidates(enc, loop, phi_ids, pre_heap, loop_heap, resized_arrs, resized_any)
        houdini_timeout = min(enc.ctx.timeout_ms, 300)
        z3_send!(enc.z3, "(set-option :timeout $houdini_timeout)")

        active = String[]
        entry_maps = Tuple{String, Dict{String, String}}[]
        for ep in loop.entry_preds
            ec = get(enc.edge_cond, (ep, h), "false")
            ec == "false" && continue
            push!(entry_maps, (ec, _phi_edge_mapping(enc, phi_ids, ep, loop_heap, enc.bb_exit_heap[ep])))
        end
        if h == 1 && isempty(entry_maps)
            # Block 1 header has no incoming PhiNode edges from block 0 (no loop-carried phis from entry)
            empty!(cands)
        end
        for c in cands
            base_ok = true
            for (ec, mp) in entry_maps
                c_init = _subst_smt_tokens(c, mp)
                st, _ = z3_check_sat!(enc.z3, "(and $ec (not $c_init))")
                if st !== :unsat
                    base_ok = false
                    break
                end
            end
            base_ok && push!(active, c)
        end

        back_maps = Tuple{String, Dict{String, String}}[]
        for bp in loop.back_preds
            ec = get(enc.edge_cond, (bp, h), "false")
            ec == "false" && continue
            push!(back_maps, (ec, _phi_edge_mapping(enc, phi_ids, bp, loop_heap, enc.bb_exit_heap[bp])))
        end

        reached_fixpoint = true
        max_rounds = length(active) + 1
        for round in 1:max_rounds
            isempty(active) && break
            inv_conj = _and_expr(active)
            next_active = String[]
            changed = false
            for c in active
                step_ok = true
                for (ec, mp) in back_maps
                    c_next = _subst_smt_tokens(c, mp)
                    st, _ = z3_check_sat!(enc.z3, "(and $inv_conj $ec (not $c_next))")
                    if st !== :unsat
                        step_ok = false
                        break
                    end
                end
                if step_ok
                    push!(next_active, c)
                else
                    changed = true
                end
            end
            active = next_active
            if !changed
                break
            elseif round == max_rounds
                reached_fixpoint = false
            end
        end

        z3_send!(enc.z3, "(set-option :timeout $(enc.ctx.timeout_ms))")
        if reached_fixpoint
            for c in active
                assume!(enc, entry_reach, c)
            end
        end
    end

    return nothing
end

function _encode_single_block!(enc::SMTEncoder, bb_idx::Int, encoded::BitVector)
    encoded[bb_idx] && return nothing
    all_preds = enc.ir.cfg.blocks[bb_idx].preds
    active_preds = Int[]
    for p in all_preds
        p <= 0 && (enc.cfg_unsupported = true; return nothing)
        (p, bb_idx) in enc.back_edges && continue
        if !encoded[p]
            # Unencoded non-back-edge predecessor -> fail-closed!
            enc.cfg_unsupported = true
            return nothing
        end
        if haskey(enc.region_of_bb, p) && !haskey(enc.region_of_bb, bb_idx)
            continue
        end
        push!(active_preds, p)
    end
    reach = _or_expr(String[get(enc.edge_cond, (p, bb_idx), "false") for p in active_preds])
    enc.bb_reach[bb_idx] = reach
    heap = _merge_heaps!(enc, active_preds, bb_idx)
    _merge_phis!(enc, bb_idx, active_preds, heap)
    _encode_block_stmts!(enc, bb_idx, reach, heap)
    encoded[bb_idx] = true
    return nothing
end

function _encode_cfg!(enc::SMTEncoder)
    nbb = length(enc.ir.cfg.blocks)
    all_bbs = Set{Int}(1:nbb)
    order, ok = _topo_sort_blocks(enc.ir.cfg, all_bbs, enc.back_edges, 1)
    if !ok
        enc.cfg_unsupported = true
        return nothing
    end
    encoded = falses(nbb)
    for bb_idx in order
        encoded[bb_idx] && continue
        if haskey(enc.loop_by_header, bb_idx)
            _encode_natural_loop!(enc, enc.loop_by_header[bb_idx], encoded)
        elseif bb_idx == 1
            enc.bb_reach[1] = "true"
            _encode_block_stmts!(enc, 1, "true", enc.entry_heap)
            encoded[1] = true
        else
            _encode_single_block!(enc, bb_idx, encoded)
        end
        enc.cfg_unsupported && return nothing
    end
    return nothing
end

# ============================================================================
# 9. Counterexample Formatting, Aliasing Suggestions & Obligation Checking
# ============================================================================

function _format_counterexample(enc::SMTEncoder, model::Dict{String, Any})
    isempty(model) && return ""
    parts = String[]
    seen_mems = Dict{Any, Vector{String}}()
    for (lbl, _, _) in enc.model_vars
        haskey(model, lbl) || continue
        v = model[lbl]
        if startswith(lbl, "mem(") && endswith(lbl, ")")
            aname = lbl[5:end-1]
            push!(get!(seen_mems, v, String[]), aname)
        elseif !startswith(lbl, "id(")
            push!(parts, "$lbl = $v")
        end
    end
    for (_, anames) in seen_mems
        if length(anames) >= 2
            push!(parts, join(anames, " & ") * " alias same Memory")
        end
    end
    isempty(parts) && return ""
    return "counterexample: " * join(parts, ", ")
end

function _suggest_noalias(enc::SMTEncoder, query::String, model::Dict{String, Any})
    mem_groups = Dict{Any, Vector{Tuple{String, String}}}()
    for (a, lbl) in enc.arrays
        isempty(lbl) && continue
        mkey = "mem($lbl)"
        haskey(model, mkey) || continue
        push!(get!(mem_groups, model[mkey], Tuple{String, String}[]),
              (lbl, "(select $(enc.entry_heap.arr_mem) $(a.expr))"))
    end
    for (_, grp) in mem_groups
        length(grp) < 2 && continue
        for i in 1:length(grp), j in (i + 1):length(grp)
            l1, m1 = grp[i]
            l2, m2 = grp[j]
            st, _ = z3_check_sat!(enc.z3, "(and $query (not (= $m1 $m2)))")
            if st === :unsat
                return "@requires !Base.mightalias($l1, $l2)"
            end
        end
    end
    return ""
end

function _check_boundscheck_obligations!(enc::SMTEncoder)
    checked_bc_ids = Set{Int}()
    for idx in sort!(collect(keys(enc.bc_sites)))
        push!(checked_bc_ids, idx)
        site = enc.bc_sites[idx]
        site.is_checked && continue
        file, line = _stmt_location(enc.ir, idx)
        throw_reach = _or_expr(String[enc.bb_reach[tb] for tb in site.throw_blocks])
        status, model = z3_check_sat!(enc.z3, throw_reach; model_exprs=enc.model_vars)
        if status === :unsat
            push!(enc.obligations, VerificationObligation(
                :boundscheck, :proved, idx, file, line,
                "in-bounds access", "", String[]))
        elseif status === :sat
            ce = _format_counterexample(enc, model)
            sugg = _suggest_noalias(enc, throw_reach, model)
            push!(enc.obligations, VerificationObligation(
                :boundscheck, :needs_precondition, idx, file, line,
                "in-bounds access", sugg,
                isempty(ce) ? String[] : String[ce]))
        else
            push!(enc.obligations, VerificationObligation(
                :boundscheck, :skipped, idx, file, line,
                "in-bounds access", "", String["Z3 returned unknown/timeout"]))
        end
    end

    for (bc_idx, reach, mem_expr, abs_off_expr) in enc.direct_memref_checks
        push!(checked_bc_ids, bc_idx)
        file, line = _stmt_location(enc.ir, bc_idx)
        query = "(and $reach (not (< (u64 (wrap64 (- $abs_off_expr 1))) (u64 (mem_len $mem_expr)))))"
        status, model = z3_check_sat!(enc.z3, query; model_exprs=enc.model_vars)
        if status === :unsat
            push!(enc.obligations, VerificationObligation(
                :boundscheck, :proved, bc_idx, file, line,
                "in-bounds memoryref access", "", String[]))
        elseif status === :sat
            ce = _format_counterexample(enc, model)
            push!(enc.obligations, VerificationObligation(
                :boundscheck, :needs_precondition, bc_idx, file, line,
                "in-bounds memoryref access", "",
                isempty(ce) ? String[] : String[ce]))
        else
            push!(enc.obligations, VerificationObligation(
                :boundscheck, :skipped, bc_idx, file, line,
                "in-bounds memoryref access", "", String["Z3 returned unknown/timeout"]))
        end
    end

    for idx in 1:length(enc.ir.stmts)
        idx in checked_bc_ids && continue
        st = enc.ir.stmts.stmt[idx]
        if Meta.isexpr(st, :boundscheck) && !isempty(st.args) && st.args[1] === false
            file, line = _stmt_location(enc.ir, idx)
            push!(enc.obligations, VerificationObligation(
                :boundscheck, :skipped, idx, file, line,
                "unstructured `@inbounds` boundscheck", "",
                String["unrecognized or impure Expr(:boundscheck, false) region"]))
        end
    end
end

function _check_ensures_obligations!(enc::SMTEncoder, cmeta, argtypes::Tuple,
                                     @nospecialize(ret_t), @nospecialize(f))
    isempty(cmeta.ensures) && return nothing
    pred_arg_ts = cmeta.has_self_param ? (typeof(f), argtypes...) : argtypes
    pred_base_svs = cmeta.has_self_param ? enc.arg_vals : enc.arg_vals[2:end]
    ens_arg_ts = (ret_t, pred_arg_ts...)

    for cl in cmeta.ensures
        if isempty(enc.returns)
            push!(enc.obligations, VerificationObligation(
                :ensures, :proved, 0, cl.file, cl.line,
                "`@ensures $(cl.expr_str)`", "", String["no reachable normal return"]))
            continue
        end
        overall = :proved
        ce_lines = String[]
        for (_, rcond, rval, rheap) in enc.returns
            ens_svs = SymVal[rval, pred_base_svs...]
            p_expr, err = _encode_predicate_clause(enc, cl.pred_fn, ens_arg_ts, ens_svs, enc.entry_heap, rheap)
            if p_expr === nothing
                overall = :skipped
                push!(ce_lines, err)
                break
            end
            status, model = z3_check_sat!(enc.z3, "(and $rcond (not $p_expr))"; model_exprs=enc.model_vars)
            if status === :unsat
                continue
            elseif status === :sat
                if enc.has_unmodeled
                    overall = :skipped
                    append!(ce_lines, enc.unmodeled_reasons)
                else
                    overall = :failed
                    ce = _format_counterexample(enc, model)
                    !isempty(ce) && push!(ce_lines, ce)
                end
                break
            else
                overall = :skipped
                push!(ce_lines, "Z3 returned unknown/timeout")
                break
            end
        end
        push!(enc.obligations, VerificationObligation(
            :ensures, overall, 0, cl.file, cl.line,
            "`@ensures $(cl.expr_str)`", "", ce_lines))
    end
end

function _check_modifies_obligations!(enc::SMTEncoder, cmeta)
    cmeta.modifies === nothing && return nothing
    allowed_arrs = String[]
    allowed_mems = String[]
    for midx in cmeta.modifies
        ai = cmeta.has_self_param ? midx - 1 : midx
        if 1 <= ai <= length(enc.arg_vals)
            sv = enc.arg_vals[ai]
            if sv.kind === :arr
                push!(allowed_arrs, sv.expr)
                push!(allowed_mems, "(select $(enc.entry_heap.arr_mem) $(sv.expr))")
            elseif sv.kind === :mem
                push!(allowed_mems, sv.expr)
            end
        end
    end
    unlisted_arrs = Tuple{SymVal, String}[]
    for (a, lbl) in enc.arrays
        isempty(lbl) && continue
        any(==(a.expr), allowed_arrs) && continue
        push!(unlisted_arrs, (a, lbl))
    end
    unlisted_mems = Tuple{SymVal, String}[]
    for (m, lbl) in enc.memories
        isempty(lbl) && continue
        any(==(m.expr), allowed_mems) && continue
        push!(unlisted_mems, (m, lbl))
    end

    if enc.unknown_mutation
        st, _ = z3_check_sat!(enc.z3, enc.unknown_mutation_cond; model_exprs=enc.model_vars)
        if st !== :unsat
            push!(enc.obligations, VerificationObligation(
                :modifies, :failed, 0, cmeta.file, cmeta.line,
                "`@modifies` frame condition", "",
                String["unmodeled mutation may modify unlisted state"]))
            return nothing
        end
    end

    # Every resize must target an allowed array (catches writes to unregistered objects like `b.a` too!)
    for (rarr, rcond) in enc.resized_arrs
        not_allowed = isempty(allowed_arrs) ? "true" : _and_expr(["(not (= $rarr $aa))" for aa in allowed_arrs])
        st, model = z3_check_sat!(enc.z3, "(and $rcond $not_allowed)"; model_exprs=enc.model_vars)
        if st !== :unsat
            ce = _format_counterexample(enc, model)
            push!(enc.obligations, VerificationObligation(
                :modifies, :failed, 0, cmeta.file, cmeta.line,
                "`@modifies` frame condition (resizes unlisted array)", "",
                isempty(ce) ? String[] : String[ce]))
            return nothing
        end
    end

    # Every element write must target an allowed memory (at entry OR current heap after allowed resize)
    # AND must not alias any unlisted argument's memory!
    for (wmem, wcond, am_heap) in enc.written_mems
        cur_allowed_mems = copy(allowed_mems)
        for aa in allowed_arrs
            push!(cur_allowed_mems, "(select $am_heap $aa)")
        end
        not_allowed = isempty(cur_allowed_mems) ? "true" : _and_expr(["(not (= $wmem $am))" for am in cur_allowed_mems])
        st, model = z3_check_sat!(enc.z3, "(and $wcond $not_allowed)"; model_exprs=enc.model_vars)
        if st !== :unsat
            ce = _format_counterexample(enc, model)
            push!(enc.obligations, VerificationObligation(
                :modifies, :failed, 0, cmeta.file, cmeta.line,
                "`@modifies` frame condition (writes unlisted memory)", "",
                isempty(ce) ? String[] : String[ce]))
            return nothing
        end
        for (ua, ulbl) in unlisted_arrs
            st2, model2 = z3_check_sat!(enc.z3, "(and $wcond (= $wmem (select $(enc.entry_heap.arr_mem) $(ua.expr))))"; model_exprs=enc.model_vars)
            if st2 !== :unsat
                ce = _format_counterexample(enc, model2)
                push!(enc.obligations, VerificationObligation(
                    :modifies, :failed, 0, cmeta.file, cmeta.line,
                    "`@modifies` frame condition (unlisted `$ulbl` may alias modified Memory)", "",
                    isempty(ce) ? String[] : String[ce]))
                return nothing
            end
        end
        for (um, ulbl) in unlisted_mems
            st2, model2 = z3_check_sat!(enc.z3, "(and $wcond (= $wmem $(um.expr)))"; model_exprs=enc.model_vars)
            if st2 !== :unsat
                ce = _format_counterexample(enc, model2)
                push!(enc.obligations, VerificationObligation(
                    :modifies, :failed, 0, cmeta.file, cmeta.line,
                    "`@modifies` frame condition (unlisted `$ulbl` may alias modified Memory)", "",
                    isempty(ce) ? String[] : String[ce]))
                return nothing
            end
        end
    end

    push!(enc.obligations, VerificationObligation(
        :modifies, :proved, 0, cmeta.file, cmeta.line,
        "`@modifies` frame condition", "", String[]))
    return nothing
end

# ============================================================================
# 10. Top-Level Entry Points: `verify` and `audit_inbounds`
# ============================================================================

function _is_report_clean(rep::VerificationReport)
    rep.rcjulia_ok || return false
    for o in rep.obligations
        if o.status === :failed || o.status === :needs_precondition ||
           (o.status === :skipped && (o.kind === :boundscheck || o.kind === :inbounds_call ||
            o.kind === :callee_requires || o.kind === :ensures || o.kind === :modifies ||
            o.kind === :inference))
            return false
        end
    end
    return true
end

function _verify_mi(ctx::VerifyContext, mi::Core.MethodInstance, @nospecialize(f_opt);
                    audit_only::Bool=false)
    m = mi.def isa Method ? mi.def::Method : nothing
    sig_u = Base.unwrap_unionall(mi.specTypes)
    argtypes = (sig_u isa DataType && length(sig_u.parameters) >= 2) ?
               Tuple(sig_u.parameters[2:end]) : ()
    fname = f_opt !== nothing ? _callable_name(f_opt) : (m !== nothing ? m.name : :anonymous)

    if m !== nothing && !audit_only
        key = (m, argtypes)
        if haskey(ctx.memo, key)
            return ctx.memo[key]
        end
        if key in ctx.verify_stack
            ctx.hit_cycle[] = true
            return VerificationReport(fname, m, argtypes,
                VerificationObligation[VerificationObligation(
                    :inference, :skipped, 0, m.file, Int(m.line),
                    "recursive contract cycle", "", String["active cycle on verify stack"])],
                String[], true)
        end
        push!(ctx.verify_stack, key)
    end

    prev_cycle = ctx.hit_cycle[]
    ctx.hit_cycle[] = false
    try
        pair = try _get_ircode_for_mi(mi; world=ctx.world) catch; nothing end
        if pair === nothing || !(pair[1] isa IRCode)
            return VerificationReport(fname, m, argtypes,
                VerificationObligation[VerificationObligation(
                    :inference, :failed, 0, m === nothing ? :unknown : m.file, m === nothing ? 0 : Int(m.line),
                    "IRCode inference for MethodInstance", "", String["typeinf_ircode failed"])],
                String[], true)
        end
        rep = _verify_single_ir(ctx, f_opt, argtypes, m, pair[1]::IRCode, pair[2], audit_only)
        if m !== nothing && !audit_only && !ctx.hit_cycle[]
            ctx.memo[(m, argtypes)] = rep
        end
        ctx.hit_cycle[] = ctx.hit_cycle[] || prev_cycle
        return rep
    finally
        if m !== nothing && !audit_only
            delete!(ctx.verify_stack, (m, argtypes))
        end
    end
end

function _verify_single_ir(ctx::VerifyContext, @nospecialize(f), @nospecialize(argtypes::Tuple),
                           m::Union{Method, Nothing}, ir::IRCode, @nospecialize(ret_t),
                           audit_only::Bool)
    fname = f !== nothing ? _callable_name(f) : (m !== nothing ? m.name : :anonymous)
    obligations = VerificationObligation[]
    warnings = String[]
    rcjulia_ok = true

    cmeta = m !== nothing ? _contract_of(m; world=ctx.world) : nothing

    if m !== nothing && !audit_only && isdefined(Base.Experimental, :Contracts)
        inh = _contracts_mod().inherited_contracts(m)
        if !isempty(inh) && (cmeta === nothing || cmeta.inherit)
            for (om, _) in inh
                push!(warnings, "inherits contract from $om (advisory)")
            end
        end
    end

    if cmeta !== nothing && cmeta.is_axiom && !audit_only
        for cl in cmeta.ensures
            push!(obligations, VerificationObligation(
                :ensures, :trusted, 0, cl.file, cl.line,
                "`@ensures $(cl.expr_str)`", "", String["trusted `@axiom`"]))
        end
        if cmeta.modifies !== nothing
            push!(obligations, VerificationObligation(
                :modifies, :trusted, 0, cmeta.file, cmeta.line,
                "`@modifies`", "", String["trusted `@axiom`"]))
        end
        return VerificationReport(fname, m, argtypes, obligations, warnings, true)
    end

    if cmeta !== nothing && !isempty(cmeta.requires) && !audit_only && f !== nothing
        pred_arg_ts = cmeta.has_self_param ? (typeof(f), argtypes...) : argtypes
        for cl in cmeta.requires
            rc = check_rcjulia(cl.pred_fn, pred_arg_ts; world=ctx.world)
            if !rc.ok
                rcjulia_ok = false
                push!(obligations, VerificationObligation(
                    :rcjulia, :failed, 0, cl.file, cl.line,
                    "RCJulia conformance for `@requires $(cl.expr_str)`", "", rc.reasons))
            end
        end
    end

    nbb = length(ir.cfg.blocks)
    loops, irred, has_catch, back_edges = _analyze_cfg(ir)
    bc_sites, region_of_bb = _find_boundscheck_sites(ir)

    # Fail-closed immediately on try/catch or irreducible CFGs!
    if has_catch || !isempty(irred)
        reason = has_catch ? "try/catch CFG not modeled (fail-closed)" : "irreducible CFG not modeled (fail-closed)"
        for idx in 1:length(ir.stmts)
            st = ir.stmts.stmt[idx]
            if Meta.isexpr(st, :boundscheck) && !isempty(st.args) && st.args[1] === false
                file, line = _stmt_location(ir, idx)
                push!(obligations, VerificationObligation(
                    :boundscheck, :skipped, idx, file, line, "in-bounds access", "", String[reason]))
            end
        end
        if cmeta !== nothing && !audit_only
            for cl in cmeta.ensures
                push!(obligations, VerificationObligation(
                    :ensures, :skipped, 0, cl.file, cl.line, "`@ensures $(cl.expr_str)`", "", String[reason]))
            end
            if cmeta.modifies !== nothing
                push!(obligations, VerificationObligation(
                    :modifies, :skipped, 0, cmeta.file, cmeta.line, "`@modifies`", "", String[reason]))
            end
        end
        return VerificationReport(fname, m, argtypes, obligations, warnings, rcjulia_ok)
    end

    z3 = Z3Session(ctx.z3_path, ctx.timeout_ms)
    try
        am0 = "am_0"; ao0 = "ao_0"; al0 = "al_0"; ad0 = "ad_0"; data0 = "data_0"
        z3_send!(z3, "(declare-const $am0 (Array Int Int))")
        z3_send!(z3, "(declare-const $ao0 (Array Int Int))")
        z3_send!(z3, "(declare-const $al0 (Array Int Int))")
        z3_send!(z3, "(declare-const $ad0 (Array Int (Array Int Int)))")
        z3_send!(z3, "(declare-const $data0 (Array Int (Array Int Int)))")
        entry_heap = HeapState(am0, ao0, al0, ad0, data0)

        enc = SMTEncoder(
            z3, ctx, ir, "m", 0,
            Tuple{SymVal, String}[], Tuple{SymVal, String}[],
            Tuple{String, String, Int}[],
            SymVal[], SymVal[sym_unknown() for _ in 1:length(ir.stmts)],
            fill("false", nbb), fill("false", nbb), fill(entry_heap, nbb),
            Dict{Tuple{Int, Int}, String}(),
            entry_heap, loops, Dict(l.header => l for l in loops), irred, back_edges,
            bc_sites, region_of_bb, Tuple{Int, String, String, String}[],
            obligations,
            Tuple{String, String}[], Tuple{String, String, String}[], false, "false",
            false, String[], false, Tuple{Int, String, SymVal, HeapState}[],
            false, nothing, audit_only
        )

        arg_names = _make_arg_names(ir, m)
        for i in 1:length(ir.argtypes)
            if i == 1 && (cmeta === nothing || !cmeta.has_self_param)
                push!(enc.arg_vals, sym_unknown())
            else
                push!(enc.arg_vals, _make_sym_for_type!(enc, ir.argtypes[i], arg_names[i], entry_heap))
            end
        end

        if cmeta !== nothing && !isempty(cmeta.requires) && rcjulia_ok && f !== nothing
            pred_arg_ts = cmeta.has_self_param ? (typeof(f), argtypes...) : argtypes
            pred_svs = cmeta.has_self_param ? enc.arg_vals : enc.arg_vals[2:end]
            for cl in cmeta.requires
                p_expr, err = _encode_predicate_clause(enc, cl.pred_fn, pred_arg_ts, pred_svs, entry_heap, entry_heap)
                if p_expr !== nothing
                    z3_send!(z3, "(assert $p_expr)")
                else
                    push!(warnings, "could not encode `@requires $(cl.expr_str)`: $err")
                end
            end
        end

        _encode_cfg!(enc)
        if enc.cfg_unsupported
            reason = "unsupported CFG structure (fail-closed)"
            for idx in 1:length(ir.stmts)
                st = ir.stmts.stmt[idx]
                if Meta.isexpr(st, :boundscheck) && !isempty(st.args) && st.args[1] === false
                    file, line = _stmt_location(ir, idx)
                    push!(enc.obligations, VerificationObligation(
                        :boundscheck, :skipped, idx, file, line, "in-bounds access", "", String[reason]))
                end
            end
            if cmeta !== nothing && !audit_only
                for cl in cmeta.ensures
                    push!(enc.obligations, VerificationObligation(
                        :ensures, :skipped, 0, cl.file, cl.line, "`@ensures $(cl.expr_str)`", "", String[reason]))
                end
            end
            return VerificationReport(fname, m, argtypes, enc.obligations, warnings, rcjulia_ok)
        end

        _check_boundscheck_obligations!(enc)

        if cmeta !== nothing && !audit_only && f !== nothing
            _check_ensures_obligations!(enc, cmeta, argtypes, ret_t, f)
            _check_modifies_obligations!(enc, cmeta)
        end

        return VerificationReport(fname, m, argtypes, enc.obligations, warnings, rcjulia_ok)
    finally
        close(z3)
    end
end

function _verify_top(ctx::VerifyContext, @nospecialize(f), @nospecialize(argtypes::Tuple);
                     audit_only::Bool=false)
    fname = _callable_name(f)
    tt = Tuple{Core.Typeof(f), argtypes...}
    matches = Base._methods_by_ftype(tt, -1, ctx.world)
    irs = try
        _get_ircode(f, argtypes; world=ctx.world)
    catch e
        m = try which(f, argtypes) catch; nothing end
        return VerificationReport(fname, m, argtypes,
            VerificationObligation[VerificationObligation(
                :inference, :failed, 0, m === nothing ? :unknown : m.file, m === nothing ? 0 : Int(m.line),
                "IRCode inference", "", String[sprint(showerror, e)])],
            String[], true)
    end
    if isempty(irs)
        m = try which(f, argtypes) catch; nothing end
        return VerificationReport(fname, m, argtypes,
            VerificationObligation[VerificationObligation(
                :inference, :failed, 0, m === nothing ? :unknown : m.file, m === nothing ? 0 : Int(m.line),
                "IRCode inference", "", String["no matching IRCode returned"])],
            String[], true)
    end

    # Verify ALL matching specializations returned by `code_ircode` (never silently verify only the first!)
    if length(irs) == 1 && (matches === nothing || length(matches) <= 1)
        m = (matches !== nothing && length(matches) == 1) ? matches[1].method : (try which(f, argtypes) catch; nothing end)
        return _verify_single_ir(ctx, f, argtypes, m, irs[1].first::IRCode, irs[1].second, audit_only)
    end

    # Multi-method match (e.g. `verify(half, (Real,))`): verify every matching method and merge reports!
    all_obls = VerificationObligation[]
    all_warns = String[]
    all_rc_ok = true
    first_m = (matches !== nothing && !isempty(matches)) ? matches[1].method : nothing
    for (k, pair) in enumerate(irs)
        ir_k = pair.first
        ir_k isa IRCode || continue
        mk = try
            li = ir_k.debuginfo
            (isdefined(li, :def) && li.def isa Method) ? li.def::Method :
            (matches !== nothing && k <= length(matches) ? matches[k].method : nothing)
        catch
            nothing
        end
        sub = _verify_single_ir(ctx, f, argtypes, mk, ir_k, pair.second, audit_only)
        append!(all_obls, sub.obligations)
        append!(all_warns, sub.warnings)
        all_rc_ok &= sub.rcjulia_ok
    end
    return VerificationReport(fname, first_m, argtypes, all_obls, all_warns, all_rc_ok)
end

"""
    verify(f, argtypes::Tuple; timeout_ms=2000) -> VerificationReport

Statically verify `f(argtypes...)` against its `@contract` (if any), all callee
`@requires` obligations, and all `@inbounds` bounds-check obligations by encoding
Julia's typed SSA `IRCode` directly to SMT-LIB2 (`AUFLIA` with exact modular
two's-complement wraparound) and discharging queries in Z3. Returns a
`VerificationReport` with concrete Z3 counterexamples on failure.
"""
function verify(@nospecialize(f), @nospecialize(argtypes::Tuple);
                world::UInt=Base.get_world_counter(),
                timeout_ms::Int=2000)
    ctx = VerifyContext(; world=world, timeout_ms=timeout_ms)
    return _verify_top(ctx, f, argtypes; audit_only=false)
end

"""
    audit_inbounds(f, argtypes::Tuple; timeout_ms=2000) -> VerificationReport

Read-only `@inbounds` auditor: verifies every `@inbounds`-elided bounds check in
`f(argtypes...)` via Z3 without requiring `@contract` annotations, surfacing
concrete counterexamples and aliasing suggestions for unproved sites.
"""
function audit_inbounds(@nospecialize(f), @nospecialize(argtypes::Tuple);
                        world::UInt=Base.get_world_counter(),
                        timeout_ms::Int=2000)
    ctx = VerifyContext(; world=world, timeout_ms=timeout_ms)
    return _verify_top(ctx, f, argtypes; audit_only=true)
end
