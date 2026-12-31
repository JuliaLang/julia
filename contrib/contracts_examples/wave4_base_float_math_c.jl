# This file is a part of Julia. License is MIT: https://julialang.org/license

# Wave 4D Formalization Example: Base Float, Math Special Functions, FastMath,
# Irrationals, TwicePrecision, RawBigFloats, Checked, Div & C/Pointer/RefPointer
#
# Demonstrates out-of-line `@contract` specifications (`Base.Experimental.Contracts`),
# static `verify(...)` auditing on real `Base` functions, and `Compiler.ContractsPass`
# `@boundscheck` folding, LLVM `boundserror` elimination, dual-CodeInstance handoff,
# and soundness/gap analysis across the Wave 4D domain:
#   - `base/checked.jl` (`Checked.checked_abs`, `checked_add`, `checked_sub`, `checked_div`)
#   - `base/div.jl` (`div(..., RoundDown)`, `div(..., RoundUp)`)
#   - `base/math.jl` (`clamp`, `clamp!`, `_evalpoly`, `exponent`)
#   - `base/special/log.jl`, `base/special/pi_remainders.jl` (`_log_ext`, `log_proc1`, `paynehanek`)
#   - `base/twiceprecision.jl` (`StepRangeLen` / `TwicePrecision` evaluation, `nbitslen`, `sumpair`)
#   - `base/rawbigfloats.jl` (`MPFR.reversed_index`, `MPFR.get_elem`, `MPFR.truncated`)
#   - `base/c.jl` (`containsnul`-style byte buffer scanning)
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave4_base_float_math_c.jl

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
# Part 1: Out-of-line `@contract` Specifications on Real Wave 4D `Base` Methods
# ============================================================================

# base/checked.jl: Checked.checked_abs(x::SignedInt)
# Throws OverflowError on typemin(T), so every returning path satisfies r >= 0!
@contract Base.Checked.checked_abs(x::Base.Checked.SignedInt) begin
    @ensures r -> r >= 0
end

# Contrast: base/int.jl `abs(x::Signed)` wraps at `typemin(Int) < 0`!
# The verifier MUST NOT falsely prove `r >= 0`.
@contract Base.abs(x::Signed) begin
    @ensures r -> r >= 0
end

# base/checked.jl: checked_add / checked_sub / checked_div (verifier gap probes)
@contract Base.Checked.checked_add(x::T, y::T) where {T<:Integer} begin
    @requires x >= 0
    @requires y >= 0
    @ensures r -> r >= x
end

@contract Base.Checked.checked_sub(x::T, y::T) where {T<:Integer} begin
    @requires x >= y
    @requires y >= 0
    @ensures r -> r >= 0
end

@contract Base.Checked.checked_div(x::T, y::T) where {T<:Integer} begin
    @requires x >= 0
    @requires y > 0
    @ensures r -> r >= 0
end

# base/math.jl / base/intfuncs.jl: clamp & clamp!
@contract Base.clamp(x::X, lo::L, hi::H) where {X, L, H} begin
    @requires lo <= hi
    @ensures r -> lo <= r <= hi
end

@contract Base.clamp!(x::AbstractArray, lo::Any, hi::Any) begin
    @ensures r -> r === x
end

# base/rawbigfloats.jl: MPFR.reversed_index(n, i) = n - i - 1
@contract Base.MPFR.reversed_index(n::Int, i::Int) begin
    @requires n >= 1
    @requires i >= 0
    @requires i < n
    @ensures r -> r >= 0
    @ensures r -> r < n
end

# base/div.jl: div(::BitSigned, ::BitSigned, ::typeof(RoundDown))
@contract Base.div(x::T, y::T, ::typeof(RoundDown)) where {T<:Base.BitSigned} begin
    @requires x >= 0
    @requires y > 0
    @ensures r -> r >= 0
end

# base/div.jl: div(::Unsigned, ::Unsigned, ::typeof(RoundDown))
@contract Base.div(x::T, y::T, ::typeof(RoundDown)) where {T<:Unsigned} begin
    @requires y > 0
    @ensures r -> r <= x
end

# base/twiceprecision.jl: nbitslen(len, offset) & sumpair(n)
@contract Base.nbitslen(len::Any, offset::Any) begin
    @requires len >= 0
    @ensures r -> r >= 0
end

@contract Base.sumpair(n::Integer) begin
    @requires n >= 0
    @ensures r -> r[1] >= 0
end

# ============================================================================
# Part 2: Zero-`@inbounds` Wave 4D Domain Kernels for `ContractsPass`
# ============================================================================

# (a) Modeled on `base/math.jl:90` (`_evalpoly` Horner loop, descending-power coeffs) — zero `@inbounds`!
function wave4_horner_eval(x::Float64, p::Vector{Float64})
    ex = p[1]
    for i in 2:length(p)
        ex = muladd(x, ex, p[i])
    end
    return ex
end
@contract wave4_horner_eval(x::Float64, p::Vector{Float64}) begin
    @requires length(p) >= 1
end

function wave4_guarded_horner_eval(x::Float64, p::Vector{Float64})
    length(p) >= 1 || throw(ArgumentError("polynomial coefficient vector must be non-empty"))
    return wave4_horner_eval(x, p)
end

# Reverse-StepRange Horner loop exactly matching `base/math.jl:90` (`(n-1):-1:1`) —
# documents verifier gap on descending `StepRange` induction bounds (while `p[n]` folds!).
function wave4_horner_rev(x::Float64, p::Vector{Float64})
    n = length(p)
    ex = p[n]
    for i in (n - 1):-1:1
        ex = muladd(x, ex, p[i])
    end
    return ex
end
@contract wave4_horner_rev(x::Float64, p::Vector{Float64}) begin
    @requires length(p) >= 1
end

# (b) Modeled on `base/twiceprecision.jl:460` (`StepRangeLen` `unsafe_getindex` fill) — zero `@inbounds`!
function wave4_twiceprec_fill!(dst::Vector{Float64}, ref_hi::Float64, ref_lo::Float64,
                               step_hi::Float64, step_lo::Float64, offset::Int)
    for i in 1:length(dst)
        u = i - offset
        shift_hi = u * step_hi
        shift_lo = u * step_lo
        x_hi, x_lo = Base.add12(ref_hi, shift_hi)
        dst[i] = x_hi + (x_lo + (shift_lo + ref_lo))
    end
    return dst
end

# (c) Modeled on `base/c.jl:94` (`containsnul` byte-buffer scan) — zero `@inbounds`!
function wave4_containsnul(buf::Vector{UInt8})
    for i in 1:length(buf)
        buf[i] == 0x00 && return true
    end
    return false
end

# (d) Modeled on `base/special/` table-driven lookup (disjoint Float64 table vs Int indices) — zero `@inbounds`!
function wave4_math_lut_gather!(dst::Vector{Float64}, lut::Vector{Float64}, slots::Vector{Int})
    for i in eachindex(dst, slots)
        dst[i] = lut[slots[i]]
    end
    return dst
end
@contract wave4_math_lut_gather!(dst::Vector{Float64}, lut::Vector{Float64}, slots::Vector{Int}) begin
    @requires checkbounds(Bool, lut, slots)
end

function wave4_guarded_math_lut_gather!(dst::Vector{Float64}, lut::Vector{Float64}, slots::Vector{Int})
    checkbounds(Bool, lut, slots) || throw(BoundsError(lut, slots))
    return wave4_math_lut_gather!(dst, lut, slots)
end

# (e) Same-type `Vector{Int}` LUT gather: aliasing between `dst` and `slots` MUST block folding
# unless `!Base.mightalias(dst, slots)` is guaranteed!
function wave4_int_lut_aliased!(dst::Vector{Int}, lut::Vector{Int}, slots::Vector{Int})
    for i in eachindex(dst, slots)
        dst[i] = lut[slots[i]]
    end
    return dst
end
@contract wave4_int_lut_aliased!(dst::Vector{Int}, lut::Vector{Int}, slots::Vector{Int}) begin
    @requires checkbounds(Bool, lut, slots)
end

function wave4_int_lut_noalias!(dst::Vector{Int}, lut::Vector{Int}, slots::Vector{Int})
    for i in eachindex(dst, slots)
        dst[i] = lut[slots[i]]
    end
    return dst
end
@contract wave4_int_lut_noalias!(dst::Vector{Int}, lut::Vector{Int}, slots::Vector{Int}) begin
    @requires checkbounds(Bool, lut, slots)
    @requires !Base.mightalias(dst, slots)
end

# (f) Guarded scalar `checked_abs`-style kernel -> dual-CodeInstance handoff, guard pruning & :noub!
function wave4_checked_nonneg_step(x::Int, lo::Int, hi::Int)
    lo <= hi || throw(ArgumentError("lo must be <= hi"))
    return x < lo ? lo : (x > hi ? hi : x)
end
@contract wave4_checked_nonneg_step(x::Int, lo::Int, hi::Int) begin
    @requires lo <= hi
    @ensures r -> lo <= r <= hi
end

function wave4_proved_step_caller(x::Int, lo::Int, hi::Int)
    if lo <= hi
        return wave4_checked_nonneg_step(x, lo, hi)
    end
    return lo
end

function wave4_unproved_step_caller(x::Int, lo::Int, hi::Int)
    return wave4_checked_nonneg_step(x, lo, hi)
end

# ============================================================================
# Part 3: Verification & ContractsPass Test Suite
# ============================================================================

@testset "Wave 4D: Base Float, Math Special, TwicePrecision, Checked, Div & C Contracts" begin

    @testset "1. Proved out-of-line contracts on real Wave 4D Base methods" begin
        # Base.Checked.checked_abs(Int): throws OverflowError on typemin(Int), so r >= 0 holds!
        rep_ca = verify(Base.Checked.checked_abs, (Int,))
        st_ca = count_statuses(rep_ca)
        @test st_ca.proved == 1 && st_ca.failed == 0 && st_ca.needs == 0

        # Base.clamp(Int, Int, Int): `@requires lo <= hi` => `@ensures r -> lo <= r <= hi`
        rep_cl = verify(Base.clamp, (Int, Int, Int))
        st_cl = count_statuses(rep_cl)
        @test st_cl.proved == 1 && st_cl.failed == 0 && st_cl.needs == 0

        # Base.clamp!(Vector{Float64}, Float64, Float64): both loop @boundschecks proved!
        rep_cl! = verify(Base.clamp!, (Vector{Float64}, Float64, Float64))
        st_cl! = count_statuses(rep_cl!)
        @test st_cl!.proved == 2 && st_cl!.failed == 0 && st_cl!.needs == 0

        # Base.MPFR.reversed_index(Int, Int): proves upper bound `r < n` (1/2); lower bound is Gap 5
        rep_ri = verify(Base.MPFR.reversed_index, (Int, Int))
        st_ri = count_statuses(rep_ri)
        @test st_ri.proved == 1 && st_ri.failed == 1
    end

    @testset "2. Soundness wins: verifier rejects unsafe two's-complement abs(typemin)" begin
        # Base.abs(Int): `abs(typemin(Int)) == typemin(Int) < 0` => `@ensures r -> r >= 0` is FALSE!
        # Verifier soundly refuses to prove it (contrast with `Base.Checked.checked_abs` above).
        rep_abs = verify(Base.abs, (Int,))
        st_abs = count_statuses(rep_abs)
        @test st_abs.proved == 0 && st_abs.failed == 1
        @test abs(typemin(Int)) < 0
    end

    @testset "3. ContractsPass @boundscheck folding & LLVM boundserror elimination" begin
        # (a) wave4_twiceprec_fill! (1/1 boundscheck folded, 0 LLVM boundserror)
        tt_tp = (Vector{Float64}, Float64, Float64, Float64, Float64, Int)
        nat_tp, _ = code_ircode_verified(wave4_twiceprec_fill!, tt_tp; interp=Compiler.NativeInterpreter())
        con_tp, _ = code_ircode_verified(wave4_twiceprec_fill!, tt_tp; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_tp).bc_true == 1
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_tp).bc_true == 1
        else
            @test count_boundschecks(con_tp).bc_true == 0
            @test count_boundschecks(con_tp).bc_false == 1
            comp_tp = compile_verified(wave4_twiceprec_fill!, tt_tp; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_tp.mi, comp_tp.src)))
            r = 0.0:0.1:0.3
            out = zeros(Float64, length(r))
            @test invoke(wave4_twiceprec_fill!, comp_tp.ci, out,
                         r.ref.hi, r.ref.lo, r.step.hi, r.step.lo, r.offset) == collect(r)
        end

        # (b) wave4_containsnul (1/1 boundscheck folded, 0 LLVM boundserror)
        tt_nul = (Vector{UInt8},)
        nat_nul, _ = code_ircode_verified(wave4_containsnul, tt_nul; interp=Compiler.NativeInterpreter())
        con_nul, _ = code_ircode_verified(wave4_containsnul, tt_nul; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_nul).bc_true == 1
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_nul).bc_true == 1
        else
            @test count_boundschecks(con_nul).bc_true == 0
            @test count_boundschecks(con_nul).bc_false == 1
            comp_nul = compile_verified(wave4_containsnul, tt_nul; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_nul.mi, comp_nul.src)))
            @test invoke(wave4_containsnul, comp_nul.ci, UInt8[0x41, 0x42, 0x00]) === true
            @test invoke(wave4_containsnul, comp_nul.ci, UInt8[0x41, 0x42, 0x43]) === false
        end

        # (c) wave4_horner_eval — public safety vs unchecked folding + guarded handoff
        tt_h = (Float64, Vector{Float64})
        pub_h, _ = code_ircode_verified(wave4_horner_eval, tt_h; interp=ContractVerifyingInterpreter())
        unchk_h, _ = code_ircode_unchecked(wave4_horner_eval, tt_h)
        if CHECK_BOUNDS_YES
            @test count_boundschecks(pub_h).bc_true == 2
            @test count_boundschecks(unchk_h).bc_true == 2
        else
            # Public entry MUST keep `p[n]` checked (empty vector throws BoundsError), while folding loop `p[i]`
            @test count_boundschecks(pub_h).bc_true == 1
            @test count_boundschecks(pub_h).bc_false == 1
            # Unchecked root under `@requires length(p) >= 1` folds ALL 2/2 and removes LLVM boundserror
            @test count_boundschecks(unchk_h).bc_true == 0
            @test count_boundschecks(unchk_h).bc_false == 2
            comp_uh = compile_unchecked(wave4_horner_eval, tt_h)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_uh.mi, comp_uh.src)))
        end
        comp_ph = compile_verified(wave4_horner_eval, tt_h; interp=ContractVerifyingInterpreter())
        @test_throws BoundsError invoke(wave4_horner_eval, comp_ph.ci, 2.0, Float64[])

        # Guarded caller proves `length(p) >= 1` and hands off to UncheckedContractCacheOwner!
        interp_gh = ContractVerifyingInterpreter()
        ir_gh, _ = code_ircode_verified(wave4_guarded_horner_eval, tt_h; interp=interp_gh)
        @test any(t -> t[1] === :wave4_horner_eval && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_gh))
        @test interp_gh.stats.dual_entry_handoffs >= 1
        comp_gh = compile_verified(wave4_guarded_horner_eval, tt_h; interp=ContractVerifyingInterpreter())
        # 3*2^2 + 2*2 + 1 == 17.0
        @test invoke(wave4_guarded_horner_eval, comp_gh.ci, 2.0, [3.0, 2.0, 1.0]) == 17.0
        @test_throws ArgumentError invoke(wave4_guarded_horner_eval, comp_gh.ci, 2.0, Float64[])

        # (d) wave4_math_lut_gather! — public safety vs unchecked 3/3 folding + guarded handoff
        tt_lg = (Vector{Float64}, Vector{Float64}, Vector{Int})
        pub_lg, _ = code_ircode_verified(wave4_math_lut_gather!, tt_lg; interp=ContractVerifyingInterpreter())
        unchk_lg, _ = code_ircode_unchecked(wave4_math_lut_gather!, tt_lg)
        if CHECK_BOUNDS_YES
            @test count_boundschecks(pub_lg).bc_true == 3
            @test count_boundschecks(unchk_lg).bc_true == 3
        else
            @test count_boundschecks(pub_lg).bc_true == 1
            @test count_boundschecks(pub_lg).bc_false == 2
            @test count_boundschecks(unchk_lg).bc_true == 0
            @test count_boundschecks(unchk_lg).bc_false == 3
            comp_ulg = compile_unchecked(wave4_math_lut_gather!, tt_lg)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_ulg.mi, comp_ulg.src)))
        end
        comp_plg = compile_verified(wave4_math_lut_gather!, tt_lg; interp=ContractVerifyingInterpreter())
        @test_throws BoundsError invoke(wave4_math_lut_gather!, comp_plg.ci, zeros(3), [0.0, 1.0], [1, 2, 99])

        interp_glg = ContractVerifyingInterpreter()
        ir_glg, _ = code_ircode_verified(wave4_guarded_math_lut_gather!, tt_lg; interp=interp_glg)
        @test any(t -> t[1] === :wave4_math_lut_gather! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_glg))
        @test interp_glg.stats.dual_entry_handoffs >= 1
        comp_glg = compile_verified(wave4_guarded_math_lut_gather!, tt_lg; interp=ContractVerifyingInterpreter())
        out_lg = zeros(3)
        @test invoke(wave4_guarded_math_lut_gather!, comp_glg.ci, out_lg, [0.0, 0.5, 1.0], [3, 1, 2]) == [1.0, 0.0, 0.5]
        @test_throws BoundsError invoke(wave4_guarded_math_lut_gather!, comp_glg.ci, out_lg, [0.0, 1.0], [1, 2, 99])

        # (e) Same-type Vector{Int} aliasing discipline: aliased keeps 1 check, noalias folds 3/3!
        tt_il = (Vector{Int}, Vector{Int}, Vector{Int})
        ir_ia, _ = code_ircode_unchecked(wave4_int_lut_aliased!, tt_il)
        ir_in, _ = code_ircode_unchecked(wave4_int_lut_noalias!, tt_il)
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(ir_ia).bc_true == 1
            @test count_boundschecks(ir_in).bc_true == 0
            @test count_boundschecks(ir_in).bc_false == 3
        end
    end

    @testset "4. Dual-CodeInstance handoff, guard pruning & :noub effects" begin
        rep_ws = verify(wave4_checked_nonneg_step, (Int, Int, Int))
        @test count_statuses(rep_ws).proved == 1

        # Unchecked CI has noub === ALWAYS_FALSE and prunes `lo <= hi || throw(...)`
        eff_unchk = infer_effects_unchecked(wave4_checked_nonneg_step, (Int, Int, Int))
        @test eff_unchk.noub === Compiler.ALWAYS_FALSE
        @test !Compiler.is_foldable(eff_unchk)
        ir_unchk, _ = code_ircode_unchecked(wave4_checked_nonneg_step, (Int, Int, Int))
        @test !any(s -> s isa Compiler.ReturnNode && !isdefined(s, :val), ir_unchk.stmts.stmt)

        # Proved caller hands off to UncheckedContractCacheOwner AND remains :noub + :foldable
        interp_ps = ContractVerifyingInterpreter()
        ir_ps, _ = code_ircode_verified(wave4_proved_step_caller, (Int, Int, Int); interp=interp_ps)
        @test any(t -> t[1] === :wave4_checked_nonneg_step && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_ps))
        @test interp_ps.stats.dual_entry_handoffs >= 1
        eff_ps = infer_effects_verified(wave4_proved_step_caller, (Int, Int, Int); interp=ContractVerifyingInterpreter())
        @test Compiler.is_noub(eff_ps) && Compiler.is_foldable(eff_ps)

        comp_ps = compile_verified(wave4_proved_step_caller, (Int, Int, Int); interp=ContractVerifyingInterpreter())
        @test invoke(wave4_proved_step_caller, comp_ps.ci, 15, 0, 10) == 10
        @test invoke(wave4_proved_step_caller, comp_ps.ci, -5, 0, 10) == 0
        @test invoke(wave4_proved_step_caller, comp_ps.ci, 5, 10, 0) == 10

        # Unproved caller stays on public ContractsCacheOwner and throws ArgumentError on lo > hi
        interp_us = ContractVerifyingInterpreter()
        ir_us, _ = code_ircode_verified(wave4_unproved_step_caller, (Int, Int, Int); interp=interp_us)
        @test any(t -> t[1] === :wave4_checked_nonneg_step && t[2] === ContractsCacheOwner(), invoked_targets(ir_us))
        @test interp_us.stats.dual_entry_handoffs == 0
        comp_us = compile_verified(wave4_unproved_step_caller, (Int, Int, Int); interp=ContractVerifyingInterpreter())
        @test_throws ArgumentError invoke(wave4_unproved_step_caller, comp_us.ci, 5, 10, 0)
    end

    @testset "5. Documented verifier gaps on real Wave 4D Base functions" begin
        # Gap 1: Checked-arithmetic intrinsics (`checked_sadd_int` / `checked_ssub_int` overflow flag)
        # and signed division (`sdiv_int` / `div(..., RoundDown)`) are not yet modeled as no-overflow
        st_cadd = count_statuses(verify(Base.Checked.checked_add, (Int, Int)))
        @test st_cadd.failed == 1
        st_csub = count_statuses(verify(Base.Checked.checked_sub, (Int, Int)))
        @test st_csub.failed == 1
        st_cdiv = count_statuses(verify(Base.Checked.checked_div, (Int, Int)))
        @test st_cdiv.failed == 1
        st_divd = count_statuses(verify(Base.div, (Int, Int, typeof(RoundDown))))
        @test st_divd.failed == 1

        # Gap 2: Narrow signed integers (`Int8`/`Int32`) and `UInt` comparisons/arithmetic are skipped
        st_ca32 = count_statuses(verify(Base.Checked.checked_abs, (Int32,)))
        @test st_ca32.skipped == 1
        st_divu = count_statuses(verify(Base.div, (UInt, UInt, typeof(RoundDown))))
        @test st_divu.skipped == 1

        # Gap 3: Tuple-table `@inbounds` lookups driven by bit-masked / float-exponent indices
        # (`base/special/log.jl`, `base/special/pi_remainders.jl`) are skipped
        st_le = count_statuses(verify(Base.Math._log_ext, (UInt64,)))
        @test st_le.total == 1 && st_le.skipped == 1
        st_lp = count_statuses(verify(Base.Math.log_proc1, (Float64, Float64, Float64, Float64, Val{:ℯ})))
        @test st_lp.total == 1 && st_lp.skipped == 1
        st_ph = count_statuses(verify(Base.Math.paynehanek, (Float64,)))
        @test st_ph.total == 6 && st_ph.skipped == 6

        # Gap 4: Struct-wrapped `BigFloatData` array indexing (`base/rawbigfloats.jl`) & bit-intrinsic bounds (`nbitslen`)
        st_tr = count_statuses(verify(Base.MPFR.truncated, (Type{UInt64}, Base.MPFR.BigFloatData{UInt64}, Int)))
        @test st_tr.total == 4 && st_tr.proved == 0 && st_tr.failed == 2 && st_tr.skipped == 2
        st_nb = count_statuses(verify(Base.nbitslen, (Int, Int)))
        @test st_nb.failed == 1

        # Gap 5: Tuple-return postconditions (`sumpair` -> `r[1] >= 0`) are skipped, and chained
        # subtraction `n - i - 1 >= 0` under `n >= 1 && 0 <= i < n` (`reversed_index`) is not yet proved
        st_sp = count_statuses(verify(Base.sumpair, (Int,)))
        @test st_sp.skipped == 1
        st_ri = count_statuses(verify(Base.MPFR.reversed_index, (Int, Int)))
        @test st_ri.proved == 1 && st_ri.failed == 1

        # Gap 6: Descending `StepRange` `(n - 1):-1:1` loop bounds (as in `base/math.jl:90` `_evalpoly`):
        # unchecked root folds `p[n]` under `@requires length(p) >= 1`, but retains the loop boundscheck
        if !CHECK_BOUNDS_YES
            unchk_hr, _ = code_ircode_unchecked(wave4_horner_rev, (Float64, Vector{Float64}))
            @test count_boundschecks(unchk_hr).bc_false == 1
            @test count_boundschecks(unchk_hr).bc_true == 1
        end
    end

end

println("\nWave 4D contracts example completed successfully.")
