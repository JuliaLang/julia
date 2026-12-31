# This file is a part of Julia. License is MIT: https://julialang.org/license

# Wave 5C Formalization Example: Untouched Base Core Modules
# (TOML, Expr/Meta/Syntax, Docs, Logging, Process/Cmd/Shell, StackTraces,
# Operators/Promotion/Missing, Char, CString/transcode, GenericMemory, Views/SubArray, Parsers)
#
# Demonstrates out-of-line `@contract` specifications (`Base.Experimental.Contracts`),
# static `verify(...)` auditing on real `Base` functions, and `Compiler.ContractsPass`
# `@boundscheck` folding, LLVM `boundserror` elimination, dual-CodeInstance handoff,
# aliasing discipline, and soundness/gap analysis across the Wave 5C domain:
#   - `base/operators.jl` (`cmp(::Integer, ::Integer)`)
#   - `base/genericmemory.jl` (`cmp(::Memory{UInt8}, ::Memory{UInt8})`)
#   - `base/parsers/floats.jl` & `base/parsers/ints.jl` (`mulsmall!`, `div5!`, `mulpow!`, `pow5table`, `digitvalue`, `overflowfailure`)
#   - `base/stacktraces.jl` (`remove_frames!`)
#   - `base/expr.jl` (`remove_linenums!`, `isequal_exprargs`)
#   - `base/toml/parser.jl` (`copyto_typed!`)
#   - `base/char.jl` (`ncodeunits`)
#   - `base/logging/ConsoleLogger.jl` (`termlength`)
#   - `base/strings/cstring.jl` (UTF-8 -> UTF-16 transcode kernel)
#   - `base/cmd.jl` & `base/process.jl` (FD redirect guard kernel)
#   - `base/subarray.jl` & `base/views.jl` (gather aliasing discipline kernel)
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave5_base_runtime_expr_toml.jl

using Test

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
# Part 1: Out-of-Line `@contract` Specifications on Real Wave 5C `Base` Methods
# ============================================================================

# base/operators.jl: cmp(::Integer, ::Integer) — unconditionally in {-1, 0, 1}
@contract Base.cmp(x::Integer, y::Integer) begin
    @ensures r -> -1 <= r <= 1
end

# base/genericmemory.jl: cmp(::Memory{UInt8}, ::Memory{UInt8}) — unconditionally in {-1, 0, 1}
@contract Base.cmp(a::Memory{UInt8}, b::Memory{UInt8}) begin
    @ensures r -> -1 <= r <= 1
end

# base/parsers/floats.jl: big-limb arithmetic length invariants
@contract Base.Parsers.mulsmall!(x::Vector{UInt64}, m::UInt64, a::UInt64) begin
    @ensures r -> length(r) >= length(x)
end

@contract Base.Parsers.div5!(x::Vector{UInt64}) begin
    @ensures r -> length(r) == length(x)
end

@contract Base.Parsers.mulpow!(x::Vector{UInt64}, b::Int, n::Int) begin
    @requires n >= 0
    @ensures r -> length(r) >= length(x)
end

# base/stacktraces.jl: remove_frames! never grows the stack trace
@contract Base.StackTraces.remove_frames!(stack::StackTraces.StackTrace, name::Symbol) begin
    @ensures r -> length(r) <= length(stack)
end

@contract Base.StackTraces.remove_frames!(stack::StackTraces.StackTrace, names::Vector{Symbol}) begin
    @ensures r -> length(r) <= length(stack)
end

# base/toml/parser.jl: copyto_typed! requires destination buffer >= source length
@contract Base.TOML.copyto_typed!(a::Vector{T}, b::Vector) where {T} begin
    @requires length(a) >= length(b)
end

# Documented-gap probes on real Wave 5C Base methods:
# base/char.jl: ncodeunits(::Char) — probes bitwise trailing_zeros range gap
@contract Base.ncodeunits(c::Char) begin
    @ensures r -> 1 <= r <= 4
end

# base/parsers/ints.jl: digitvalue — probes unsigned UInt8 return type gap
@contract Base.Parsers.digitvalue(b::Unsigned, base::Int) begin
    @requires 2 <= base <= 62
    @ensures r -> r >= 0
end

# base/logging/ConsoleLogger.jl: termlength — probes opaque String iterator accumulator gap
@contract Base.CoreLogging.termlength(str) begin
    @ensures r -> r >= 0
end

# base/parsers/floats.jl: pow5table — probes allocated Vector length constant propagation gap
@contract Base.Parsers.pow5table() begin
    @ensures r -> length(r) == 651
end

# ============================================================================
# Part 2: Zero-`@inbounds` Wave 5C Domain Kernels for `ContractsPass`
# ============================================================================

# 1. Modeled on `base/parsers/ints.jl:173` (`parsevalue` base check, fixing Bool base validation)
function wave5_check_parse_base(base::Int)
    (2 <= base && base <= 62) || throw(ArgumentError("invalid base: base must be 2 <= base <= 62"))
    return base
end
@contract wave5_check_parse_base(base::Int) begin
    @requires 2 <= base <= 62
    @ensures r -> 2 <= r <= 62
end

function wave5_proved_parse_base_caller(base::Int)
    if 2 <= base && base <= 62
        return wave5_check_parse_base(base)
    end
    return 10
end

function wave5_unproved_parse_base_caller(base::Int)
    return wave5_check_parse_base(base)
end

# 2. Modeled on `base/cmd.jl:663` & `base/process.jl:179` (`pipeline(cmd, fd => io)` / `_stdio_copy`)
# Guards negative/overflowing fd before converting 0-based POSIX fd to 1-based Julia slot!
function wave5_check_fd_slot(fd::Int)
    (0 <= fd && fd <= 1024) || throw(ArgumentError("invalid file descriptor"))
    return fd + 1
end
@contract wave5_check_fd_slot(fd::Int) begin
    @requires 0 <= fd <= 1024
    @ensures r -> 1 <= r <= 1025
end

function wave5_proved_fd_slot_caller(fd::Int)
    if 0 <= fd && fd <= 1024
        return wave5_check_fd_slot(fd)
    end
    return 1
end

function wave5_unproved_fd_slot_caller(fd::Int)
    return wave5_check_fd_slot(fd)
end

# 3. Modeled on `base/toml/parser.jl:874` (`copyto_typed!`) — zero `@inbounds`, length contract!
function wave5_toml_copyto_typed!(dst::Vector{Int64}, src::Vector{Any})
    for i in 1:length(src)
        dst[i] = src[i]::Int64
    end
    return dst
end
@contract wave5_toml_copyto_typed!(dst::Vector{Int64}, src::Vector{Any}) begin
    @requires length(dst) >= length(src)
end

function wave5_guarded_toml_copyto_typed!(dst::Vector{Int64}, src::Vector{Any})
    length(dst) >= length(src) || throw(ArgumentError("destination buffer too short"))
    return wave5_toml_copyto_typed!(dst, src)
end

# 4. Modeled on `base/parsers/floats.jl:197` (`scandigits`) — zero `@inbounds` byte-slice scan!
function wave5_scan_ascii_digits(buf::Vector{UInt8}, i::Int, j::Int)
    acc = UInt64(0)
    k = i
    while k <= j
        d = buf[k] - UInt8('0')
        d <= 0x09 || break
        acc = acc * UInt64(10) + UInt64(d)
        k += 1
    end
    return acc
end
@contract wave5_scan_ascii_digits(buf::Vector{UInt8}, i::Int, j::Int) begin
    @requires 1 <= i
    @requires j <= length(buf)
end

function wave5_guarded_scan_ascii_digits(buf::Vector{UInt8}, i::Int, j::Int)
    (1 <= i && j <= length(buf)) || throw(BoundsError(buf, i:j))
    return wave5_scan_ascii_digits(buf, i, j)
end

# 5. Modeled on `base/strings/cstring.jl:187` (`transcode(UInt16, ::Vector{UInt8})`) — zero `@inbounds`!
function wave5_transcode_ascii_u16!(dst::Vector{UInt16}, src::Vector{UInt8})
    for i in 1:length(src)
        dst[i] = UInt16(src[i])
    end
    return dst
end
@contract wave5_transcode_ascii_u16!(dst::Vector{UInt16}, src::Vector{UInt8}) begin
    @requires length(dst) >= length(src)
end

function wave5_guarded_transcode_ascii_u16!(dst::Vector{UInt16}, src::Vector{UInt8})
    length(dst) >= length(src) || throw(ArgumentError("output UTF-16 buffer too short"))
    return wave5_transcode_ascii_u16!(dst, src)
end

# 6. Modeled on `base/logging/ConsoleLogger.jl:92` (`termlength`) on byte buffer — zero `@inbounds`!
function wave5_termlength_bytes(buf::Vector{UInt8})
    n = 0
    in_esc = false
    for i in 1:length(buf)
        b = buf[i]
        if in_esc
            if b == UInt8('m')
                in_esc = false
            end
        else
            if b == 0x1b
                in_esc = true
            else
                n += 1
            end
        end
    end
    return n
end

# 7. Modeled on `base/subarray.jl` & `base/genericmemory.jl` — same-type Vector{Int} gather aliasing discipline!
function wave5_gather_subarray_aliased!(dst::Vector{Int}, src::Vector{Int}, idx::Vector{Int})
    for i in eachindex(dst, idx)
        dst[i] = src[idx[i]]
    end
    return dst
end
@contract wave5_gather_subarray_aliased!(dst::Vector{Int}, src::Vector{Int}, idx::Vector{Int}) begin
    @requires checkbounds(Bool, src, idx)
end

function wave5_gather_subarray_noalias!(dst::Vector{Int}, src::Vector{Int}, idx::Vector{Int})
    for i in eachindex(dst, idx)
        dst[i] = src[idx[i]]
    end
    return dst
end
@contract wave5_gather_subarray_noalias!(dst::Vector{Int}, src::Vector{Int}, idx::Vector{Int}) begin
    @requires checkbounds(Bool, src, idx)
    @requires !Base.mightalias(dst, idx)
end

# ============================================================================
# Verification & Pass Test Suite
# ============================================================================

@testset "Wave 5C: Base Runtime, Expr, TOML, Logging, Process, StackTraces, CString & Parsers Contracts" begin

    @testset "1. Proved out-of-line contracts & @boundschecks on real Base methods" begin
        # base/operators.jl: cmp(Int, Int) -> -1 <= r <= 1 proved unconditionally!
        st_cmp = count_statuses(verify(Base.cmp, (Int, Int)))
        @test st_cmp.total == 1 && st_cmp.proved == 1 && st_cmp.failed == 0 && st_cmp.needs == 0

        # base/genericmemory.jl: cmp(Memory{UInt8}, Memory{UInt8}) -> -1 <= r <= 1 proved!
        st_mcmp = count_statuses(verify(Base.cmp, (Memory{UInt8}, Memory{UInt8})))
        @test st_mcmp.total == 1 && st_mcmp.proved == 1 && st_mcmp.failed == 0

        # base/parsers/floats.jl: big-limb arithmetic length postconditions proved!
        st_ms = count_statuses(verify(Base.Parsers.mulsmall!, (Vector{UInt64}, UInt64, UInt64)))
        @test st_ms.total == 1 && st_ms.proved == 1 && st_ms.failed == 0

        st_d5 = count_statuses(verify(Base.Parsers.div5!, (Vector{UInt64},)))
        @test st_d5.total == 1 && st_d5.proved == 1 && st_d5.failed == 0

        st_mp = count_statuses(verify(Base.Parsers.mulpow!, (Vector{UInt64}, Int, Int)))
        @test st_mp.total == 1 && st_mp.proved == 1 && st_mp.failed == 0

        # base/stacktraces.jl: remove_frames! length monotonicity proved for Symbol and Vector{Symbol}!
        st_rf1 = count_statuses(verify(Base.StackTraces.remove_frames!, (StackTraces.StackTrace, Symbol)))
        @test st_rf1.total == 1 && st_rf1.proved == 1 && st_rf1.failed == 0

        st_rf2 = count_statuses(verify(Base.StackTraces.remove_frames!, (StackTraces.StackTrace, Vector{Symbol})))
        @test st_rf2.total == 1 && st_rf2.proved == 1 && st_rf2.failed == 0

        # base/expr.jl: remove_linenums!(Expr) internal @boundscheck proved!
        st_rl = count_statuses(verify(Base.remove_linenums!, (Expr,)))
        @test st_rl.total == 1 && st_rl.proved == 1 && st_rl.failed == 0
    end

    @testset "2. ContractsPass @boundscheck folding & LLVM boundserror elimination" begin
        # (a) wave5_termlength_bytes (1/1 boundscheck folded, 0 LLVM boundserror)
        tt_tl = (Vector{UInt8},)
        nat_tl, _ = code_ircode_verified(wave5_termlength_bytes, tt_tl; interp=Compiler.NativeInterpreter())
        con_tl, _ = code_ircode_verified(wave5_termlength_bytes, tt_tl; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_tl).bc_true == 1
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_tl).bc_true == 1
        else
            @test count_boundschecks(con_tl).bc_true == 0
            @test count_boundschecks(con_tl).bc_false == 1
            comp_tl = compile_verified(wave5_termlength_bytes, tt_tl; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_tl.mi, comp_tl.src)))
            @test invoke(wave5_termlength_bytes, comp_tl.ci, Vector{UInt8}(codeunits("\e[31mhi\e[0m"))) == 2
        end

        # (b) wave5_toml_copyto_typed! (2/2 boundschecks folded in unchecked entry, 0 LLVM boundserror)
        tt_tc = (Vector{Int64}, Vector{Any})
        pub_tc, _ = code_ircode_verified(wave5_toml_copyto_typed!, tt_tc; interp=ContractVerifyingInterpreter())
        unchk_tc, _ = code_ircode_unchecked(wave5_toml_copyto_typed!, tt_tc)
        if CHECK_BOUNDS_YES
            @test count_boundschecks(pub_tc).bc_true == 2
            @test count_boundschecks(unchk_tc).bc_true == 2
        else
            @test count_boundschecks(pub_tc).bc_true == 1
            @test count_boundschecks(pub_tc).bc_false == 1
            @test count_boundschecks(unchk_tc).bc_true == 0
            @test count_boundschecks(unchk_tc).bc_false == 2
            comp_unchk_tc = compile_unchecked(wave5_toml_copyto_typed!, tt_tc)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_unchk_tc.mi, comp_unchk_tc.src)))
        end
        interp_tc = ContractVerifyingInterpreter()
        ir_gtc, _ = code_ircode_verified(wave5_guarded_toml_copyto_typed!, tt_tc; interp=interp_tc)
        @test any(t -> t[1] === :wave5_toml_copyto_typed! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_gtc))
        @test interp_tc.stats.dual_entry_handoffs >= 1
        comp_gtc = compile_verified(wave5_guarded_toml_copyto_typed!, tt_tc; interp=ContractVerifyingInterpreter())
        @test invoke(wave5_guarded_toml_copyto_typed!, comp_gtc.ci, zeros(Int64, 3), Any[Int64(10), Int64(20), Int64(30)]) == Int64[10, 20, 30]
        @test_throws ArgumentError invoke(wave5_guarded_toml_copyto_typed!, comp_gtc.ci, zeros(Int64, 2), Any[Int64(1), Int64(2), Int64(3)])

        # (c) wave5_scan_ascii_digits (1/1 boundscheck folded in unchecked entry, 0 LLVM boundserror)
        tt_sd = (Vector{UInt8}, Int, Int)
        pub_sd, _ = code_ircode_verified(wave5_scan_ascii_digits, tt_sd; interp=ContractVerifyingInterpreter())
        unchk_sd, _ = code_ircode_unchecked(wave5_scan_ascii_digits, tt_sd)
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(pub_sd).bc_true == 1
            @test count_boundschecks(unchk_sd).bc_true == 0
            @test count_boundschecks(unchk_sd).bc_false == 1
            comp_unchk_sd = compile_unchecked(wave5_scan_ascii_digits, tt_sd)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_unchk_sd.mi, comp_unchk_sd.src)))
        end
        interp_sd = ContractVerifyingInterpreter()
        ir_gsd, _ = code_ircode_verified(wave5_guarded_scan_ascii_digits, tt_sd; interp=interp_sd)
        @test any(t -> t[1] === :wave5_scan_ascii_digits && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_gsd))
        @test interp_sd.stats.dual_entry_handoffs >= 1
        comp_gsd = compile_verified(wave5_guarded_scan_ascii_digits, tt_sd; interp=ContractVerifyingInterpreter())
        @test invoke(wave5_guarded_scan_ascii_digits, comp_gsd.ci, Vector{UInt8}(codeunits("x=429;")), 3, 5) == UInt64(429)
        @test_throws BoundsError invoke(wave5_guarded_scan_ascii_digits, comp_gsd.ci, Vector{UInt8}(codeunits("123")), 0, 3)

        # (d) wave5_transcode_ascii_u16! (2/2 boundschecks folded in unchecked entry, 0 LLVM boundserror)
        tt_tr = (Vector{UInt16}, Vector{UInt8})
        pub_tr, _ = code_ircode_verified(wave5_transcode_ascii_u16!, tt_tr; interp=ContractVerifyingInterpreter())
        unchk_tr, _ = code_ircode_unchecked(wave5_transcode_ascii_u16!, tt_tr)
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(pub_tr).bc_true == 1
            @test count_boundschecks(pub_tr).bc_false == 1
            @test count_boundschecks(unchk_tr).bc_true == 0
            @test count_boundschecks(unchk_tr).bc_false == 2
            comp_unchk_tr = compile_unchecked(wave5_transcode_ascii_u16!, tt_tr)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_unchk_tr.mi, comp_unchk_tr.src)))
        end
        interp_tr = ContractVerifyingInterpreter()
        ir_gtr, _ = code_ircode_verified(wave5_guarded_transcode_ascii_u16!, tt_tr; interp=interp_tr)
        @test any(t -> t[1] === :wave5_transcode_ascii_u16! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_gtr))
        comp_gtr = compile_verified(wave5_guarded_transcode_ascii_u16!, tt_tr; interp=ContractVerifyingInterpreter())
        @test invoke(wave5_guarded_transcode_ascii_u16!, comp_gtr.ci, zeros(UInt16, 3), UInt8[0x41, 0x42, 0x43]) == UInt16[0x0041, 0x0042, 0x0043]
        @test_throws ArgumentError invoke(wave5_guarded_transcode_ascii_u16!, comp_gtr.ci, zeros(UInt16, 1), UInt8[0x41, 0x42])

        # (e) Same-type Vector{Int} aliasing discipline: aliased keeps 1 check, noalias folds 3/3!
        tt_ga = (Vector{Int}, Vector{Int}, Vector{Int})
        ir_ga, _ = code_ircode_unchecked(wave5_gather_subarray_aliased!, tt_ga)
        ir_gn, _ = code_ircode_unchecked(wave5_gather_subarray_noalias!, tt_ga)
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(ir_ga).bc_true == 1
            @test count_boundschecks(ir_gn).bc_true == 0
            @test count_boundschecks(ir_gn).bc_false == 3
        end
    end

    @testset "3. Dual-CodeInstance handoff, guard pruning & :noub effects on parse base & fd slot guards" begin
        # (a) wave5_check_parse_base
        rep_pb = verify(wave5_check_parse_base, (Int,))
        @test count_statuses(rep_pb).proved == 1

        eff_pb = infer_effects_unchecked(wave5_check_parse_base, (Int,))
        @test eff_pb.noub === Compiler.ALWAYS_FALSE
        @test !Compiler.is_foldable(eff_pb)
        ir_pb_u, _ = code_ircode_unchecked(wave5_check_parse_base, (Int,))
        @test !any(s -> s isa Compiler.ReturnNode && !isdefined(s, :val), ir_pb_u.stmts.stmt)

        interp_pbc = ContractVerifyingInterpreter()
        ir_pbc, _ = code_ircode_verified(wave5_proved_parse_base_caller, (Int,); interp=interp_pbc)
        @test any(t -> t[1] === :wave5_check_parse_base && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_pbc))
        @test interp_pbc.stats.dual_entry_handoffs >= 1
        eff_pbc = infer_effects_verified(wave5_proved_parse_base_caller, (Int,); interp=ContractVerifyingInterpreter())
        @test Compiler.is_noub(eff_pbc) && Compiler.is_foldable(eff_pbc)

        comp_pbc = compile_verified(wave5_proved_parse_base_caller, (Int,); interp=ContractVerifyingInterpreter())
        @test invoke(wave5_proved_parse_base_caller, comp_pbc.ci, 16) == 16
        @test invoke(wave5_proved_parse_base_caller, comp_pbc.ci, 100) == 10
        @test invoke(wave5_proved_parse_base_caller, comp_pbc.ci, -5) == 10

        interp_upc = ContractVerifyingInterpreter()
        ir_upc, _ = code_ircode_verified(wave5_unproved_parse_base_caller, (Int,); interp=interp_upc)
        @test any(t -> t[1] === :wave5_check_parse_base && t[2] === ContractsCacheOwner(), invoked_targets(ir_upc))
        @test interp_upc.stats.dual_entry_handoffs == 0
        comp_upc = compile_verified(wave5_unproved_parse_base_caller, (Int,); interp=ContractVerifyingInterpreter())
        @test_throws ArgumentError invoke(wave5_unproved_parse_base_caller, comp_upc.ci, 100)
        @test_throws ArgumentError invoke(wave5_unproved_parse_base_caller, comp_upc.ci, 1)

        # (b) wave5_check_fd_slot
        rep_fd = verify(wave5_check_fd_slot, (Int,))
        @test count_statuses(rep_fd).proved == 1

        interp_fdc = ContractVerifyingInterpreter()
        ir_fdc, _ = code_ircode_verified(wave5_proved_fd_slot_caller, (Int,); interp=interp_fdc)
        @test any(t -> t[1] === :wave5_check_fd_slot && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_fdc))
        @test interp_fdc.stats.dual_entry_handoffs >= 1
        eff_fdc = infer_effects_verified(wave5_proved_fd_slot_caller, (Int,); interp=ContractVerifyingInterpreter())
        @test Compiler.is_noub(eff_fdc) && Compiler.is_foldable(eff_fdc)

        comp_fdc = compile_verified(wave5_proved_fd_slot_caller, (Int,); interp=ContractVerifyingInterpreter())
        @test invoke(wave5_proved_fd_slot_caller, comp_fdc.ci, 3) == 4
        @test invoke(wave5_proved_fd_slot_caller, comp_fdc.ci, -1) == 1

        comp_ufd = compile_verified(wave5_unproved_fd_slot_caller, (Int,); interp=ContractVerifyingInterpreter())
        @test_throws ArgumentError invoke(wave5_unproved_fd_slot_caller, comp_ufd.ci, -1)
    end

    @testset "4. Documented verifier gaps & soundness boundaries on Wave 5C Base methods" begin
        # Gap 1: Bitwise `trailing_zeros` / `reinterpret(UInt32, c)` range (`base/char.jl`)
        st_nc = count_statuses(verify(Base.ncodeunits, (Char,)))
        @test st_nc.total == 1 && st_nc.failed == 1

        # Gap 2: Unsigned return type (`UInt8`) in `Base.Parsers.digitvalue` (`base/parsers/ints.jl`)
        st_dv = count_statuses(verify(Base.Parsers.digitvalue, (UInt8, Int)))
        @test st_dv.total == 1 && st_dv.skipped == 1

        # Gap 3: Opaque String iterator accumulator & codeunit boundschecks (`base/logging/ConsoleLogger.jl`)
        st_tl = count_statuses(verify(Base.CoreLogging.termlength, (String,)))
        @test st_tl.failed == 1 && st_tl.skipped == 2

        # Gap 4: Allocated Vector length constant propagation (`base/parsers/floats.jl`)
        st_p5 = count_statuses(verify(Base.Parsers.pow5table, ()))
        @test st_p5.total == 1 && st_p5.failed == 1

        # Gap 5: Compound `isassigned` / `Vector{Any}` checks (`base/expr.jl`)
        st_ie = count_statuses(verify(Base.isequal_exprargs, (Vector{Any}, Vector{Any})))
        @test st_ie.total == 3 && st_ie.skipped == 3

        # Gap 6: Unchecked caller-maintained slice bounds (`base/parsers/ints.jl`)
        st_of = count_statuses(verify(Base.Parsers.overflowfailure, (Vector{UInt8}, Int, Int, Int)))
        @test st_of.total == 1 && st_of.failed == 1
    end

end

println("\nWave 5C contracts example completed successfully.")
