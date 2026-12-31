# This file is a part of Julia. License is MIT: https://julialang.org/license

# Wave 4A Formalization Example: Base Loading, Precompilation, BinaryPlatforms,
# Env, Process, Cmd, Filesystem, Stat & SysInfo
#
# Demonstrates out-of-line `@contract` specifications (`Base.Experimental.Contracts`),
# static `verify(...)` auditing on real `Base` functions, and `Compiler.ContractsPass`
# `@boundscheck` folding, LLVM `boundserror` elimination, dual-CodeInstance handoff,
# aliasing discipline, and soundness/gap analysis across the Wave 4A domain:
#   - `base/file.jl` (`checkmode`)
#   - `base/filesystem.jl` (`bytesavailable`)
#   - `base/stat.jl` (`uperm`)
#   - `base/path.jl` (`normpath`, `splitext`, `relpath`)
#   - `base/process.jl` (`as_cpumask`, `_stdio_copy`)
#   - `base/cmd.jl` (`splitenv`)
#   - `base/binaryplatforms.jl` & `base/cpuid.jl` (`wordsize`, `platforms_match`, CPU feature scan)
#   - `base/loading.jl` (`sort_cachefile_candidates!`, `SHA1` byte packing)
#   - `base/precompilation.jl` (`_precompile_cache_bytes`)
#   - `base/sysinfo.jl` (`total_memory`, `cpu_summary` accumulation)
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave4_base_loading_sys.jl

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
# Part 1: Out-of-Line `@contract` Specifications on Real Wave 4A `Base` Methods
# ============================================================================

# base/file.jl: checkmode(mode::Integer) — unconditionally returns 0 <= mode <= 511
@contract Base.Filesystem.checkmode(mode::Integer) begin
    @ensures r -> 0 <= r <= 511
end

# base/loading.jl: sort_cachefile_candidates!(paths, pkgimages)
@contract Base.sort_cachefile_candidates!(paths::Vector{String}, pkgimages::Vector{Bool}) begin
    @requires length(paths) == length(pkgimages)
end

# base/filesystem.jl: bytesavailable(f::File) — probes Int64 subtraction overflow / max(0, ...)
@contract Base.Filesystem.bytesavailable(f::Base.Filesystem.File) begin
    @ensures r -> r >= 0
end

# base/precompilation.jl: _precompile_cache_bytes — probes opaque filesize & try/catch
@contract Base.Precompilation._precompile_cache_bytes(
    cf_jl::AbstractString,
    cf_so::Union{Nothing, AbstractString}
) begin
    @ensures r -> r >= 0
end

# base/stat.jl: uperm(st::StatStruct) — probes UInt8 return + bitwise `& 0x7` gap
@contract Base.Filesystem.uperm(st::Base.Filesystem.StatStruct) begin
    @ensures r -> 0 <= r <= 7
end

# base/sysinfo.jl: Sys.total_memory() — probes UInt64 return gap
@contract Base.Sys.total_memory() begin
    @ensures r -> r >= 0
end

# base/binaryplatforms.jl: wordsize(p::AbstractPlatform) — probes boolean `||` disjunction gap
@contract Base.BinaryPlatforms.wordsize(p::Base.BinaryPlatforms.AbstractPlatform) begin
    @ensures r -> r == 32 || r == 64
end

# base/process.jl: _stdio_copy(stdios, fd, replace) — probes Memory allocation length propagation
@contract Base._stdio_copy(stdios::Base.SpawnIOs, fd::Int, replace::Any) begin
    @requires fd >= 1
    @ensures r -> length(r) >= fd
end

# ============================================================================
# Part 2: Zero-`@inbounds` Wave 4A Domain Kernels for `ContractsPass`
# ============================================================================

# 1. Modeled on `base/file.jl:127` (`checkmode`) — guard pruning + dual-CodeInstance handoff
function wave4_checkmode(mode::Int)
    (0 <= mode && mode <= 511) || throw(ArgumentError("Mode must be between 0 and 511 = 0o777"))
    return mode
end
@contract wave4_checkmode(mode::Int) begin
    @requires 0 <= mode <= 511
    @ensures r -> 0 <= r <= 511
end

function wave4_proved_checkmode_caller(mode::Int)
    if 0 <= mode && mode <= 511
        return wave4_checkmode(mode)
    end
    return Int(0o644)
end

function wave4_unproved_checkmode_caller(mode::Int)
    return wave4_checkmode(mode)
end

# 2. Modeled on `base/process.jl:87` (`as_cpumask`) — zero `@inbounds`, fixes `cpus = [0]` OOB!
function wave4_fill_cpumask!(mask::Vector{Bool}, cpus::Vector{Int})
    for i in 1:length(cpus)
        mask[cpus[i]] = true
    end
    return mask
end
@contract wave4_fill_cpumask!(mask::Vector{Bool}, cpus::Vector{Int}) begin
    @requires checkbounds(Bool, mask, cpus)
end

function wave4_guarded_fill_cpumask!(mask::Vector{Bool}, cpus::Vector{Int})
    checkbounds(Bool, mask, cpus) || throw(BoundsError(mask, cpus))
    return wave4_fill_cpumask!(mask, cpus)
end

# 3. Modeled on `base/cpuid.jl:31` (`_featurebytes_to_isa`) — zero `@inbounds`!
function wave4_count_feature_bits(buf::Vector{UInt8})
    total = 0
    for i in 1:length(buf)
        b = buf[i]
        total += count_ones(b)
    end
    return total
end

# 4. Modeled on `base/sysinfo.jl:254` (`cpu_summary`) — safe on empty vector & Int64 sum, zero `@inbounds`!
function wave4_aggregate_cpu_speeds(speeds::Vector{Int64})
    acc = Int64(0)
    for i in 1:length(speeds)
        acc += speeds[i]
    end
    return isempty(speeds) ? Int64(0) : div(acc, length(speeds))
end

# 5. Modeled on `base/loading.jl:1501` (`sort_cachefile_candidates!`) — disjoint-type gather, zero `@inbounds`!
function wave4_permute_cache_scores!(dst::Vector{Float64}, scores::Vector{Float64}, perm::Vector{Int})
    for i in eachindex(dst, perm)
        dst[i] = scores[perm[i]]
    end
    return dst
end
@contract wave4_permute_cache_scores!(dst::Vector{Float64}, scores::Vector{Float64}, perm::Vector{Int}) begin
    @requires checkbounds(Bool, scores, perm)
end

function wave4_guarded_permute_cache_scores!(dst::Vector{Float64}, scores::Vector{Float64}, perm::Vector{Int})
    checkbounds(Bool, scores, perm) || throw(BoundsError(scores, perm))
    return wave4_permute_cache_scores!(dst, scores, perm)
end

# 6. Same-type `Vector{Int}` FD remap gather: aliasing MUST block folding unless `!Base.mightalias`!
function wave4_gather_fds_aliased!(dst::Vector{Int}, table::Vector{Int}, remap::Vector{Int})
    for i in eachindex(dst, remap)
        dst[i] = table[remap[i]]
    end
    return dst
end
@contract wave4_gather_fds_aliased!(dst::Vector{Int}, table::Vector{Int}, remap::Vector{Int}) begin
    @requires checkbounds(Bool, table, remap)
end

function wave4_gather_fds_noalias!(dst::Vector{Int}, table::Vector{Int}, remap::Vector{Int})
    for i in eachindex(dst, remap)
        dst[i] = table[remap[i]]
    end
    return dst
end
@contract wave4_gather_fds_noalias!(dst::Vector{Int}, table::Vector{Int}, remap::Vector{Int}) begin
    @requires checkbounds(Bool, table, remap)
    @requires !Base.mightalias(dst, remap)
end

# 7. Modeled on `base/loading.jl:127` (`SHA1` 20-byte digest copy) — constant-trip length contract!
function wave4_copy_sha1!(dst::Vector{UInt8}, src::Vector{UInt8})
    for i in 1:20
        dst[i] = src[i]
    end
    return dst
end
@contract wave4_copy_sha1!(dst::Vector{UInt8}, src::Vector{UInt8}) begin
    @requires length(dst) >= 20
    @requires length(src) >= 20
end

function wave4_guarded_copy_sha1!(dst::Vector{UInt8}, src::Vector{UInt8})
    (length(dst) >= 20 && length(src) >= 20) || throw(ArgumentError("SHA1 buffer must have at least 20 bytes"))
    return wave4_copy_sha1!(dst, src)
end

# ============================================================================
# Verification & Pass Test Suite
# ============================================================================

@testset "Wave 4A: Base Loading, BinaryPlatforms, Env, Process, Filesystem & SysInfo Contracts" begin

    @testset "1. Proved out-of-line contracts & @boundschecks on real Base methods" begin
        # Base.Filesystem.checkmode(Int): `@ensures r -> 0 <= r <= 511` proved unconditionally!
        st_cm = count_statuses(verify(Base.Filesystem.checkmode, (Int,)))
        @test st_cm.total == 1 && st_cm.proved == 1 && st_cm.failed == 0 && st_cm.needs == 0

        # Base.as_cpumask(Vector{UInt16}): all 4 inlined `maximum(cpus)` @boundschecks proved!
        st_cpu = count_statuses(verify(Base.as_cpumask, (Vector{UInt16},)))
        @test st_cpu.total == 4 && st_cpu.proved == 4 && st_cpu.failed == 0

        # Base.sort_cachefile_candidates!: proves 3/4 boundschecks (range & `paths` broadcast);
        # 4th is a documented gap on broadcast-allocated output vector length propagation.
        st_scc = count_statuses(verify(Base.sort_cachefile_candidates!, (Vector{String}, Vector{Bool})))
        @test st_scc.proved == 3 && st_scc.failed == 1

        # Base.Filesystem.normpath(String): proves 1 vector boundscheck (`parts[1]` inside
        # `while !isempty(parts)`), skips 4 compound Memory/boot.jl checks.
        st_np = count_statuses(verify(Base.Filesystem.normpath, (String,)))
        @test st_np.proved == 1 && st_np.skipped == 4 && st_np.failed == 0
    end

    @testset "2. ContractsPass @boundscheck folding & LLVM boundserror elimination" begin
        # (a) wave4_count_feature_bits (1/1 boundscheck folded, 0 LLVM boundserror)
        tt_fb = (Vector{UInt8},)
        nat_fb, _ = code_ircode_verified(wave4_count_feature_bits, tt_fb; interp=Compiler.NativeInterpreter())
        con_fb, _ = code_ircode_verified(wave4_count_feature_bits, tt_fb; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_fb).bc_true == 1
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_fb).bc_true == 1
        else
            @test count_boundschecks(con_fb).bc_true == 0
            @test count_boundschecks(con_fb).bc_false == 1
            comp_fb = compile_verified(wave4_count_feature_bits, tt_fb; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_fb.mi, comp_fb.src)))
            @test invoke(wave4_count_feature_bits, comp_fb.ci, UInt8[0x0f, 0x80, 0x00]) == 5
        end

        # (b) wave4_aggregate_cpu_speeds (1/1 boundscheck folded, 0 LLVM boundserror)
        tt_cs = (Vector{Int64},)
        nat_cs, _ = code_ircode_verified(wave4_aggregate_cpu_speeds, tt_cs; interp=Compiler.NativeInterpreter())
        con_cs, _ = code_ircode_verified(wave4_aggregate_cpu_speeds, tt_cs; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_cs).bc_true == 1
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_cs).bc_true == 1
        else
            @test count_boundschecks(con_cs).bc_true == 0
            @test count_boundschecks(con_cs).bc_false == 1
            comp_cs = compile_verified(wave4_aggregate_cpu_speeds, tt_cs; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_cs.mi, comp_cs.src)))
            @test invoke(wave4_aggregate_cpu_speeds, comp_cs.ci, Int64[2400, 3600, 3000]) == 3000
            @test invoke(wave4_aggregate_cpu_speeds, comp_cs.ci, Int64[]) == 0
        end

        # (c) wave4_fill_cpumask! — public keeps mask[cpus[i]] checked, unchecked folds 2/2!
        tt_cm = (Vector{Bool}, Vector{Int})
        pub_cm, _ = code_ircode_verified(wave4_fill_cpumask!, tt_cm; interp=ContractVerifyingInterpreter())
        unchk_cm, _ = code_ircode_unchecked(wave4_fill_cpumask!, tt_cm)
        if CHECK_BOUNDS_YES
            @test count_boundschecks(pub_cm).bc_true == 2
            @test count_boundschecks(unchk_cm).bc_true == 2
        else
            @test count_boundschecks(pub_cm).bc_true == 1
            @test count_boundschecks(pub_cm).bc_false == 1
            @test count_boundschecks(unchk_cm).bc_true == 0
            @test count_boundschecks(unchk_cm).bc_false == 2
            comp_unchk_cm = compile_unchecked(wave4_fill_cpumask!, tt_cm)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_unchk_cm.mi, comp_unchk_cm.src)))
        end
        comp_pub_cm = compile_verified(wave4_fill_cpumask!, tt_cm; interp=ContractVerifyingInterpreter())
        @test_throws BoundsError invoke(wave4_fill_cpumask!, comp_pub_cm.ci, falses(4) |> Vector{Bool}, [0])
        @test_throws BoundsError invoke(wave4_fill_cpumask!, comp_pub_cm.ci, falses(4) |> Vector{Bool}, [5])

        interp_cm = ContractVerifyingInterpreter()
        ir_gcm, _ = code_ircode_verified(wave4_guarded_fill_cpumask!, tt_cm; interp=interp_cm)
        @test any(t -> t[1] === :wave4_fill_cpumask! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_gcm))
        @test interp_cm.stats.dual_entry_handoffs >= 1
        comp_gcm = compile_verified(wave4_guarded_fill_cpumask!, tt_cm; interp=ContractVerifyingInterpreter())
        m_out = fill(false, 4)
        @test invoke(wave4_guarded_fill_cpumask!, comp_gcm.ci, m_out, [1, 3]) == [true, false, true, false]
        @test_throws BoundsError invoke(wave4_guarded_fill_cpumask!, comp_gcm.ci, fill(false, 4), [0])

        # (d) wave4_permute_cache_scores! — disjoint-type gather folds 3/3 in unchecked entry!
        tt_ps = (Vector{Float64}, Vector{Float64}, Vector{Int})
        pub_ps, _ = code_ircode_verified(wave4_permute_cache_scores!, tt_ps; interp=ContractVerifyingInterpreter())
        unchk_ps, _ = code_ircode_unchecked(wave4_permute_cache_scores!, tt_ps)
        if CHECK_BOUNDS_YES
            @test count_boundschecks(pub_ps).bc_true == 3
            @test count_boundschecks(unchk_ps).bc_true == 3
        else
            @test count_boundschecks(pub_ps).bc_true == 1
            @test count_boundschecks(pub_ps).bc_false == 2
            @test count_boundschecks(unchk_ps).bc_true == 0
            @test count_boundschecks(unchk_ps).bc_false == 3
            comp_unchk_ps = compile_unchecked(wave4_permute_cache_scores!, tt_ps)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_unchk_ps.mi, comp_unchk_ps.src)))
        end
        interp_ps = ContractVerifyingInterpreter()
        ir_gps, _ = code_ircode_verified(wave4_guarded_permute_cache_scores!, tt_ps; interp=interp_ps)
        @test any(t -> t[1] === :wave4_permute_cache_scores! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_gps))
        @test interp_ps.stats.dual_entry_handoffs >= 1
        comp_gps = compile_verified(wave4_guarded_permute_cache_scores!, tt_ps; interp=ContractVerifyingInterpreter())
        @test invoke(wave4_guarded_permute_cache_scores!, comp_gps.ci, zeros(3), [10.0, 20.0, 30.0], [3, 1, 2]) == [30.0, 10.0, 20.0]
        @test_throws BoundsError invoke(wave4_guarded_permute_cache_scores!, comp_gps.ci, zeros(3), [10.0, 20.0], [1, 2, 9])

        # (e) Same-type Vector{Int} aliasing discipline: aliased keeps 1 check, noalias folds 3/3!
        tt_fd = (Vector{Int}, Vector{Int}, Vector{Int})
        ir_fa, _ = code_ircode_unchecked(wave4_gather_fds_aliased!, tt_fd)
        ir_fn, _ = code_ircode_unchecked(wave4_gather_fds_noalias!, tt_fd)
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(ir_fa).bc_true == 1
            @test count_boundschecks(ir_fn).bc_true == 0
            @test count_boundschecks(ir_fn).bc_false == 3
        end

        # (f) wave4_copy_sha1! — constant-trip 20-byte digest copy folds 2/2 under length contract!
        tt_sha = (Vector{UInt8}, Vector{UInt8})
        pub_sha, _ = code_ircode_verified(wave4_copy_sha1!, tt_sha; interp=ContractVerifyingInterpreter())
        unchk_sha, _ = code_ircode_unchecked(wave4_copy_sha1!, tt_sha)
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(pub_sha).bc_true == 2
            @test count_boundschecks(unchk_sha).bc_true == 0
            @test count_boundschecks(unchk_sha).bc_false == 2
            comp_unchk_sha = compile_unchecked(wave4_copy_sha1!, tt_sha)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_unchk_sha.mi, comp_unchk_sha.src)))
        end
        interp_sha = ContractVerifyingInterpreter()
        ir_gsha, _ = code_ircode_verified(wave4_guarded_copy_sha1!, tt_sha; interp=interp_sha)
        @test any(t -> t[1] === :wave4_copy_sha1! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_gsha))
        comp_gsha = compile_verified(wave4_guarded_copy_sha1!, tt_sha; interp=ContractVerifyingInterpreter())
        src_sha = UInt8.(1:20)
        dst_sha = zeros(UInt8, 20)
        @test invoke(wave4_guarded_copy_sha1!, comp_gsha.ci, dst_sha, src_sha) == src_sha
        @test_throws ArgumentError invoke(wave4_guarded_copy_sha1!, comp_gsha.ci, zeros(UInt8, 10), src_sha)
    end

    @testset "3. Dual-CodeInstance handoff, guard pruning & :noub effects on wave4_checkmode" begin
        rep_wcm = verify(wave4_checkmode, (Int,))
        @test count_statuses(rep_wcm).proved == 1

        # Unchecked CI has noub === ALWAYS_FALSE and prunes the throwing guard
        eff_unchk = infer_effects_unchecked(wave4_checkmode, (Int,))
        @test eff_unchk.noub === Compiler.ALWAYS_FALSE
        @test !Compiler.is_foldable(eff_unchk)
        ir_unchk, _ = code_ircode_unchecked(wave4_checkmode, (Int,))
        @test !any(s -> s isa Compiler.ReturnNode && !isdefined(s, :val), ir_unchk.stmts.stmt)

        # Proved caller hands off to UncheckedContractCacheOwner AND remains :noub + :foldable
        interp_pc = ContractVerifyingInterpreter()
        ir_pc, _ = code_ircode_verified(wave4_proved_checkmode_caller, (Int,); interp=interp_pc)
        @test any(t -> t[1] === :wave4_checkmode && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_pc))
        @test interp_pc.stats.dual_entry_handoffs >= 1
        eff_pc = infer_effects_verified(wave4_proved_checkmode_caller, (Int,); interp=ContractVerifyingInterpreter())
        @test Compiler.is_noub(eff_pc) && Compiler.is_foldable(eff_pc)

        comp_pc = compile_verified(wave4_proved_checkmode_caller, (Int,); interp=ContractVerifyingInterpreter())
        @test invoke(wave4_proved_checkmode_caller, comp_pc.ci, Int(0o755)) == Int(0o755)
        @test invoke(wave4_proved_checkmode_caller, comp_pc.ci, -1) == Int(0o644)
        @test invoke(wave4_proved_checkmode_caller, comp_pc.ci, Int(0o1000)) == Int(0o644)

        # Unproved caller stays on public ContractsCacheOwner and throws ArgumentError
        interp_uc = ContractVerifyingInterpreter()
        ir_uc, _ = code_ircode_verified(wave4_unproved_checkmode_caller, (Int,); interp=interp_uc)
        @test any(t -> t[1] === :wave4_checkmode && t[2] === ContractsCacheOwner(), invoked_targets(ir_uc))
        @test interp_uc.stats.dual_entry_handoffs == 0
        comp_uc = compile_verified(wave4_unproved_checkmode_caller, (Int,); interp=ContractVerifyingInterpreter())
        @test_throws ArgumentError invoke(wave4_unproved_checkmode_caller, comp_uc.ci, Int(0o1000))
        @test_throws ArgumentError invoke(wave4_unproved_checkmode_caller, comp_uc.ci, -1)
    end

    @testset "4. Documented verifier gaps & soundness boundaries on Wave 4A Base functions" begin
        # Gap 1: String codeunit & Memory compound `@boundscheck`s (`base/path.jl`, `base/cmd.jl`)
        st_se = count_statuses(verify(Base.Filesystem.splitext, (String,)))
        @test st_se.total > 0 && st_se.skipped == st_se.total
        st_sp = count_statuses(verify(Base.splitenv, (String,)))
        @test st_sp.total > 0 && st_sp.skipped == st_sp.total
        st_rp = count_statuses(verify(Base.Filesystem.relpath, (String, String)))
        @test st_rp.total > 0 && st_rp.skipped == st_rp.total

        # Gap 2: Unsigned return types & bitwise masks (`base/stat.jl`, `base/sysinfo.jl`)
        st_up = count_statuses(verify(Base.Filesystem.uperm, (Base.Filesystem.StatStruct,)))
        @test st_up.skipped == 1
        st_tm = count_statuses(verify(Base.Sys.total_memory, ()))
        @test st_tm.skipped == 1

        # Gap 3: Non-Stage-1 boolean disjunction (`||`) & Dict internal probe boundschecks (`base/binaryplatforms.jl`)
        st_ws = count_statuses(verify(Base.BinaryPlatforms.wordsize, (Base.BinaryPlatforms.Platform,)))
        @test st_ws.skipped >= 1 && st_ws.failed >= 1
        st_pm = count_statuses(verify(Base.BinaryPlatforms.platforms_match,
                                      (Base.BinaryPlatforms.Platform, Base.BinaryPlatforms.Platform)))
        @test st_pm.failed > 0 && st_pm.proved == 0

        # Gap 4: `Memory` allocation length propagation across `max` (`base/process.jl:179`)
        st_sc = count_statuses(verify(Base._stdio_copy, (Base.SpawnIOs, Int, Base.DevNull)))
        @test st_sc.failed == 1 && st_sc.skipped == 3

        # Gap 5: Opaque `filesize`/signed-subtraction & `try/catch` (`base/filesystem.jl`, `base/precompilation.jl`)
        st_ba = count_statuses(verify(Base.Filesystem.bytesavailable, (Base.Filesystem.File,)))
        @test st_ba.failed == 1
        st_cb = count_statuses(verify(Base.Precompilation._precompile_cache_bytes, (String, Nothing)))
        @test st_cb.failed == 1
    end

end

println("\nWave 4A contracts example completed successfully.")
