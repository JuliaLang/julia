# This file is a part of Julia. License is MIT: https://julialang.org/license

# Wave 4C Formalization Example: Base Broadcast, ReshapedArray, Views, ArrayMath,
#                                Reflection, StackTraces, Show, ErrorShow & Enums
#
# Demonstrates out-of-line `@contract` specifications (`Base.Experimental.Contracts`),
# static `verify(...)` auditing on real `Base` functions, and `Compiler.ContractsPass`
# `@boundscheck` folding, LLVM `boundserror` elimination, dual-CodeInstance handoff,
# and soundness/gap analysis across the Wave 4C domain:
#   - `base/broadcast.jl` (`Broadcast._bcs1`, `Broadcast.copyto!`, `Broadcast.chunkedcopyto!`,
#     `BitMaskedBitArray` `fill!`)
#   - `base/reshapedarray.jl` (`offset_if_vec`, `length(::ReshapedArray)`,
#     `getindex(::ReshapedArrayLF, ::Int)`, `_reshape_uncolon_computesize_nonempty`)
#   - `base/abstractarray.jl` / `base/abstractarraymath.jl` / `base/arraymath.jl`
#     (`hvncat_calcindex`, `_dim_stack_slice!`, `circshift!`, `rotl90`, `_reverse!`)
#   - `base/bitarray.jl` (`bitcount`)
#   - `base/show.jl` / `base/Enums.jl` / `base/stacktraces.jl`
#     (`show_hex`, `print_dec`, `_ansi_escape_end`, `@enum` range-checked constructors)
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave4_base_broadcast_reflect_show.jl

using Test
using Compiler

if !isdefined(Base.Experimental, :Contracts)
    Base.include(Base.Experimental, joinpath(@__DIR__, "..", "..", "base", "contracts.jl"))
end
Base.Experimental.Contracts.set_verifier_module!(Compiler.ContractsVerifier)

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

function count_statuses(rep)
    proved  = count(o -> o.status === :proved, rep.obligations)
    needs   = count(o -> o.status === :needs_precondition, rep.obligations)
    failed  = count(o -> o.status === :failed, rep.obligations)
    skipped = count(o -> o.status === :skipped, rep.obligations)
    return (; total=length(rep.obligations), proved, needs, failed, skipped)
end

# ============================================================================
# Part 1: Out-of-line `@contract` Specifications on Real `Base` Methods
# ============================================================================

# base/broadcast.jl: single-dimension broadcast shape consolidation
@contract Base.Broadcast._bcs1(a::Integer, b::Integer) begin
    @requires a >= 0
    @requires b >= 0
    @ensures r -> r >= 0
end

# base/reshapedarray.jl: offset adjustment for non-1D axes
@contract Base.offset_if_vec(i::Integer, axs::Tuple) begin
    @requires i >= 1
    @ensures r -> r >= 1
end

# base/reshapedarray.jl: length of ReshapedArray is always non-negative
@contract Base.length(A::Base.ReshapedArray) begin
    @ensures r -> r >= 0
end

# base/abstractarray.jl: hvncat linear index calculation (`@propagate_inbounds`)
# Without preconditions, 0/4 vector accesses prove; with this contract, all 4/4 prove!
@contract Base.hvncat_calcindex(
    offsets::Vector{Int},
    inneroffsets::Vector{Int},
    outdimsprod::NTuple{N, Int},
    nd::Int
) where {N} begin
    @requires 1 <= nd <= N
    @requires length(offsets) >= nd
    @requires length(inneroffsets) >= nd
end

# base/abstractarray.jl: strided slice copy inside `stack(...; dims=...)`
@contract Base._dim_stack_slice!(
    B::AbstractArray, x::Any, off::Int, before::Int, after::Int, stride::Int
) begin
    @requires off >= 1
    @requires before == 1
    @requires after >= 0
    @requires stride >= 1
    @requires off + (after - 1) * stride <= length(B)
    @requires length(x) >= after
end

# base/broadcast.jl: BitMaskedBitArray chunk-wise fill!
# Documents nested-field length gap (`B.parent.chunks` vs `B.mask.chunks`)
@contract Base.Broadcast.fill!(B::Base.Broadcast.BitMaskedBitArray, b::Bool) begin
    @requires length(B.parent.chunks) == length(B.mask.chunks)
    @ensures r -> r === B
end

# base/reshapedarray.jl: division in reshape with Colon (probing nonlinear divrem gap)
@contract Base._reshape_uncolon_computesize_nonempty(len::Any, dims::Any, pr::Any) begin
    @requires len >= 0
    @requires pr >= 1
    @ensures r -> r >= 0
end

# base/bitarray.jl: bitcount — intentionally probes signed modular wraparound soundness
# (`n = (n + count_ones(Bc[i])) % T` wraps for signed `Int` if total bits exceed typemax(Int))
@contract Base.bitcount(Bc::Vector{UInt64}) begin
    @ensures r -> r >= 0
end

# base/show.jl: ANSI escape end scanner (probing Union{Nothing,Int} postcondition gap)
@contract Base._ansi_escape_end(str::Any, start::Any) begin
    @requires start >= 1
    @ensures r -> r === nothing || r >= start
end

# base/abstractarray.jl: in-place vector circshift returns its argument (probing === gap)
@contract Base.circshift!(a::AbstractVector, shift::Integer) begin
    @ensures r -> r === a
end

# ============================================================================
# Part 2: Zero-`@inbounds` Wave 4C Domain Kernels for `ContractsPass`
# ============================================================================

# Modeled on `base/broadcast.jl:1058` (`copyto!(dest, bc)`) — zero `@inbounds`!
function wave4_bcast_fma!(dst::Vector{Float64}, a::Vector{Float64}, b::Vector{Float64}, s::Float64)
    n = length(dst)
    (length(a) == n && length(b) == n) || throw(DimensionMismatch("lengths must match"))
    for i in 1:n
        dst[i] = a[i] * s + b[i]
    end
    return dst
end

# Modeled on `base/broadcast.jl:1294` (`fill!(::BitMaskedBitArray, true)`) — zero `@inbounds`!
function wave4_bit_mask_or!(dst::Vector{UInt64}, mask::Vector{UInt64})
    for i in eachindex(dst, mask)
        dst[i] = dst[i] | mask[i]
    end
    return dst
end

# Modeled on `base/arraymath.jl:120` (`_reverse!`) / `rot180` — zero `@inbounds`!
function wave4_reverse_copy!(dst::Vector{Float64}, src::Vector{Float64})
    n = length(src)
    length(dst) == n || throw(DimensionMismatch("lengths must match"))
    for i in 1:n
        dst[n - i + 1] = src[i]
    end
    return dst
end

# Modeled on `base/broadcast.jl` / `base/abstractarray.jl` indirect indexed gather — zero `@inbounds`!
function wave4_bcast_perm_gather!(dst::Vector{Float64}, src::Vector{Float64}, perm::Vector{Int})
    for i in eachindex(dst, perm)
        dst[i] = src[perm[i]]
    end
    return dst
end
@contract wave4_bcast_perm_gather!(dst::Vector{Float64}, src::Vector{Float64}, perm::Vector{Int}) begin
    @requires checkbounds(Bool, src, perm)
end

function wave4_guarded_bcast_gather!(dst::Vector{Float64}, src::Vector{Float64}, perm::Vector{Int})
    checkbounds(Bool, src, perm) || throw(BoundsError(src, perm))
    return wave4_bcast_perm_gather!(dst, src, perm)
end

# Modeled on `base/broadcast.jl:1027` (`broadcast_unalias`): same-type `Vector{Int}` gather
# Aliasing between `dst` and `idx` MUST block folding unless `!Base.mightalias(dst, idx)`!
function wave4_bcast_gather_aliased!(dst::Vector{Int}, src::Vector{Int}, idx::Vector{Int})
    for i in eachindex(dst, idx)
        dst[i] = src[idx[i]]
    end
    return dst
end
@contract wave4_bcast_gather_aliased!(dst::Vector{Int}, src::Vector{Int}, idx::Vector{Int}) begin
    @requires checkbounds(Bool, src, idx)
end

function wave4_bcast_gather_noalias!(dst::Vector{Int}, src::Vector{Int}, idx::Vector{Int})
    for i in eachindex(dst, idx)
        dst[i] = src[idx[i]]
    end
    return dst
end
@contract wave4_bcast_gather_noalias!(dst::Vector{Int}, src::Vector{Int}, idx::Vector{Int}) begin
    @requires checkbounds(Bool, src, idx)
    @requires !Base.mightalias(dst, idx)
end

# Modeled on `base/Enums.jl:213` (`@enum` contiguous-range membership test) -> dual-CI handoff!
function wave4_enum_checked(x::Int)
    (1 <= x <= 4) || throw(ArgumentError("invalid enum value"))
    return x
end
@contract wave4_enum_checked(x::Int) begin
    @requires 1 <= x <= 4
    @ensures r -> 1 <= r <= 4
end

function wave4_proved_enum_caller(x::Int)
    if 1 <= x <= 4
        return wave4_enum_checked(x)
    end
    return 1
end

function wave4_unproved_enum_caller(x::Int)
    return wave4_enum_checked(x)
end

# ============================================================================
# Verification & Pass Test Suite
# ============================================================================

@testset "Wave 4C: Broadcast, ReshapedArray, ArrayMath, Reflection, Show & Enums Contracts" begin

    @testset "1. Proved out-of-line contracts on real Base methods" begin
        # Base.Broadcast._bcs1(Int, Int): `@requires a >= 0; b >= 0` => `@ensures r -> r >= 0`
        st_bcs1 = count_statuses(verify(Base.Broadcast._bcs1, (Int, Int)))
        @test st_bcs1.total == 1 && st_bcs1.proved == 1 && st_bcs1.failed == 0

        # Base.offset_if_vec(Int, Tuple{OneTo, OneTo}): `@requires i >= 1` => `@ensures r -> r >= 1`
        st_oiv = count_statuses(verify(Base.offset_if_vec, (Int, Tuple{Base.OneTo{Int}, Base.OneTo{Int}})))
        @test st_oiv.total == 1 && st_oiv.proved == 1 && st_oiv.failed == 0

        # Base.length(::ReshapedArray): `@ensures r -> r >= 0`
        st_rlen = count_statuses(verify(Base.length, (Base.ReshapedArray{Float64, 2, Vector{Float64}, Tuple{}},)))
        @test st_rlen.total == 1 && st_rlen.proved == 1 && st_rlen.failed == 0

        # Base.hvncat_calcindex: all 4/4 vector @inbounds accesses proved via @contract!
        # (1 skipped obligation is the tuple indexing `outdimsprod[j - 1]`)
        st_hv = count_statuses(verify(Base.hvncat_calcindex, (Vector{Int}, Vector{Int}, Tuple{Int, Int}, Int)))
        @test st_hv.proved == 4 && st_hv.failed == 0 && st_hv.skipped == 1

        # Base.bitcount: loop `@inbounds Bc[i]` proved (1/1); postcondition `r >= 0` soundly fails
        st_bc = count_statuses(verify(Base.bitcount, (Vector{UInt64},)))
        @test st_bc.proved == 1 && st_bc.failed == 1

        # Base.Broadcast.chunkedcopyto!: proves 2/5 chunk accesses (`dc[i]` store & `dc[end]` load/store partial)
        BCNot = Base.Broadcast.Broadcasted{Nothing, Tuple{Base.OneTo{Int}}, typeof(~), Tuple{BitVector}}
        st_cc = count_statuses(verify(Base.Broadcast.chunkedcopyto!, (BitVector, BCNot)))
        @test st_cc.proved == 2 && st_cc.failed == 3
    end

    @testset "2. Soundness wins: verifier refuses unsafe @inbounds & cross-field invariants" begin
        # (a) Base.fill!(::BitMaskedBitArray, ::Bool): proves all 4/4 `Bc[i]` obligations on
        #     `B.parent.chunks`, but soundly refuses the 2 `Ic[i]` obligations on `B.mask.chunks`
        #     because nested-field length equality is not proved across `B.parent`/`B.mask`.
        st_bma = count_statuses(verify(Base.fill!, (Base.Broadcast.BitMaskedBitArray{1, 1}, Bool)))
        @test st_bma.proved == 4 && st_bma.failed == 2

        # (b) Base._dim_stack_slice!: proves `x[xi + j]` (1/4), soundly refuses nonlinear
        #     strided `B[off + j * stride]` and nested-loop accesses (3/4) without overflow proofs.
        st_ds = count_statuses(verify(Base._dim_stack_slice!, (Vector{Float64}, Vector{Float64}, Int, Int, Int, Int)))
        @test st_ds.proved == 1 && st_ds.failed == 3

        # (c) Base._reshape_uncolon_computesize_nonempty: soundly does not assume `divrem`
        #     quotient sign without division axioms.
        st_ru = count_statuses(verify(Base._reshape_uncolon_computesize_nonempty, (Int, Tuple{Int, Colon}, Int)))
        @test st_ru.proved == 0 && st_ru.failed == 1
    end

    @testset "3. ContractsPass @boundscheck folding & LLVM boundserror elimination" begin
        # (a) wave4_bcast_fma! (3/3 boundschecks folded via `eachindex(dst, a, b)`, 0 LLVM boundserror)
        tt_fma = (Vector{Float64}, Vector{Float64}, Vector{Float64}, Float64)
        nat_fma, _ = code_ircode_verified(wave4_bcast_fma!, tt_fma; interp=Compiler.NativeInterpreter())
        con_fma, _ = code_ircode_verified(wave4_bcast_fma!, tt_fma; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_fma).bc_true == 3
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_fma).bc_true == 3
        else
            @test count_boundschecks(con_fma).bc_true == 0
            @test count_boundschecks(con_fma).bc_false == 3
            comp_fma = compile_verified(wave4_bcast_fma!, tt_fma; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_fma.mi, comp_fma.src)))
            dst = zeros(3)
            @test invoke(wave4_bcast_fma!, comp_fma.ci, dst, [1.0, 2.0, 3.0], [10.0, 20.0, 30.0], 2.0) == [12.0, 24.0, 36.0]
        end

        # (b) wave4_bit_mask_or! (3/3 boundschecks folded via `eachindex(dst, mask)`, 0 LLVM boundserror)
        tt_bmo = (Vector{UInt64}, Vector{UInt64})
        nat_bmo, _ = code_ircode_verified(wave4_bit_mask_or!, tt_bmo; interp=Compiler.NativeInterpreter())
        con_bmo, _ = code_ircode_verified(wave4_bit_mask_or!, tt_bmo; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_bmo).bc_true == 3
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_bmo).bc_true == 3
        else
            @test count_boundschecks(con_bmo).bc_true == 0
            @test count_boundschecks(con_bmo).bc_false == 3
            comp_bmo = compile_verified(wave4_bit_mask_or!, tt_bmo; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_bmo.mi, comp_bmo.src)))
            d = UInt64[0x01, 0x02]
            @test invoke(wave4_bit_mask_or!, comp_bmo.ci, d, UInt64[0x10, 0x20]) == UInt64[0x11, 0x22]
        end

        # (c) wave4_reverse_copy! (2/2 boundschecks folded including `n - i + 1` affine index!)
        tt_rev = (Vector{Float64}, Vector{Float64})
        nat_rev, _ = code_ircode_verified(wave4_reverse_copy!, tt_rev; interp=Compiler.NativeInterpreter())
        con_rev, _ = code_ircode_verified(wave4_reverse_copy!, tt_rev; interp=ContractVerifyingInterpreter())
        @test count_boundschecks(nat_rev).bc_true == 2
        if CHECK_BOUNDS_YES
            @test count_boundschecks(con_rev).bc_true == 2
        else
            @test count_boundschecks(con_rev).bc_true == 0
            @test count_boundschecks(con_rev).bc_false == 2
            comp_rev = compile_verified(wave4_reverse_copy!, tt_rev; interp=ContractVerifyingInterpreter())
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_rev.mi, comp_rev.src)))
            dst = zeros(4)
            @test invoke(wave4_reverse_copy!, comp_rev.ci, dst, [1.0, 2.0, 3.0, 4.0]) == [4.0, 3.0, 2.0, 1.0]
        end

        # (d) wave4_bcast_perm_gather! — public keeps `src[perm[i]]` checked; unchecked folds 3/3;
        #     guarded caller proves precondition and hands off to UncheckedContractCacheOwner!
        tt_pg = (Vector{Float64}, Vector{Float64}, Vector{Int})
        pub_pg, _ = code_ircode_verified(wave4_bcast_perm_gather!, tt_pg; interp=ContractVerifyingInterpreter())
        unchk_pg, _ = code_ircode_unchecked(wave4_bcast_perm_gather!, tt_pg)
        if CHECK_BOUNDS_YES
            @test count_boundschecks(pub_pg).bc_true == 3
            @test count_boundschecks(unchk_pg).bc_true == 3
        else
            @test count_boundschecks(pub_pg).bc_true == 1
            @test count_boundschecks(pub_pg).bc_false == 2
            @test count_boundschecks(unchk_pg).bc_true == 0
            @test count_boundschecks(unchk_pg).bc_false == 3
            comp_unchk_pg = compile_unchecked(wave4_bcast_perm_gather!, tt_pg)
            @test !occursin("boundserror", lowercase(llvm_ir_for(comp_unchk_pg.mi, comp_unchk_pg.src)))
        end
        comp_pub_pg = compile_verified(wave4_bcast_perm_gather!, tt_pg; interp=ContractVerifyingInterpreter())
        @test_throws BoundsError invoke(wave4_bcast_perm_gather!, comp_pub_pg.ci, zeros(3), [10.0, 20.0], [1, 2, 99])

        interp_pg = ContractVerifyingInterpreter()
        ir_gpg, _ = code_ircode_verified(wave4_guarded_bcast_gather!, tt_pg; interp=interp_pg)
        @test any(t -> t[1] === :wave4_bcast_perm_gather! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_gpg))
        @test interp_pg.stats.dual_entry_handoffs >= 1
        comp_gpg = compile_verified(wave4_guarded_bcast_gather!, tt_pg; interp=ContractVerifyingInterpreter())
        buf = zeros(3)
        @test invoke(wave4_guarded_bcast_gather!, comp_gpg.ci, buf, [10.0, 20.0, 30.0], [3, 1, 2]) == [30.0, 10.0, 20.0]
        @test_throws BoundsError invoke(wave4_guarded_bcast_gather!, comp_gpg.ci, buf, [10.0, 20.0], [1, 2, 99])

        # (e) Broadcast aliasing discipline: same-type Vector{Int} gather keeps 1 check when aliased,
        #     folds 3/3 when `!Base.mightalias(dst, idx)` is established!
        tt_bg = (Vector{Int}, Vector{Int}, Vector{Int})
        ir_ba, _ = code_ircode_unchecked(wave4_bcast_gather_aliased!, tt_bg)
        ir_bn, _ = code_ircode_unchecked(wave4_bcast_gather_noalias!, tt_bg)
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(ir_ba).bc_true == 1
            @test count_boundschecks(ir_bn).bc_true == 0
            @test count_boundschecks(ir_bn).bc_false == 3
        end
    end

    @testset "4. Dual-CodeInstance handoff, guard pruning & :noub effects on wave4_enum_checked" begin
        st_ec = count_statuses(verify(wave4_enum_checked, (Int,)))
        @test st_ec.total == 1 && st_ec.proved == 1

        # Unchecked CI has noub === ALWAYS_FALSE and prunes `(1 <= x <= 4) || throw(...)`
        eff_unchk = infer_effects_unchecked(wave4_enum_checked, (Int,))
        @test eff_unchk.noub === Compiler.ALWAYS_FALSE
        @test !Compiler.is_foldable(eff_unchk)
        ir_unchk, _ = code_ircode_unchecked(wave4_enum_checked, (Int,))
        @test !any(s -> s isa Compiler.ReturnNode && !isdefined(s, :val), ir_unchk.stmts.stmt)

        # Proved caller hands off to UncheckedContractCacheOwner AND remains :noub + :foldable
        interp_pe = ContractVerifyingInterpreter()
        ir_pe, _ = code_ircode_verified(wave4_proved_enum_caller, (Int,); interp=interp_pe)
        @test any(t -> t[1] === :wave4_enum_checked && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_pe))
        @test interp_pe.stats.dual_entry_handoffs >= 1
        eff_pe = infer_effects_verified(wave4_proved_enum_caller, (Int,); interp=ContractVerifyingInterpreter())
        @test Compiler.is_noub(eff_pe) && Compiler.is_foldable(eff_pe)

        comp_pe = compile_verified(wave4_proved_enum_caller, (Int,); interp=ContractVerifyingInterpreter())
        @test invoke(wave4_proved_enum_caller, comp_pe.ci, 3) == 3
        @test invoke(wave4_proved_enum_caller, comp_pe.ci, 99) == 1

        # Unproved caller stays on public ContractsCacheOwner and throws ArgumentError on out-of-range
        interp_ue = ContractVerifyingInterpreter()
        ir_ue, _ = code_ircode_verified(wave4_unproved_enum_caller, (Int,); interp=interp_ue)
        @test any(t -> t[1] === :wave4_enum_checked && t[2] === ContractsCacheOwner(), invoked_targets(ir_ue))
        @test interp_ue.stats.dual_entry_handoffs == 0
        comp_ue = compile_verified(wave4_unproved_enum_caller, (Int,); interp=ContractVerifyingInterpreter())
        @test_throws ArgumentError invoke(wave4_unproved_enum_caller, comp_ue.ci, 99)
    end

    @testset "5. Documented verifier gaps on real Wave 4C Base functions" begin
        # Gap 1: Broadcasted / ReshapedArray wrapper axis-to-parent length propagation
        BCAdd = Base.Broadcast.Broadcasted{Nothing, Tuple{Base.OneTo{Int}}, typeof(+), Tuple{Vector{Float64}, Float64}}
        st_bcp = count_statuses(verify(Base.Broadcast.copyto!, (Vector{Float64}, BCAdd)))
        @test st_bcp.proved == 0 && st_bcp.failed == 4

        st_rsg = count_statuses(verify(Base.getindex, (Base.ReshapedArray{Float64, 2, Vector{Float64}, Tuple{}}, Int)))
        @test st_rsg.proved == 0 && st_rsg.failed == 2

        # Gap 2: IOBuffer `reserve_end!` capacity-to-`io.data` bounds propagation (`base/show.jl`)
        st_hex = count_statuses(verify(Base.show_hex, (IOBuffer, UInt64)))
        @test st_hex.total == 4 && st_hex.proved == 0 && st_hex.failed == 4

        st_dec = count_statuses(verify(Base.print_dec, (IOBuffer, UInt64, Bool)))
        @test st_dec.total == 1 && st_dec.proved == 0 && st_dec.failed == 1

        # Gap 3: Non-Stage-1 object-identity (`===`) and Union-return disjunction predicates
        st_cs = count_statuses(verify(Base.circshift!, (Vector{Int}, Int)))
        @test st_cs.skipped == 1

        st_ansi = count_statuses(verify(Base._ansi_escape_end, (String, Int)))
        @test st_ansi.skipped == 1
    end

end

println("\nWave 4C contracts example completed successfully.")
