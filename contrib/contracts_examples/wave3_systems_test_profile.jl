# This file is a part of Julia. License is MIT: https://julialang.org/license
#
# Wave 3E Formalization Examples:
# Stdlibs: Sockets, UUIDs, Mmap, Profile, Test, Logging, FileWatching,
#          SharedArrays, Distributed, Artifacts, Libdl.
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave3_systems_test_profile.jl

using Test
using Random
using Sockets
using UUIDs
using Mmap
using Profile
using Logging
using FileWatching
using SharedArrays
using Distributed
using Artifacts
using Libdl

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

# ============================================================================
# Part 1: Out-of-Line `@contract` Specifications on Real Wave 3E Stdlib Methods
# ============================================================================

# --- Test ---
@contract Base.length(a::GenericArray) begin
    @ensures r -> r >= 0
end

@contract Base.getindex(a::GenericArray, i::Int) begin
    @requires 1 <= i <= length(a.a)
end

@contract Base.setindex!(a::GenericArray, x::Any, i::Int) begin
    @requires 1 <= i <= length(a.a)
end

@contract Test.get_alignment(_ts::Any, _depth::Int) begin
    @ensures r -> r == 0
end

# --- Profile & Profile.HeapSnapshot ---
@contract Profile.is_block_end(data::Any, i::Any) begin
    @requires 1 <= i <= length(data)
end

@contract Profile.group_data(data::Vector{T}, blocks::Vector{Profile.ProfileBlock}, pred::F) where {T<:Unsigned, F} begin
    @ensures r -> length(r) >= 0
end

@contract Base.length(n::Profile.HeapSnapshot.Edges) begin
    @ensures r -> r >= 0
end

@contract Base.length(n::Profile.HeapSnapshot.Nodes) begin
    @ensures r -> r >= 0
end

@contract Profile.HeapSnapshot._write_decimal_number(io::Any, x::Unsigned, digits_buf::Any) begin
    @requires length(digits_buf) >= 20
end

# --- Distributed ---
@contract Distributed.splitrange(firstIndex::Int, lastIndex::Int, np::Int) begin
    @requires np >= 1
    @requires lastIndex >= firstIndex - 1
    @ensures r -> length(r) >= 0
end

# --- FileWatching.Pidfile ---
@contract FileWatching.Pidfile._rand_filename(len::Int) begin
    @requires len >= 0
end

# --- Verifier-gap probes (documented below; Stage 1 skips or fails on bitwise / overflow / field-eq) ---
@contract UUIDs.uuid_version(u::UUID) begin
    @ensures r -> 0 <= r <= 15
end

@contract UUIDs.uuid4(rng::AbstractRNG) begin
    @ensures r -> (r.value >> 76) & 0xf == 4
end

@contract Sockets.ipv6_field(ip::IPv6, i::Any) begin
    @requires 0 <= i <= 7
    @ensures r -> 0 <= r <= 0xFFFF
end

@contract Sockets.islinklocaladdr(addr::IPv4) begin
    @ensures r -> r == ((addr.host & 0xFFFF0000) == 0xA9FE0000)
end

@contract Mmap.checked_add_offset(len::Integer, offset::Integer) begin
    @requires len >= 0
    @requires offset >= 0
    @ensures r -> r >= len
    @ensures r -> r >= offset
end

@contract Mmap.checked_bytesize(dims::Tuple, elsize::Integer) begin
    @requires elsize >= 0
    @ensures r -> r >= 0
end

@contract Mmap.page_aligned_region(ptr::Ptr, len::Integer) begin
    @requires len >= 0
    @ensures ((ap, al),) -> al >= len
end

@contract SharedArrays.range_1dim(S::SharedArray, pidx::Any) begin
    @requires 1 <= pidx <= length(S.pids)
    @ensures r -> length(r) >= 0
end

@contract Logging.min_enabled_level(logger::TestLogger) begin
    @ensures r -> r == logger.min_level
end

# ============================================================================
# Part 2: Verified Domain Kernels (Same-Module `@contract` + Dual-Entry Handoff)
# ============================================================================

module Wave3EKernels

using Base.Experimental.Contracts

# 1. Sockets: checked hextet access + loop sum (dual-entry handoff, ZERO `@inbounds`)
function read_hextet(hextets::Vector{UInt16}, idx::Int)
    return hextets[idx]
end
@contract read_hextet(hextets::Vector{UInt16}, idx::Int) begin
    @requires 1 <= idx <= length(hextets)
end

function checksum_hextets(hextets::Vector{UInt16})
    acc = UInt32(0)
    for i in eachindex(hextets)
        acc += UInt32(read_hextet(hextets, i))
    end
    return acc
end

# 2. Sockets: validated IPv4 quad writer (no `@inbounds`, length contract folds all 4 checks)
function write_ipv4_octets!(out::Vector{UInt8}, host::UInt32)
    out[1] = UInt8((host >> 24) & 0xff)
    out[2] = UInt8((host >> 16) & 0xff)
    out[3] = UInt8((host >> 8) & 0xff)
    out[4] = UInt8(host & 0xff)
    return out
end
@contract write_ipv4_octets!(out::Vector{UInt8}, host::UInt32) begin
    @requires length(out) >= 4
end

function guarded_write_ipv4_octets!(buf::Vector{UInt8}, host::UInt32)
    length(buf) >= 4 || throw(ArgumentError("buffer must have length >= 4"))
    return write_ipv4_octets!(buf, host)
end

# 3. Profile: fixed `is_block_end` (`i < 6`, fixing Profile.jl's `i < nmeta + 1 == 5` OOB bug)
const NMETA = 4
const META_OFFSET_SLEEPSTATE = 2

function safe_is_block_end(data::Vector{UInt64}, i::Int)
    i < NMETA + 2 && return false
    return data[i] == 0 && data[i - 1] == 0 && data[i - META_OFFSET_SLEEPSTATE] != 0
end
@contract safe_is_block_end(data::Vector{UInt64}, i::Int) begin
    @requires 1 <= i <= length(data)
end

function count_profile_blocks(data::Vector{UInt64})
    n = 0
    for i in eachindex(data)
        if safe_is_block_end(data, i)
            n += 1
        end
    end
    return n
end

# 4. Profile: verified profile sample gather by index map (mirrors Profile/Allocs lookup indexing)
function gather_profile_counts!(dst::Vector{Int}, counts::Vector{Int}, perm::Vector{Int})
    checkbounds(Bool, counts, perm) || throw(BoundsError(counts, perm))
    for i in eachindex(dst, perm)
        dst[i] = counts[perm[i]]
    end
    return dst
end
@contract gather_profile_counts!(dst::Vector{Int}, counts::Vector{Int}, perm::Vector{Int}) begin
    @requires checkbounds(Bool, counts, perm)
    @requires !Base.mightalias(dst, perm)
end

# 5. Mmap: overflow-free byte-range endpoint check + page-header padding (Stage-1 proved `@ensures` + handoff)
function checked_mmap_end(len::Int, offset::Int)
    len >= 0 || throw(ArgumentError("len must be >= 0"))
    offset >= 0 || throw(ArgumentError("offset must be >= 0"))
    len <= typemax(Int) - offset || throw(ArgumentError("len + offset overflows Int"))
    return len + offset
end
@contract checked_mmap_end(len::Int, offset::Int) begin
    @requires len >= 0
    @requires offset >= 0
    @requires len <= typemax(Int) - offset
    @ensures r -> r >= len
    @ensures r -> r >= offset
end

function checked_page_pad(len::Int)
    (len >= 0 && len <= 1_000_000_000) || throw(ArgumentError("len out of range"))
    return len + 4096
end
@contract checked_page_pad(len::Int) begin
    @requires len >= 0
    @requires len <= 1_000_000_000
    @ensures r -> r >= 4096
end

function validated_page_pad_caller(len::Int)
    if len >= 0 && len <= 1_000_000_000
        return checked_page_pad(len)
    end
    return 0
end

# 6. SharedArrays / Distributed: verified local partition fill without `@inbounds`
function fill_partition!(buf::Vector{Float64}, lo::Int, hi::Int, val::Float64)
    for i in lo:hi
        buf[i] = val
    end
    return buf
end
@contract fill_partition!(buf::Vector{Float64}, lo::Int, hi::Int, val::Float64) begin
    @requires 1 <= lo
    @requires hi <= length(buf)
end

function guarded_fill_partition!(buf::Vector{Float64}, lo::Int, hi::Int, val::Float64)
    (1 <= lo && hi <= length(buf)) || throw(BoundsError(buf, lo:hi))
    return fill_partition!(buf, lo, hi, val)
end

# 7. Test (GenericArray-style): checked elementwise copy with length contract
function copy_equal_len!(dst::Vector{Float64}, src::Vector{Float64})
    for i in 1:length(src)
        dst[i] = src[i]
    end
    return dst
end
@contract copy_equal_len!(dst::Vector{Float64}, src::Vector{Float64}) begin
    @requires length(dst) == length(src)
end

function guarded_copy_equal_len!(dst::Vector{Float64}, src::Vector{Float64})
    length(dst) == length(src) || throw(DimensionMismatch("length mismatch"))
    return copy_equal_len!(dst, src)
end

end # module Wave3EKernels

# ============================================================================
# Part 3: Automated Verification, Bounds-Check Folding & Execution Test Suite
# ============================================================================

@testset "Wave 3E Contracts Formalization (check_bounds=$(Base.JLOptions().check_bounds))" begin

    @testset "0. Hygiene: zero closure boxes in Wave3EKernels" begin
        @test isempty(Test.detect_closure_boxes(Wave3EKernels))
    end

    @testset "1. Direct stdlib `@contract` verification via `verify`" begin
        # Fully proved stdlib contracts
        proved_stdlib = [
            (Base.length, (GenericArray{Float64, 1},)),
            (Test.get_alignment, (Int, Int)),
            (Distributed.splitrange, (Int, Int, Int)),
            (Base.length, (Profile.HeapSnapshot.Edges,)),
            (Base.length, (Profile.HeapSnapshot.Nodes,)),
        ]
        total_stdlib_proved = 0
        for (f, tt) in proved_stdlib
            rep = verify(f, tt)
            @test rep.rcjulia_ok
            @test all(o -> o.status === :proved, rep.obligations)
            @test !isempty(rep.obligations)
            total_stdlib_proved += count(o -> o.status === :proved, rep.obligations)
        end
        @test total_stdlib_proved == 5

        # Partial proof + audit_inbounds on Profile.HeapSnapshot._write_decimal_number
        rep_dec = verify(Profile.HeapSnapshot._write_decimal_number, (IOBuffer, UInt64, Vector{UInt8}))
        @test count(o -> o.status === :proved, rep_dec.obligations) >= 1

        # `Profile.group_data`: proves `@ensures length(r) >= 0` while skipping low-level Memory copyto!
        rep_gd = verify(Profile.group_data, (Vector{UInt64}, Vector{Profile.ProfileBlock}, typeof(Returns(true))))
        @test count(o -> o.status === :proved && o.kind === :ensures, rep_gd.obligations) == 1
        @test count(o -> o.status === :failed, rep_gd.obligations) == 0

        # Documented Stage 1 verifier gaps (ensures skipped or failed, zero crashes)
        gap_targets = [
            (UUIDs.uuid_version, (UUID,)),
            (UUIDs.uuid4, (Random.Xoshiro,)),
            (Sockets.ipv6_field, (IPv6, Int)),
            (Sockets.islinklocaladdr, (IPv4,)),
            (Mmap.checked_add_offset, (Int, Int)),
            (Mmap.checked_bytesize, (Tuple{Int}, Int)),
            (Mmap.page_aligned_region, (Ptr{UInt8}, Int)),
            (SharedArrays.range_1dim, (SharedVector{Float64}, Int)),
            (Logging.min_enabled_level, (TestLogger,)),
        ]
        for (f, tt) in gap_targets
            rep = verify(f, tt)
            @test rep isa Compiler.ContractsVerifier.VerificationReport
        end
    end

    @testset "2. Public `ContractVerifyingInterpreter` folding on unmodified stdlib methods" begin
        stdlib_fold_targets = [
            (Sockets.parse, (Type{IPv4}, String), 2),
            (Sockets.parseipv6fields, (Vector{SubString{String}}, Int), 2),
            (Profile.strip_meta, (Vector{UInt64},), 4),
            (Profile.has_meta, (Vector{UInt64},), 2),
            (Profile.group_data, (Vector{UInt64}, Vector{Profile.ProfileBlock}, typeof(Returns(true))), 4),
            (Profile.get_task_ids, (Vector{UInt64}, Nothing), 2),
            (Profile.get_thread_ids, (Vector{UInt64}, Nothing), 2),
            (Profile.flatten, (Vector{UInt64}, Profile.LineInfoDict), 5),
            (Profile.maxstats, (Profile.StackFrameTree{StackTraces.StackFrame},), 1),
            (Profile.Allocs.parse_flat, (Type{StackTraces.StackFrame}, Vector{Profile.Allocs.Alloc}, Bool), 4),
            (Distributed.splitrange, (Int, Int, Int), 1),
            (Distributed.head_and_tail, (UnitRange{Int}, Int), 1),
            (Artifacts.split_artifact_slash, (String,), 1),
        ]

        total_folded = 0
        for (f, tt, expected_min_folded) in stdlib_fold_targets
            nat_ir, _ = code_ircode_verified(f, tt; interp=Compiler.NativeInterpreter())
            pub_ir, _ = code_ircode_verified(f, tt; interp=ContractVerifyingInterpreter())
            nc = count_boundschecks(nat_ir)
            pc = count_boundschecks(pub_ir)
            folded = nc.bc_true - pc.bc_true
            if CHECK_BOUNDS_YES
                @test folded == 0
            else
                @test folded >= expected_min_folded
                total_folded += folded
            end
        end
        if !CHECK_BOUNDS_YES
            @test total_folded >= 31
        end
    end

    @testset "3. Same-module Wave3EKernels: `verify`, unchecked folding & dual-entry handoff" begin
        # 3a. Sockets: `read_hextet` + `checksum_hextets`
        rep_rh = verify(Wave3EKernels.read_hextet, (Vector{UInt16}, Int))
        @test rep_rh.rcjulia_ok
        @test all(o -> o.status === :proved, rep_rh.obligations)

        unchk_rh, _ = code_ircode_unchecked(Wave3EKernels.read_hextet, (Vector{UInt16}, Int))
        c_rh = count_boundschecks(unchk_rh)
        if CHECK_BOUNDS_YES
            @test c_rh.bc_true == 1 && c_rh.bc_false == 0
        else
            @test c_rh.bc_true == 0 && c_rh.bc_false == 1
        end

        interp_cs = ContractVerifyingInterpreter()
        cs_ir, _ = code_ircode_verified(Wave3EKernels.checksum_hextets, (Vector{UInt16},); interp=interp_cs)
        @test any(t -> t[1] === :read_hextet && t[2] isa UncheckedContractCacheOwner, invoked_targets(cs_ir))
        @test interp_cs.stats.dual_entry_handoffs >= 1
        comp_cs = compile_verified(Wave3EKernels.checksum_hextets, (Vector{UInt16},); interp=ContractVerifyingInterpreter())
        @test invoke(Wave3EKernels.checksum_hextets, comp_cs.ci, UInt16[1, 2, 3, 4]) == UInt32(10)

        # Public safety preserved on `read_hextet`
        pub_rh = compile_verified(Wave3EKernels.read_hextet, (Vector{UInt16}, Int); interp=ContractVerifyingInterpreter())
        @test_throws BoundsError invoke(Wave3EKernels.read_hextet, pub_rh.ci, UInt16[1, 2], 5)

        # 3b. Sockets: `write_ipv4_octets!` + `guarded_write_ipv4_octets!`
        unchk_v4, _ = code_ircode_unchecked(Wave3EKernels.write_ipv4_octets!, (Vector{UInt8}, UInt32))
        c_v4 = count_boundschecks(unchk_v4)
        if CHECK_BOUNDS_YES
            @test c_v4.bc_true == 4 && c_v4.bc_false == 0
        else
            @test c_v4.bc_true == 0 && c_v4.bc_false == 4
        end
        interp_v4 = ContractVerifyingInterpreter()
        v4_ir, _ = code_ircode_verified(Wave3EKernels.guarded_write_ipv4_octets!, (Vector{UInt8}, UInt32); interp=interp_v4)
        @test any(t -> t[1] === :write_ipv4_octets! && t[2] isa UncheckedContractCacheOwner, invoked_targets(v4_ir))
        comp_v4 = compile_verified(Wave3EKernels.guarded_write_ipv4_octets!, (Vector{UInt8}, UInt32); interp=ContractVerifyingInterpreter())
        buf4 = Vector{UInt8}(undef, 4)
        @test invoke(Wave3EKernels.guarded_write_ipv4_octets!, comp_v4.ci, buf4, ip"127.0.0.1".host) == UInt8[127, 0, 0, 1]
        @test_throws ArgumentError invoke(Wave3EKernels.guarded_write_ipv4_octets!, comp_v4.ci, UInt8[0, 0], ip"127.0.0.1".host)

        # 3c. Profile: `safe_is_block_end` + `count_profile_blocks`
        interp_pb = ContractVerifyingInterpreter()
        pb_ir, _ = code_ircode_verified(Wave3EKernels.count_profile_blocks, (Vector{UInt64},); interp=interp_pb)
        @test any(t -> t[1] === :safe_is_block_end && t[2] isa UncheckedContractCacheOwner, invoked_targets(pb_ir))
        comp_pb = compile_verified(Wave3EKernels.count_profile_blocks, (Vector{UInt64},); interp=ContractVerifyingInterpreter())
        sample_bt = Profile.add_fake_meta(UInt64[0xdead, 0, 0xbeef, 0])
        @test invoke(Wave3EKernels.count_profile_blocks, comp_pb.ci, sample_bt) == 2
        # Guard against the i == 5 rogue-zero bug in Profile.is_block_end
        rogue_bt = UInt64[0xdead, 0xdead, 0xdead, 0, 0, 1, 0xf0f0f0f0, 100, 1, 0, 0]
        @test invoke(Wave3EKernels.count_profile_blocks, comp_pb.ci, rogue_bt) == 1

        # 3d. Profile: `gather_profile_counts!` (guarded + `!Base.mightalias`)
        tt_g = (Vector{Int}, Vector{Int}, Vector{Int})
        unchk_g, _ = code_ircode_unchecked(Wave3EKernels.gather_profile_counts!, tt_g)
        c_g = count_boundschecks(unchk_g)
        if CHECK_BOUNDS_YES
            @test c_g.bc_true == 3 && c_g.bc_false == 0
        else
            @test c_g.bc_true == 0 && c_g.bc_false == 3
            @test !any(t -> t[1] === :checkbounds, invoked_targets(unchk_g))
        end

        # 3e. Mmap: `checked_mmap_end` (`@ensures` proved) & `checked_page_pad` (`@ensures` + dual-entry handoff)
        rep_mm = verify(Wave3EKernels.checked_mmap_end, (Int, Int))
        @test rep_mm.rcjulia_ok
        @test count(o -> o.status === :proved && o.kind === :ensures, rep_mm.obligations) == 2
        @test all(o -> o.status === :proved, rep_mm.obligations)

        rep_pp = verify(Wave3EKernels.checked_page_pad, (Int,))
        @test rep_pp.rcjulia_ok
        @test count(o -> o.status === :proved && o.kind === :ensures, rep_pp.obligations) == 1
        interp_pp = ContractVerifyingInterpreter()
        pp_ir, _ = code_ircode_verified(Wave3EKernels.validated_page_pad_caller, (Int,); interp=interp_pp)
        @test any(t -> t[1] === :checked_page_pad && t[2] isa UncheckedContractCacheOwner, invoked_targets(pp_ir))
        comp_pp = compile_verified(Wave3EKernels.validated_page_pad_caller, (Int,); interp=ContractVerifyingInterpreter())
        @test invoke(Wave3EKernels.validated_page_pad_caller, comp_pp.ci, 128) == 4224
        @test invoke(Wave3EKernels.validated_page_pad_caller, comp_pp.ci, -5) == 0

        # 3f. SharedArrays / Distributed: `fill_partition!` + `guarded_fill_partition!`
        unchk_fp, _ = code_ircode_unchecked(Wave3EKernels.fill_partition!, (Vector{Float64}, Int, Int, Float64))
        c_fp = count_boundschecks(unchk_fp)
        if CHECK_BOUNDS_YES
            @test c_fp.bc_true == 1 && c_fp.bc_false == 0
        else
            @test c_fp.bc_true == 0 && c_fp.bc_false == 1
        end
        interp_fp = ContractVerifyingInterpreter()
        fp_ir, _ = code_ircode_verified(Wave3EKernels.guarded_fill_partition!, (Vector{Float64}, Int, Int, Float64); interp=interp_fp)
        @test any(t -> t[1] === :fill_partition! && t[2] isa UncheckedContractCacheOwner, invoked_targets(fp_ir))
        comp_fp = compile_verified(Wave3EKernels.guarded_fill_partition!, (Vector{Float64}, Int, Int, Float64); interp=ContractVerifyingInterpreter())
        buf = zeros(6)
        @test invoke(Wave3EKernels.guarded_fill_partition!, comp_fp.ci, buf, 2, 5, 3.5) == [0.0, 3.5, 3.5, 3.5, 3.5, 0.0]
        @test_throws BoundsError invoke(Wave3EKernels.guarded_fill_partition!, comp_fp.ci, buf, 0, 5, 3.5)

        # 3g. Test (GenericArray-style): `copy_equal_len!` + `guarded_copy_equal_len!`
        unchk_cp, _ = code_ircode_unchecked(Wave3EKernels.copy_equal_len!, (Vector{Float64}, Vector{Float64}))
        c_cp = count_boundschecks(unchk_cp)
        if CHECK_BOUNDS_YES
            @test c_cp.bc_true == 2 && c_cp.bc_false == 0
        else
            @test c_cp.bc_true == 0 && c_cp.bc_false == 2
        end
        interp_cp = ContractVerifyingInterpreter()
        cp_ir, _ = code_ircode_verified(Wave3EKernels.guarded_copy_equal_len!, (Vector{Float64}, Vector{Float64}); interp=interp_cp)
        @test any(t -> t[1] === :copy_equal_len! && t[2] isa UncheckedContractCacheOwner, invoked_targets(cp_ir))
        comp_cp = compile_verified(Wave3EKernels.guarded_copy_equal_len!, (Vector{Float64}, Vector{Float64}); interp=ContractVerifyingInterpreter())
        dst = zeros(4)
        @test invoke(Wave3EKernels.guarded_copy_equal_len!, comp_cp.ci, dst, [1.0, 2.0, 3.0, 4.0]) == [1.0, 2.0, 3.0, 4.0]
        @test_throws DimensionMismatch invoke(Wave3EKernels.guarded_copy_equal_len!, comp_cp.ci, dst, [1.0, 2.0])
    end

end

println("Wave 3E formalization suite completed successfully!")
