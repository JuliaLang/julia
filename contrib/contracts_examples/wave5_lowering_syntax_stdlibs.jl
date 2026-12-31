# Wave 5F Deep Formalization Examples:
#   JuliaLowering, JuliaSyntax, REPL, Markdown, StyledStrings,
#   JuliaSyntaxHighlighting, NetworkOptions, Downloads, Future, LazyArtifacts
#
# Demonstrates out-of-line `@contract` specifications, `verify` / `@test_verified`,
# `audit_inbounds`, and `Compiler.ContractsPass` (`@boundscheck` folding, LLVM IR
# boundserror elimination, and same-`MethodInstance` dual-`CodeInstance` handoff)
# on real functions (distinct from Waves 3B, 3D, and 4E), plus contracted domain
# kernels directly formalizing invariants whose violations uncovered the Wave 5F
# bugs across lowering, syntax, highlighting, and stdlibs.
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave5_lowering_syntax_stdlibs.jl

using Test

if !isdefined(Base.Experimental, :Contracts)
    Base.include(Base.Experimental, joinpath(@__DIR__, "..", "..", "base", "contracts.jl"))
end
using Base.Experimental.Contracts
using Compiler
using Compiler.ContractsPass

using REPL
using Markdown
using StyledStrings
using JuliaSyntaxHighlighting
using NetworkOptions
using Downloads
using Future
using LazyArtifacts

const JS = Base.JuliaSyntax
const JL = Base.JuliaLowering
const CHECK_BOUNDS_YES = Base.JLOptions().check_bounds == 1

function _invoked_targets(ir::Compiler.IRCode)
    out = Tuple{Symbol, Any}[]
    for stmt in ir.stmts.stmt
        if Meta.isexpr(stmt, :invoke) && stmt.args[1] isa Core.CodeInstance
            ci = stmt.args[1]::Core.CodeInstance
            mi = Compiler.get_ci_mi(ci)
            fname = mi.def isa Method ? mi.def.name : :unknown
            push!(out, (fname, ci.owner))
        end
    end
    return out
end

# ============================================================================
# 1. Out-of-line `@contract` Specifications on Real Target Functions
# ============================================================================

# 1a. Real `JL.find_parameters_ind`: returned index is always in `0:length(exs)`.
@contract JL.find_parameters_ind(exs) begin
    @ensures r -> 0 <= r <= length(exs)
end

# 1b. Real `NetworkOptions.ssh_known_hosts_files`: returns a well-formed path vector.
@contract NetworkOptions.ssh_known_hosts_files() begin
    @ensures r -> length(r) >= 0
end

# 1c. Real `Future.copy!(::AbstractArray, ::AbstractArray)`: preserves valid non-negative length.
@contract Future.copy!(dst::AbstractArray, src::AbstractArray) begin
    @ensures r -> length(r) >= 0
end

# 1d. Real `Base.firstindex` / `Base.lastindex` on `JS.SourceFile` (distinct from TreeNode/GreenNode).
@contract Base.firstindex(source::JS.SourceFile) begin
    @ensures r -> r >= 0
end

# 1e. Real functions exposing concrete Stage 1 verifier gaps (documented in Section 4):
@contract JL.pos_req_args(argl::Vector{Base.Syntax}) begin
    @ensures r -> 0 <= length(r) <= length(argl)
end

@contract REPL.levenshtein(s1, s2) begin
    @ensures r -> r >= 0
end

@contract JS.first_byte(stream::JS.ParseStream) begin
    @ensures r -> r >= 1
end

@contract Downloads.grace_ms(grace::Real) begin
    @requires grace >= 0
    @ensures r -> r >= UInt64(0)
end

# ============================================================================
# 2. Contracted Domain Kernels Formalizing Wave 5F Bug Invariants
# ============================================================================

# 2a. Zero-initialized typevar usage gather mirroring `JL.select_used_typevars`
#     (directly prevents the uninitialized `BitVector(undef)` UB bug in desugaring.jl:2418;
#     caller zero-initializes `flags` before gathering referenced typevar indices).
function gather_used_typevars!(dest::Vector{UInt8}, flags::Vector{UInt8}, tv_indices::Vector{Int})
    for k in eachindex(dest, tv_indices)
        dest[k] = flags[tv_indices[k]]
    end
    return length(dest)
end
@contract gather_used_typevars!(dest::Vector{UInt8}, flags::Vector{UInt8}, tv_indices::Vector{Int}) begin
    @requires length(dest) == length(tv_indices)
    @requires checkbounds(Bool, flags, tv_indices)
    @ensures r -> r == length(dest)
end

function guarded_gather_used_typevars!(dest::Vector{UInt8}, flags::Vector{UInt8}, tv_indices::Vector{Int})
    length(dest) == length(tv_indices) || throw(DimensionMismatch("dest/tv_indices mismatch"))
    checkbounds(Bool, flags, tv_indices) || throw(BoundsError(flags, tv_indices))
    return gather_used_typevars!(dest, flags, tv_indices)
end

# 2b. Dimension-guarded `row_major` dimension swap mirroring `JL.expand_ncat`
#     (directly prevents the `BoundsError` on 1D `Expr(:ncat, 1, Expr(:row, ...))`).
function swap_ncat_row_dims!(dim_lengths::Vector{Int})
    d1 = dim_lengths[1]
    d2 = dim_lengths[2]
    dim_lengths[1] = d2
    dim_lengths[2] = d1
    return dim_lengths
end
@contract swap_ncat_row_dims!(dim_lengths::Vector{Int}) begin
    @requires length(dim_lengths) >= 2
    @ensures length(dim_lengths) == @old(length(dim_lengths))
end

function guarded_swap_ncat_row_dims!(dim_lengths::Vector{Int})
    length(dim_lengths) >= 2 || throw(ArgumentError("row_major ncat requires outer_dim >= 2"))
    return swap_ncat_row_dims!(dim_lengths)
end

# 2c. Green-tree non-zero child span counter mirroring `JS.build_tree`
#     (formalizes the lossless span conservation invariant violated on `@A.@B.x`).
function count_nonzero_green_spans(spans::Vector{Int}, lo::Int, hi::Int)
    n = 0
    for i in lo:hi
        if spans[i] > 0
            n += 1
        end
    end
    return n
end
@contract count_nonzero_green_spans(spans::Vector{Int}, lo::Int, hi::Int) begin
    @requires 1 <= lo
    @requires hi <= length(spans)
    @ensures r -> r >= 0
end

function guarded_count_nonzero_green_spans(spans::Vector{Int}, lo::Int, hi::Int)
    (1 <= lo && hi <= length(spans)) || throw(BoundsError(spans, lo:hi))
    return count_nonzero_green_spans(spans, lo, hi)
end

# 2d. Syntax-highlight region span validator mirroring `JuliaSyntaxHighlighting._hl_annotations`
#     (formalizes region-bound validity violated by splitting Unicode `≔`/`⩴`/`≕`).
function count_valid_hl_regions(starts::Vector{Int}, stops::Vector{Int}, nbytes::Int)
    valid = 0
    for i in eachindex(starts, stops)
        s = starts[i]
        e = stops[i]
        if 1 <= s && s <= e && e <= nbytes
            valid += 1
        end
    end
    return valid
end
@contract count_valid_hl_regions(starts::Vector{Int}, stops::Vector{Int}, nbytes::Int) begin
    @requires length(starts) == length(stops)
    @requires nbytes >= 0
    @ensures r -> r >= 0
end

function guarded_count_valid_hl_regions(starts::Vector{Int}, stops::Vector{Int}, nbytes::Int)
    (length(starts) == length(stops) && nbytes >= 0) ||
        throw(ArgumentError("mismatched highlight region arrays or negative byte length"))
    return count_valid_hl_regions(starts, stops, nbytes)
end

# 2e. Narrow-terminal divider padding & non-negative history scroll clamp mirroring
#     `REPL.History.redisplay_candidates` and `:jumpfirst` (prevents `ArgumentError`
#     for `width < label_width + 6` and negative `scroll` breaking hover).
function compute_divider_padding(width::Int, min_width::Int)
    return width - min_width
end
@contract compute_divider_padding(width::Int, min_width::Int) begin
    @requires 0 <= min_width && min_width <= width
    @ensures r -> r >= 0
end

function guarded_compute_divider_padding(width::Int, min_width::Int)
    (0 <= min_width && min_width <= width) || return 0
    return compute_divider_padding(width, min_width)
end

function clamp_history_scroll(ncands::Int, nrows::Int)
    diff = ncands - nrows
    return diff > 0 ? diff : 0
end
@contract clamp_history_scroll(ncands::Int, nrows::Int) begin
    @requires ncands >= 0
    @requires nrows >= 0
    @ensures r -> r >= 0
end

# 2f. Unique host-path accumulator mirroring `NetworkOptions.ssh_known_hosts_files`
#     (`@old(length(...))` conditional growth bound).
function record_unique_host_path!(paths::Vector{String}, path::String, is_present::Bool)
    if is_present
        return length(paths)
    end
    push!(paths, path)
    return length(paths)
end
@contract record_unique_host_path!(paths::Vector{String}, path::String, is_present::Bool) begin
    @ensures r -> r == length(paths)
    @ensures length(paths) <= @old(length(paths)) + 1
end

# ============================================================================
# 3. Verification, Boundscheck Folding & Gap Diagnostics Suite
# ============================================================================

@testset "Wave 5F: Deep JuliaLowering, JuliaSyntax & Stdlibs Contracts" begin

    @testset "1. Real Target Functions `@contract` + `@test_verified`" begin
        r1 = @test_verified JL.find_parameters_ind(Vector{Base.Syntax})
        @test length(r1.obligations) == 1 && r1.obligations[1].status === :proved

        r2 = @test_verified NetworkOptions.ssh_known_hosts_files()
        @test length(r2.obligations) == 1 && r2.obligations[1].status === :proved

        r3 = verify(Future.copy!, (Vector{Int}, Vector{Int}))
        ens3 = filter(o -> o.kind === :ensures, r3.obligations)
        @test length(ens3) == 1 && ens3[1].status === :proved
    end

    @testset "2. Direct `ContractsPass` `@boundscheck` folding on 10 real targets" begin
        real_targets = [
            ("REPL.REPLCompletions.completions", REPL.REPLCompletions.completions,
             (String, Int), 120),
            ("JL.valid_st1", JL.valid_st1,
             (Base.Syntax,), 25),
            ("JL.est_to_dst", JL.est_to_dst,
             (JL.SyntaxCompatContext, Base.Syntax), 15),
            ("Future.randjump", Future.randjump,
             (Future.Random.MersenneTwister, Int), 5),
            ("JL.analyze_def_and_use!", JL.analyze_def_and_use!,
             (JL.VariableAnalysisContext, Base.Syntax), 2),
            ("Markdown.rst(Table)", Markdown.rst,
             (IOBuffer, Markdown.Table), 2),
            ("Markdown.parserow", Markdown.parserow,
             (IOBuffer,), 2),
            ("NetworkOptions.host_pattern_regex", NetworkOptions.host_pattern_regex,
             (String, String), 1),
            ("Downloads.get_filename", Downloads.get_filename,
             (Downloads.Response,), 1),
            ("JL.collect_body_meta", JL.collect_body_meta,
             (Base.Syntax,), 1),
        ]

        total_folded = 0
        for (name, f, tt, min_folded) in real_targets
            interp = ContractVerifyingInterpreter()
            code_ircode_verified(f, tt; interp=interp)
            if CHECK_BOUNDS_YES
                @test interp.stats.folded_boundschecks == 0
            else
                @test interp.stats.folded_boundschecks >= min_folded
                total_folded += interp.stats.folded_boundschecks
            end
        end
        if !CHECK_BOUNDS_YES
            @test total_folded >= 200
        end
    end

    @testset "3. Contracted Wave 5F domain kernels: verification, folding, handoff & JIT" begin
        # 3a. `gather_used_typevars!`: proves `r == length(dest)`, folds 3/3 `@boundscheck`s
        #     with zero `boundserror` in LLVM IR, and hands off from guarded caller.
        tt_tv = (Vector{UInt8}, Vector{UInt8}, Vector{Int})
        r_tv = @test_verified gather_used_typevars!(Vector{UInt8}, Vector{UInt8}, Vector{Int})
        @test count(o -> o.kind === :ensures && o.status === :proved, r_tv.obligations) == 1

        ir_tv_u, _ = code_ircode_unchecked(gather_used_typevars!, tt_tv)
        c_tv_u = count_boundschecks(ir_tv_u)
        comp_tv_u = compile_unchecked(gather_used_typevars!, tt_tv)
        llvm_tv_u = llvm_ir_for(comp_tv_u.mi, comp_tv_u.src)
        if CHECK_BOUNDS_YES
            @test c_tv_u.bc_true == 3 && c_tv_u.bc_false == 0
        else
            @test c_tv_u.bc_true == 0 && c_tv_u.bc_false == 3
            @test !occursin("boundserror", lowercase(llvm_tv_u))
        end

        interp_tv = ContractVerifyingInterpreter()
        ir_tv_call, _ = code_ircode_verified(guarded_gather_used_typevars!, tt_tv; interp=interp_tv)
        @test any(t -> t[1] === :gather_used_typevars! && t[2] isa UncheckedContractCacheOwner,
                  _invoked_targets(ir_tv_call))
        @test interp_tv.stats.dual_entry_handoffs >= 1

        comp_tv = compile_verified(guarded_gather_used_typevars!, tt_tv;
                                   interp=ContractVerifyingInterpreter())
        flags = UInt8[0, 1, 0, 1, 0]
        dest = zeros(UInt8, 2)
        @test invoke(guarded_gather_used_typevars!, comp_tv.ci, dest, flags, [2, 3]) == 2
        @test dest == UInt8[1, 0]
        @test_throws BoundsError invoke(guarded_gather_used_typevars!, comp_tv.ci, dest, flags, [2, 6])
        @test_throws DimensionMismatch invoke(guarded_gather_used_typevars!, comp_tv.ci, dest, flags, [2])

        # 3b. `swap_ncat_row_dims!`: proves length preservation, folds 4/4 `@boundscheck`s
        #     with zero `boundserror` in LLVM IR, and hands off from guarded caller.
        tt_sw = (Vector{Int},)
        r_sw = @test_verified swap_ncat_row_dims!(Vector{Int})
        @test count(o -> o.kind === :ensures && o.status === :proved, r_sw.obligations) == 1

        ir_sw_u, _ = code_ircode_unchecked(swap_ncat_row_dims!, tt_sw)
        c_sw_u = count_boundschecks(ir_sw_u)
        comp_sw_u = compile_unchecked(swap_ncat_row_dims!, tt_sw)
        llvm_sw_u = llvm_ir_for(comp_sw_u.mi, comp_sw_u.src)
        if CHECK_BOUNDS_YES
            @test c_sw_u.bc_true == 4 && c_sw_u.bc_false == 0
        else
            @test c_sw_u.bc_true == 0 && c_sw_u.bc_false == 4
            @test !occursin("boundserror", lowercase(llvm_sw_u))
        end

        interp_sw = ContractVerifyingInterpreter()
        ir_sw_call, _ = code_ircode_verified(guarded_swap_ncat_row_dims!, tt_sw; interp=interp_sw)
        @test any(t -> t[1] === :swap_ncat_row_dims! && t[2] isa UncheckedContractCacheOwner,
                  _invoked_targets(ir_sw_call))
        @test interp_sw.stats.dual_entry_handoffs >= 1

        comp_sw = compile_verified(guarded_swap_ncat_row_dims!, tt_sw;
                                   interp=ContractVerifyingInterpreter())
        @test invoke(guarded_swap_ncat_row_dims!, comp_sw.ci, [2, 3, 4]) == [3, 2, 4]
        @test_throws ArgumentError invoke(guarded_swap_ncat_row_dims!, comp_sw.ci, [2])

        # 3c. `count_nonzero_green_spans`: proves `r >= 0`, folds 1/1 `@boundscheck`
        #     with zero `boundserror` in LLVM IR, and hands off from guarded caller.
        tt_sp = (Vector{Int}, Int, Int)
        r_sp = @test_verified count_nonzero_green_spans(Vector{Int}, Int, Int)
        @test count(o -> o.kind === :ensures && o.status === :proved, r_sp.obligations) == 1

        ir_sp_u, _ = code_ircode_unchecked(count_nonzero_green_spans, tt_sp)
        c_sp_u = count_boundschecks(ir_sp_u)
        comp_sp_u = compile_unchecked(count_nonzero_green_spans, tt_sp)
        llvm_sp_u = llvm_ir_for(comp_sp_u.mi, comp_sp_u.src)
        if CHECK_BOUNDS_YES
            @test c_sp_u.bc_true == 1 && c_sp_u.bc_false == 0
        else
            @test c_sp_u.bc_true == 0 && c_sp_u.bc_false == 1
            @test !occursin("boundserror", lowercase(llvm_sp_u))
        end

        interp_sp = ContractVerifyingInterpreter()
        ir_sp_call, _ = code_ircode_verified(guarded_count_nonzero_green_spans, tt_sp; interp=interp_sp)
        @test any(t -> t[1] === :count_nonzero_green_spans && t[2] isa UncheckedContractCacheOwner,
                  _invoked_targets(ir_sp_call))
        @test interp_sp.stats.dual_entry_handoffs >= 1

        comp_sp = compile_verified(guarded_count_nonzero_green_spans, tt_sp;
                                   interp=ContractVerifyingInterpreter())
        @test invoke(guarded_count_nonzero_green_spans, comp_sp.ci, [1, 2, 0, 4], 1, 4) == 3
        @test_throws BoundsError invoke(guarded_count_nonzero_green_spans, comp_sp.ci, [1, 2], 1, 3)

        # 3d. `count_valid_hl_regions`: proves `r >= 0`, folds 2/2 `@boundscheck`s
        #     with zero `boundserror` in LLVM IR, and hands off from guarded caller.
        tt_hl = (Vector{Int}, Vector{Int}, Int)
        r_hl = @test_verified count_valid_hl_regions(Vector{Int}, Vector{Int}, Int)
        @test count(o -> o.kind === :ensures && o.status === :proved, r_hl.obligations) == 1

        ir_hl_u, _ = code_ircode_unchecked(count_valid_hl_regions, tt_hl)
        c_hl_u = count_boundschecks(ir_hl_u)
        comp_hl_u = compile_unchecked(count_valid_hl_regions, tt_hl)
        llvm_hl_u = llvm_ir_for(comp_hl_u.mi, comp_hl_u.src)
        if CHECK_BOUNDS_YES
            @test c_hl_u.bc_true == 2 && c_hl_u.bc_false == 0
        else
            @test c_hl_u.bc_true == 0 && c_hl_u.bc_false == 2
            @test !occursin("boundserror", lowercase(llvm_hl_u))
        end

        interp_hl = ContractVerifyingInterpreter()
        ir_hl_call, _ = code_ircode_verified(guarded_count_valid_hl_regions, tt_hl; interp=interp_hl)
        @test any(t -> t[1] === :count_valid_hl_regions && t[2] isa UncheckedContractCacheOwner,
                  _invoked_targets(ir_hl_call))
        @test interp_hl.stats.dual_entry_handoffs >= 1

        comp_hl = compile_verified(guarded_count_valid_hl_regions, tt_hl;
                                   interp=ContractVerifyingInterpreter())
        @test invoke(guarded_count_valid_hl_regions, comp_hl.ci, [1, 3, 7], [1, 5, 9], 7) == 2
        @test_throws ArgumentError invoke(guarded_count_valid_hl_regions, comp_hl.ci, [1], [1, 2], 5)

        # 3e. `compute_divider_padding` & `clamp_history_scroll`: non-negativity proved + handoff
        r_div = @test_verified compute_divider_padding(Int, Int)
        @test length(r_div.obligations) == 1 && r_div.obligations[1].status === :proved

        interp_div = ContractVerifyingInterpreter()
        ir_div_call, _ = code_ircode_verified(guarded_compute_divider_padding, (Int, Int); interp=interp_div)
        @test any(t -> t[1] === :compute_divider_padding && t[2] isa UncheckedContractCacheOwner,
                  _invoked_targets(ir_div_call))
        @test interp_div.stats.dual_entry_handoffs >= 1

        comp_div = compile_verified(guarded_compute_divider_padding, (Int, Int);
                                    interp=ContractVerifyingInterpreter())
        @test invoke(guarded_compute_divider_padding, comp_div.ci, 20, 18) == 2
        @test invoke(guarded_compute_divider_padding, comp_div.ci, 15, 18) == 0

        r_scr = @test_verified clamp_history_scroll(Int, Int)
        @test length(r_scr.obligations) == 1 && r_scr.obligations[1].status === :proved
        @test clamp_history_scroll(1, 10) == 0
        @test clamp_history_scroll(25, 10) == 15

        # 3f. `record_unique_host_path!`: proves `@old(length(paths)) + 1` upper bound
        r_uhp = @test_verified record_unique_host_path!(Vector{String}, String, Bool)
        @test count(o -> o.kind === :ensures && o.status === :proved, r_uhp.obligations) == 2
        ps = String["a"]
        @test record_unique_host_path!(ps, "a", true) == 1
        @test record_unique_host_path!(ps, "b", false) == 2
    end

    @testset "4. Stage 1 Verifier Gap Diagnostics on Real Targets" begin
        # Gap 1: Slice length relation across helper loop (`JL.pos_req_args`).
        g_pos = verify(JL.pos_req_args, (Vector{Base.Syntax},))
        ens_pos = filter(o -> o.kind === :ensures, g_pos.obligations)
        @test length(ens_pos) == 1 && ens_pos[1].status === :failed

        # Gap 2: Dynamic-programming loop non-negativity (`REPL.levenshtein`).
        g_lev = verify(REPL.levenshtein, (String, String))
        ens_lev = filter(o -> o.kind === :ensures, g_lev.obligations)
        @test length(ens_lev) == 1 && ens_lev[1].status === :failed

        # Gap 3: Struct-field invariant (`stream.next_byte >= 1` in `JS.first_byte`).
        g_fb = verify(JS.first_byte, (JS.ParseStream,))
        @test length(g_fb.obligations) == 1 && g_fb.obligations[1].status === :failed

        # Gap 4: Unsigned `UInt64` return postcondition skipped (`Downloads.grace_ms`).
        g_gm = verify(Downloads.grace_ms, (Int,))
        @test length(g_gm.obligations) == 1 && g_gm.obligations[1].status === :skipped
    end

end

println("Wave 5F lowering, syntax, and stdlibs contracts formalization suite passed.")
