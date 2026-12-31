# Wave 3B Formalization Examples: Base.JuliaSyntax & Base.JuliaLowering
#
# Demonstrates out-of-line `@contract` specifications, `verify` / `@test_verified`,
# `audit_inbounds`, and `Compiler.ContractsPass` (`@boundscheck` folding and
# same-`MethodInstance` dual-`CodeInstance` handoff) on real functions from
# `Base.JuliaSyntax` and `Base.JuliaLowering`, plus contracted domain kernels
# mirroring their core indexing and buffer invariants.
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave3_syntax_lowering.jl

using Test

if !isdefined(Base.Experimental, :Contracts)
    Base.include(Base.Experimental, joinpath(@__DIR__, "..", "..", "base", "contracts.jl"))
end
using Base.Experimental.Contracts
using Compiler
using Compiler.ContractsPass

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
# 1. Out-of-line `@contract` Specifications on Real JuliaSyntax & JuliaLowering
# ============================================================================

@contract JS.numchildren(node::JS.GreenNode) begin
    @ensures r -> r >= 0
end

@contract JS.numchildren(node::JS.TreeNode) begin
    @ensures r -> r >= 0
end

@contract Base.lastindex(node::JS.GreenNode) begin
    @ensures r -> r >= 0
end

@contract Base.firstindex(::JS.GreenNode) begin
    @ensures r -> r == 1
end

@contract Base.firstindex(::JS.AbstractSyntaxNode) begin
    @ensures r -> r == 1
end

@contract Base.length(node::JS.AbstractSyntaxNode) begin
    @ensures r -> r >= 0
end

@contract JL.next_binding_id(bindings::JL.Bindings) begin
    @ensures r -> r >= 1
end

# Real `Base.searchsortedlast` (underlying `JS._source_line_index`):
# Stage 1 proves the postcondition `0 <= r <= length(v)`.
@contract Base.searchsortedlast(v::AbstractVector, x) begin
    @ensures r -> 0 <= r <= length(v)
end

# ============================================================================
# 2. Contracted Syntax & Lowering Kernels (Same-Module ContractsPass & Handoff)
# ============================================================================

# 2a. Safe clamped line-start lookup (mirrors `SourceFile` line-table binary search;
#     clamping `lineidx >= 1` prevents the `BoundsError` seen in `show(::SourceFile)`).
function clamped_line_start(line_starts::Vector{Int}, byte_offset::Int, byte_index::Int)
    lineidx = searchsortedlast(line_starts, byte_index - byte_offset)
    idx = lineidx < 1 ? 1 : lineidx
    return line_starts[idx]
end
@contract clamped_line_start(line_starts::Vector{Int}, byte_offset::Int, byte_index::Int) begin
    @requires length(line_starts) >= 1
end

# 2b. Slice byte scanner mirroring `JuliaSyntax.SourceFile` newline / literal scanning
#     with ZERO `@inbounds`: proved via `@requires` and handed off from a guarded caller.
function count_newlines_in_slice(txtbuf::Vector{UInt8}, firstind::Int, lastind::Int)
    n = 0
    for i in firstind:lastind
        if txtbuf[i] == UInt8('\n')
            n += 1
        end
    end
    return n
end
@contract count_newlines_in_slice(txtbuf::Vector{UInt8}, firstind::Int, lastind::Int) begin
    @requires 1 <= firstind
    @requires lastind <= length(txtbuf)
    @ensures r -> r >= 0
end

function guarded_count_newlines(txtbuf::Vector{UInt8}, firstind::Int, lastind::Int)
    (1 <= firstind && lastind <= length(txtbuf)) || throw(BoundsError(txtbuf, firstind:lastind))
    return count_newlines_in_slice(txtbuf, firstind, lastind)
end

# 2c. Indirect token-span gather mirroring `GreenNode.span::UInt32` table indexing
#     without `@inbounds`: `ContractsPass` folds all 3/3 `@boundscheck`s in unchecked entry,
#     and guarded caller hands off to `UncheckedContractCacheOwner` (disjoint `UInt32`/`Int` heaps).
function gather_token_spans!(dest::Vector{UInt32}, spans::Vector{UInt32}, node_indices::Vector{Int})
    for i in eachindex(dest, node_indices)
        dest[i] = spans[node_indices[i]]
    end
    return dest
end
@contract gather_token_spans!(dest::Vector{UInt32}, spans::Vector{UInt32}, node_indices::Vector{Int}) begin
    @requires checkbounds(Bool, spans, node_indices)
end

function guarded_gather_token_spans!(dest::Vector{UInt32}, spans::Vector{UInt32}, node_indices::Vector{Int})
    checkbounds(Bool, spans, node_indices) || throw(BoundsError(spans, node_indices))
    return gather_token_spans!(dest, spans, node_indices)
end

# 2d. Binding table / LinearIR emission length postcondition (`@old(length(...))`).
function append_ir_slot!(slots::Vector{Int}, id::Int)
    push!(slots, id)
    return length(slots)
end
@contract append_ir_slot!(slots::Vector{Int}, id::Int) begin
    @ensures r -> r == length(slots)
    @ensures length(slots) == @old(length(slots)) + 1
end

# 2e. Handler-token unwind check mirroring `JuliaLowering.compile_pop_exception`.
function check_handler_unwind(src_tokens::Vector{Int}, dest_tokens::Vector{Int})
    n = length(dest_tokens)
    jump_ok = n == 0 || (n <= length(src_tokens) && dest_tokens[n] == src_tokens[n])
    jump_ok || throw(ArgumentError("attempt to jump into catch block"))
    return n < length(src_tokens) ? src_tokens[n + 1] : 0
end
@contract check_handler_unwind(src_tokens::Vector{Int}, dest_tokens::Vector{Int}) begin
    @requires true
end

# ============================================================================
# 3. Verification & ContractsPass Test Suite
# ============================================================================

@testset "Wave 3B: JuliaSyntax & JuliaLowering Contracts" begin

    @testset "1. Real JuliaSyntax & JuliaLowering `@contract` + `verify` / `@test_verified`" begin
        r1 = @test_verified JS.numchildren(JS.GreenNode{JS.SyntaxHead})
        @test length(r1.obligations) == 1 && r1.obligations[1].status === :proved

        r2 = @test_verified JS.numchildren(JS.SyntaxNode)
        @test length(r2.obligations) == 1 && r2.obligations[1].status === :proved

        r3 = @test_verified Base.lastindex(JS.GreenNode{JS.SyntaxHead})
        @test length(r3.obligations) == 1 && r3.obligations[1].status === :proved

        r4 = @test_verified Base.firstindex(JS.GreenNode{JS.SyntaxHead})
        @test length(r4.obligations) == 1 && r4.obligations[1].status === :proved

        r5 = @test_verified Base.firstindex(JS.SyntaxNode)
        @test length(r5.obligations) == 1 && r5.obligations[1].status === :proved

        r6 = @test_verified Base.length(JS.SyntaxNode)
        @test length(r6.obligations) == 1 && r6.obligations[1].status === :proved

        r7 = @test_verified JL.next_binding_id(JL.Bindings)
        @test length(r7.obligations) == 1 && r7.obligations[1].status === :proved

        # Real `Base.searchsortedlast`: postcondition `0 <= r <= length(v)` proved!
        r_ssl = verify(Base.searchsortedlast, (Vector{Int}, Int))
        ens_obs = filter(o -> o.kind === :ensures, r_ssl.obligations)
        @test length(ens_obs) == 1 && ens_obs[1].status === :proved
    end

    @testset "2. Direct `ContractsPass` `@boundscheck` folding on real JuliaSyntax & JuliaLowering" begin
        real_targets = [
            ("JS.first_error_cursor", JS.first_error_cursor, (JS.ParseStream,), 1),
            ("JS.any_error", JS.any_error, (Vector{JS.Diagnostic},), 1),
            ("JS.tokenize", JS.tokenize, (String,), 7),
            ("JL.compile_pop_exception", JL.compile_pop_exception,
             (JL.LinearIRContext, Base.Syntax, Vector{Base.Syntax}, Vector{Base.Syntax}), 5),
            ("JL.compile_leave_handler", JL.compile_leave_handler,
             (JL.LinearIRContext, Base.Syntax, Vector{Base.Syntax}, Vector{Base.Syntax}), 2),
            ("JL._typevar_refs!", JL._typevar_refs!,
             (Vector{Int}, JL.ScopeResolutionContext, Base.Syntax), 1),
            ("JL.compress_sbt", JL.compress_sbt, (JL.SourceByteTable,), 2),
            ("JL.uncompress_sbt", JL.uncompress_sbt, (Core.DebugInfo,), 2),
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
            @test total_folded >= 21
        end
    end

    @testset "3. Contracted syntax/lowering kernels: folding, dual-CodeInstance handoff & JIT" begin
        # 3a. `append_ir_slot!` proves `@old(length(slots)) + 1` postcondition
        r_push = @test_verified append_ir_slot!(Vector{Int}, Int)
        @test count(o -> o.status === :proved, r_push.obligations) == 2

        # 3b. `count_newlines_in_slice`: verifies `@ensures`, folds `txtbuf[i]` in unchecked CI,
        #     and `guarded_count_newlines` hands off to `UncheckedContractCacheOwner`!
        r_nl = @test_verified count_newlines_in_slice(Vector{UInt8}, Int, Int)
        @test count(o -> o.status === :proved, r_nl.obligations) >= 1

        tt_slice = (Vector{UInt8}, Int, Int)
        ir_slice_u, _ = code_ircode_unchecked(count_newlines_in_slice, tt_slice)
        c_slice_u = count_boundschecks(ir_slice_u)
        if CHECK_BOUNDS_YES
            @test c_slice_u.bc_true == 1 && c_slice_u.bc_false == 0
        else
            @test c_slice_u.bc_true == 0 && c_slice_u.bc_false == 1
        end

        interp_slice = ContractVerifyingInterpreter()
        ir_slice_call, _ = code_ircode_verified(guarded_count_newlines, tt_slice; interp=interp_slice)
        @test any(t -> t[1] === :count_newlines_in_slice && t[2] isa UncheckedContractCacheOwner,
                  _invoked_targets(ir_slice_call))
        @test interp_slice.stats.dual_entry_handoffs >= 1

        comp_slice = compile_verified(guarded_count_newlines, tt_slice;
                                      interp=ContractVerifyingInterpreter())
        src = Vector{UInt8}("a\nb\nc\nd")
        @test invoke(guarded_count_newlines, comp_slice.ci, src, 1, length(src)) == 3
        @test invoke(guarded_count_newlines, comp_slice.ci, src, 3, 5) == 1
        @test_throws BoundsError invoke(guarded_count_newlines, comp_slice.ci, src, 0, 5)

        # 3c. `gather_token_spans!`: all 3/3 `@boundscheck`s fold and LLVM IR has zero `boundserror`
        tt_gather = (Vector{UInt32}, Vector{UInt32}, Vector{Int})
        ir_g_u, _ = code_ircode_unchecked(gather_token_spans!, tt_gather)
        c_g_u = count_boundschecks(ir_g_u)
        comp_g_u = compile_unchecked(gather_token_spans!, tt_gather)
        llvm_g_u = llvm_ir_for(comp_g_u.mi, comp_g_u.src)
        if CHECK_BOUNDS_YES
            @test c_g_u.bc_true == 3 && c_g_u.bc_false == 0
        else
            @test c_g_u.bc_true == 0 && c_g_u.bc_false == 3
            @test !occursin("boundserror", lowercase(llvm_g_u))
        end

        interp_g = ContractVerifyingInterpreter()
        ir_g_call, _ = code_ircode_verified(guarded_gather_token_spans!, tt_gather; interp=interp_g)
        @test any(t -> t[1] === :gather_token_spans! && t[2] isa UncheckedContractCacheOwner,
                  _invoked_targets(ir_g_call))
        @test interp_g.stats.dual_entry_handoffs >= 1

        comp_g = compile_verified(guarded_gather_token_spans!, tt_gather;
                                  interp=ContractVerifyingInterpreter())
        dest = zeros(UInt32, 3)
        @test invoke(guarded_gather_token_spans!, comp_g.ci, dest, UInt32[10, 20, 30, 40], [4, 1, 3]) == UInt32[40, 10, 30]
        @test_throws BoundsError invoke(guarded_gather_token_spans!, comp_g.ci, dest, UInt32[10, 20], [1, 2, 9])

        # 3d. `check_handler_unwind`: folds proved vector bounds checks automatically on public entry
        ir_hw, _ = code_ircode_verified(check_handler_unwind, (Vector{Int}, Vector{Int});
                                        interp=ContractVerifyingInterpreter())
        c_hw = count_boundschecks(ir_hw)
        if !CHECK_BOUNDS_YES
            @test c_hw.bc_true == 0 && c_hw.bc_false == 3
        end
        comp_hw = compile_verified(check_handler_unwind, (Vector{Int}, Vector{Int});
                                   interp=ContractVerifyingInterpreter())
        @test invoke(check_handler_unwind, comp_hw.ci, [10, 20, 30], [10]) == 20
        @test invoke(check_handler_unwind, comp_hw.ci, [10, 20], [10, 20]) == 0
        @test_throws ArgumentError invoke(check_handler_unwind, comp_hw.ci, [10], [10, 20])

        # 3e. `clamped_line_start`: safe even on byte_index <= byte_offset
        comp_cls = compile_verified(clamped_line_start, (Vector{Int}, Int, Int);
                                    interp=ContractVerifyingInterpreter())
        @test invoke(clamped_line_start, comp_cls.ci, [1, 5, 10], 0, 0) == 1
        @test invoke(clamped_line_start, comp_cls.ci, [1, 5, 10], 0, 7) == 5
    end

    @testset "4. Read-only `audit_inbounds` on real JuliaSyntax `@inbounds` sites (gap diagnostics)" begin
        # Each of these real `@inbounds` sites exposes a concrete Stage 1 verifier gap:
        # - `_lookahead_index` / `peek_token`: requires struct-field invariant `stream.lookahead_index >= 1`
        # - `Tokenize.lex_identifier`: requires `isascii(pc) => pc % UInt8 <= 0x7f` & const-global length
        a1 = audit_inbounds(JS._lookahead_index, (JS.ParseStream, Int, Bool))
        @test length(a1.sites) == 4
        @test all(s -> s.status === :unproved, a1.sites)

        a2 = audit_inbounds(JS.peek_token, (JS.ParseStream, Int))
        @test length(a2.sites) == 3
        @test all(s -> s.status === :unproved, a2.sites)

        a3 = audit_inbounds(JS.Tokenize.lex_identifier, (JS.Tokenize.Lexer{IOBuffer}, Char))
        @test length(a3.sites) == 7
        @test all(s -> s.status === :unproved, a3.sites)
    end

end

println("Wave 3B contracts formalization suite passed.")
