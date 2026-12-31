# Wave 4E Deep Formalization Examples: Base.JuliaLowering & Base.JuliaSyntax
#
# Demonstrates out-of-line `@contract` specifications, `verify` / `@test_verified`,
# `audit_inbounds`, and `Compiler.ContractsPass` (`@boundscheck` folding, LLVM IR
# boundserror elimination, and same-`MethodInstance` dual-`CodeInstance` handoff)
# on real functions from `Base.JuliaLowering` and `Base.JuliaSyntax` (distinct from
# Wave 3B), plus contracted domain kernels directly formalizing invariants uncovered
# during the Wave 4E deep lowering/syntax audit.
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave4_lowering_syntax_deep.jl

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
# 1. Out-of-line `@contract` Specifications on Real JuliaLowering & JuliaSyntax
# ============================================================================

# 1a. Real `JL.nrow_flipdim`: preserves positivity of layout dimension `d >= 1`.
@contract JL.nrow_flipdim(row_major, d) begin
    @requires d >= 1
    @ensures r -> r >= 1
end

# 1b. Real `JS.numchildren(::Base.Syntax)`: child count is always non-negative.
@contract JS.numchildren(ex::Base.Syntax) begin
    @ensures r -> r >= 0
end

# 1c. Real `Base.firstindex` / `Base.lastindex` / `Base.length` on `JS.TreeNode`.
@contract Base.firstindex(::JS.TreeNode{<:JS.AbstractSyntaxData}) begin
    @ensures r -> r == 1
end

@contract Base.lastindex(node::JS.TreeNode{<:JS.AbstractSyntaxData}) begin
    @ensures r -> r >= 0
end

@contract Base.length(node::JS.TreeNode{<:JS.AbstractSyntaxData}) begin
    @ensures r -> r >= 0
end

# 1d. Real functions exposing concrete Stage 1 verifier gaps (documented below):
#     - Narrow/unsigned integer widths (`Int32`, `UInt16`, `UInt32`) and bitwise ops
#     - Struct-field `@requires` propagation through `getfield`
@contract JL._encoded_len(max::Int32) begin
    @requires max >= Int32(0)
    @ensures r -> Int32(0) <= r <= Int32(4)
end

@contract JS.numeric_flags(f::UInt16) begin
    @ensures r -> 0 <= r <= 255
end

@contract JS.span(node::JS.GreenNode) begin
    @ensures r -> r >= 0
end

@contract JS._source_line(source::JS.SourceFile, lineidx) begin
    @requires lineidx >= 1
    @requires source.first_line >= 1
    @ensures r -> r >= 1
end

@contract JS.source_line(src::LineNumberNode) begin
    @requires src.line >= 0
    @ensures r -> r >= 0
end

# ============================================================================
# 2. Contracted Domain Kernels Reflecting Wave 4E Lowering & Syntax Invariants
# ============================================================================

# 2a. Numeric flag width guard mirroring `JS.set_numeric_flags` (prevents the
#     uncaught crash on >= 256 semicolons in `[1;;;...;;;2]`).
function pack_ncat_dim_flag(n::Int)
    return n
end
@contract pack_ncat_dim_flag(n::Int) begin
    @requires 0 <= n <= 255
    @ensures r -> 0 <= r <= 255
end

function guarded_pack_ncat_dim_flag(n::Int)
    (0 <= n <= 255) || throw(ArgumentError("ncat dimension $n exceeds 8-bit numeric flag width"))
    return pack_ncat_dim_flag(n)
end

# 2b. Signed large-integer literal digit counter mirroring `JS.literal_parsing`
#     slice scanning with ZERO `@inbounds`.
function count_ascii_literal_digits(src::Vector{UInt8}, firstind::Int, lastind::Int)
    n = 0
    for i in firstind:lastind
        b = src[i]
        if UInt8('0') <= b <= UInt8('9')
            n += 1
        end
    end
    return n
end
@contract count_ascii_literal_digits(src::Vector{UInt8}, firstind::Int, lastind::Int) begin
    @requires 1 <= firstind
    @requires lastind <= length(src)
    @ensures r -> r >= 0
end

function guarded_count_ascii_literal_digits(src::Vector{UInt8}, firstind::Int, lastind::Int)
    (1 <= firstind && lastind <= length(src)) || throw(BoundsError(src, firstind:lastind))
    return count_ascii_literal_digits(src, firstind, lastind)
end

# 2c. Constructor `Type{...}` arity-checked parameter extractor mirroring
#     `JL.rewrite_ctor_sig` (prevents the `BoundsError` on `(f::(Type{} where T))()`).
function extract_type_ctor_arg(type_children::Vector{Int})
    return type_children[2]
end
@contract extract_type_ctor_arg(type_children::Vector{Int}) begin
    @requires length(type_children) >= 2
end

function guarded_extract_type_ctor_arg(type_children::Vector{Int})
    length(type_children) >= 2 || throw(ArgumentError("empty `Type{}` in constructor signature"))
    return extract_type_ctor_arg(type_children)
end

# 2d. Balanced `ncat` dimension-length recorder mirroring `JL.expand_ncat`
#     (`dim_lengths[layout_dim]` indexed over `1:outer_dim`) with ZERO `@inbounds`.
function fill_ncat_dim_lengths!(dim_lengths::Vector{Int}, spans::Vector{Int})
    prev = 1
    for d in eachindex(dim_lengths, spans)
        s = spans[d]
        dim_lengths[d] = div(s, prev)
        prev = s
    end
    return dim_lengths
end
@contract fill_ncat_dim_lengths!(dim_lengths::Vector{Int}, spans::Vector{Int}) begin
    @requires length(dim_lengths) == length(spans)
end

function guarded_fill_ncat_dim_lengths!(dim_lengths::Vector{Int}, spans::Vector{Int})
    length(dim_lengths) == length(spans) || throw(DimensionMismatch("dim_lengths/spans length mismatch"))
    return fill_ncat_dim_lengths!(dim_lengths, spans)
end

# 2e. Closure-capture slot collector mirroring `JL.closure_type_fields` /
#     `JL.Bindings` table growth (single-step `@old(length(...))` + disjoint-heap
#     capture-id scatter with ZERO `@inbounds`).
function record_closure_binding!(dst::Vector{Int}, bid::Int)
    push!(dst, bid)
    return length(dst)
end
@contract record_closure_binding!(dst::Vector{Int}, bid::Int) begin
    @ensures r -> r == length(dst)
    @ensures length(dst) == @old(length(dst)) + 1
end

function copy_captured_binding_ids!(dst::Vector{Int}, src::Vector{UInt32})
    for i in eachindex(dst, src)
        dst[i] = Int(src[i])
    end
    return length(dst)
end
@contract copy_captured_binding_ids!(dst::Vector{Int}, src::Vector{UInt32}) begin
    @requires length(dst) == length(src)
    @ensures r -> r == length(dst)
end

function guarded_copy_captured_binding_ids!(dst::Vector{Int}, src::Vector{UInt32})
    length(dst) == length(src) || throw(DimensionMismatch("dst/src capture length mismatch"))
    return copy_captured_binding_ids!(dst, src)
end

# ============================================================================
# 3. Verification, Boundscheck Folding & Gap Diagnostics Suite
# ============================================================================

@testset "Wave 4E: Deep JuliaLowering & JuliaSyntax Contracts" begin

    @testset "1. Real JuliaLowering & JuliaSyntax `@contract` + `@test_verified`" begin
        r1 = @test_verified JL.nrow_flipdim(Bool, Int)
        @test length(r1.obligations) == 1 && r1.obligations[1].status === :proved

        r2 = @test_verified JS.numchildren(Base.Syntax)
        @test length(r2.obligations) == 1 && r2.obligations[1].status === :proved

        r3 = @test_verified Base.firstindex(JS.SyntaxNode)
        @test length(r3.obligations) == 1 && r3.obligations[1].status === :proved

        r4 = @test_verified Base.lastindex(JS.SyntaxNode)
        @test length(r4.obligations) == 1 && r4.obligations[1].status === :proved

        r5 = @test_verified Base.length(JS.SyntaxNode)
        @test length(r5.obligations) == 1 && r5.obligations[1].status === :proved
    end

    @testset "2. Direct `ContractsPass` `@boundscheck` folding on 11 real JL/JS targets" begin
        real_targets = [
            ("JL.compile_args", JL.compile_args,
             (JL.LinearIRContext, Vector{Base.Syntax}), 28),
            ("JL.expand_ncat", JL.expand_ncat,
             (JL.DesugaringContext, Base.Syntax), 6),
            ("JS.show_diagnostics", JS.show_diagnostics,
             (IOBuffer, Vector{JS.Diagnostic}, JS.SourceFile), 6),
            ("JL.closure_type_fields", JL.closure_type_fields,
             (JL.ClosureConversionCtx, Base.Syntax, JL.ClosureBindings, Bool), 4),
            ("JL.pos_opt_args", JL.pos_opt_args,
             (Vector{Base.Syntax},), 4),
            ("JL.pos_req_args", JL.pos_req_args,
             (Vector{Base.Syntax},), 3),
            ("JL.expand_captured_sp_deps!", JL.expand_captured_sp_deps!,
             (JL.ScopeResolutionContext, JL.ClosureBindings), 1),
            ("JL._constructor_min_initialized", JL._constructor_min_initialized,
             (Base.Syntax,), 2),
            ("JS.build_tree(SyntaxNode)", JS.build_tree,
             (Type{JS.SyntaxNode}, JS.ParseStream), 2),
            ("JL.check_no_parameters", JL.check_no_parameters,
             (Base.Syntax, String), 1),
            ("JS._reorder_parameters!", JS._reorder_parameters!,
             (Vector{Any}, Int), 1),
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
            @test total_folded >= 61
        end
    end

    @testset "3. Contracted Wave 4E domain kernels: verification, folding, handoff & JIT" begin
        # 3a. `pack_ncat_dim_flag`: range postcondition proved + dual-entry handoff
        r_flag = @test_verified pack_ncat_dim_flag(Int)
        @test length(r_flag.obligations) == 1 && r_flag.obligations[1].status === :proved

        interp_flag = ContractVerifyingInterpreter()
        ir_flag_call, _ = code_ircode_verified(guarded_pack_ncat_dim_flag, (Int,); interp=interp_flag)
        @test any(t -> t[1] === :pack_ncat_dim_flag && t[2] isa UncheckedContractCacheOwner,
                  _invoked_targets(ir_flag_call))
        @test interp_flag.stats.dual_entry_handoffs >= 1

        comp_flag = compile_verified(guarded_pack_ncat_dim_flag, (Int,);
                                     interp=ContractVerifyingInterpreter())
        @test invoke(guarded_pack_ncat_dim_flag, comp_flag.ci, 255) == 255
        @test_throws ArgumentError invoke(guarded_pack_ncat_dim_flag, comp_flag.ci, 256)

        # 3b. `count_ascii_literal_digits`: proves `@ensures r >= 0`, folds 1/1 `@boundscheck`
        #     in unchecked CI with zero `boundserror` in LLVM IR, and hands off from guarded caller.
        tt_dig = (Vector{UInt8}, Int, Int)
        r_dig = @test_verified count_ascii_literal_digits(Vector{UInt8}, Int, Int)
        @test count(o -> o.kind === :ensures && o.status === :proved, r_dig.obligations) == 1

        ir_dig_u, _ = code_ircode_unchecked(count_ascii_literal_digits, tt_dig)
        c_dig_u = count_boundschecks(ir_dig_u)
        comp_dig_u = compile_unchecked(count_ascii_literal_digits, tt_dig)
        llvm_dig_u = llvm_ir_for(comp_dig_u.mi, comp_dig_u.src)
        if CHECK_BOUNDS_YES
            @test c_dig_u.bc_true == 1 && c_dig_u.bc_false == 0
        else
            @test c_dig_u.bc_true == 0 && c_dig_u.bc_false == 1
            @test !occursin("boundserror", lowercase(llvm_dig_u))
        end

        interp_dig = ContractVerifyingInterpreter()
        ir_dig_call, _ = code_ircode_verified(guarded_count_ascii_literal_digits, tt_dig;
                                              interp=interp_dig)
        @test any(t -> t[1] === :count_ascii_literal_digits && t[2] isa UncheckedContractCacheOwner,
                  _invoked_targets(ir_dig_call))
        @test interp_dig.stats.dual_entry_handoffs >= 1

        comp_dig = compile_verified(guarded_count_ascii_literal_digits, tt_dig;
                                    interp=ContractVerifyingInterpreter())
        raw_bytes = Vector{UInt8}("−922_337_203_685_477_580_9")
        @test invoke(guarded_count_ascii_literal_digits, comp_dig.ci, raw_bytes, 1, length(raw_bytes)) == 19
        @test_throws BoundsError invoke(guarded_count_ascii_literal_digits, comp_dig.ci, raw_bytes, 0, length(raw_bytes))

        # 3c. `extract_type_ctor_arg`: folds 1/1 `@boundscheck` + zero `boundserror` in LLVM IR + handoff
        tt_ctor = (Vector{Int},)
        ir_ctor_u, _ = code_ircode_unchecked(extract_type_ctor_arg, tt_ctor)
        c_ctor_u = count_boundschecks(ir_ctor_u)
        comp_ctor_u = compile_unchecked(extract_type_ctor_arg, tt_ctor)
        llvm_ctor_u = llvm_ir_for(comp_ctor_u.mi, comp_ctor_u.src)
        if CHECK_BOUNDS_YES
            @test c_ctor_u.bc_true == 1 && c_ctor_u.bc_false == 0
        else
            @test c_ctor_u.bc_true == 0 && c_ctor_u.bc_false == 1
            @test !occursin("boundserror", lowercase(llvm_ctor_u))
        end

        interp_ctor = ContractVerifyingInterpreter()
        ir_ctor_call, _ = code_ircode_verified(guarded_extract_type_ctor_arg, tt_ctor; interp=interp_ctor)
        @test any(t -> t[1] === :extract_type_ctor_arg && t[2] isa UncheckedContractCacheOwner,
                  _invoked_targets(ir_ctor_call))
        @test interp_ctor.stats.dual_entry_handoffs >= 1

        comp_ctor = compile_verified(guarded_extract_type_ctor_arg, tt_ctor;
                                     interp=ContractVerifyingInterpreter())
        @test invoke(guarded_extract_type_ctor_arg, comp_ctor.ci, [10, 20]) == 20
        @test_throws ArgumentError invoke(guarded_extract_type_ctor_arg, comp_ctor.ci, [10])

        # 3d. `fill_ncat_dim_lengths!`: folds all 2/2 `@boundscheck`s + zero `boundserror` in LLVM IR + handoff
        tt_ncat = (Vector{Int}, Vector{Int})
        ir_ncat_u, _ = code_ircode_unchecked(fill_ncat_dim_lengths!, tt_ncat)
        c_ncat_u = count_boundschecks(ir_ncat_u)
        comp_ncat_u = compile_unchecked(fill_ncat_dim_lengths!, tt_ncat)
        llvm_ncat_u = llvm_ir_for(comp_ncat_u.mi, comp_ncat_u.src)
        if CHECK_BOUNDS_YES
            @test c_ncat_u.bc_true == 2 && c_ncat_u.bc_false == 0
        else
            @test c_ncat_u.bc_true == 0 && c_ncat_u.bc_false == 2
            @test !occursin("boundserror", lowercase(llvm_ncat_u))
        end

        interp_ncat = ContractVerifyingInterpreter()
        ir_ncat_call, _ = code_ircode_verified(guarded_fill_ncat_dim_lengths!, tt_ncat; interp=interp_ncat)
        @test any(t -> t[1] === :fill_ncat_dim_lengths! && t[2] isa UncheckedContractCacheOwner,
                  _invoked_targets(ir_ncat_call))
        @test interp_ncat.stats.dual_entry_handoffs >= 1

        comp_ncat = compile_verified(guarded_fill_ncat_dim_lengths!, tt_ncat;
                                     interp=ContractVerifyingInterpreter())
        dims = zeros(Int, 3)
        @test invoke(guarded_fill_ncat_dim_lengths!, comp_ncat.ci, dims, [2, 6, 24]) == [2, 3, 4]
        @test_throws DimensionMismatch invoke(guarded_fill_ncat_dim_lengths!, comp_ncat.ci, zeros(Int, 2), [2, 6, 24])

        # 3e. `record_closure_binding!` proves `@old(length(dst)) + 1`;
        #     `copy_captured_binding_ids!` proves `r == length(dst)`, folds 2/2 `@boundscheck`s
        #     with zero `boundserror` in LLVM IR, and hands off to `UncheckedContractCacheOwner`.
        r_rec = @test_verified record_closure_binding!(Vector{Int}, Int)
        @test count(o -> o.kind === :ensures && o.status === :proved, r_rec.obligations) == 2

        tt_cap = (Vector{Int}, Vector{UInt32})
        r_cap = @test_verified copy_captured_binding_ids!(Vector{Int}, Vector{UInt32})
        @test count(o -> o.kind === :ensures && o.status === :proved, r_cap.obligations) == 1

        ir_cap_u, _ = code_ircode_unchecked(copy_captured_binding_ids!, tt_cap)
        c_cap_u = count_boundschecks(ir_cap_u)
        comp_cap_u = compile_unchecked(copy_captured_binding_ids!, tt_cap)
        llvm_cap_u = llvm_ir_for(comp_cap_u.mi, comp_cap_u.src)
        if CHECK_BOUNDS_YES
            @test c_cap_u.bc_true == 2 && c_cap_u.bc_false == 0
        else
            @test c_cap_u.bc_true == 0 && c_cap_u.bc_false == 2
            @test !occursin("boundserror", lowercase(llvm_cap_u))
        end

        interp_cap = ContractVerifyingInterpreter()
        ir_cap_call, _ = code_ircode_verified(guarded_copy_captured_binding_ids!, tt_cap; interp=interp_cap)
        @test any(t -> t[1] === :copy_captured_binding_ids! && t[2] isa UncheckedContractCacheOwner,
                  _invoked_targets(ir_cap_call))
        @test interp_cap.stats.dual_entry_handoffs >= 1

        comp_cap = compile_verified(guarded_copy_captured_binding_ids!, tt_cap;
                                    interp=ContractVerifyingInterpreter())
        dst = zeros(Int, 3)
        @test invoke(guarded_copy_captured_binding_ids!, comp_cap.ci, dst, UInt32[10, 20, 30]) == 3
        @test dst == [10, 20, 30]
        @test_throws DimensionMismatch invoke(guarded_copy_captured_binding_ids!, comp_cap.ci, dst, UInt32[10, 20])
    end

    @testset "4. Stage 1 Verifier Gap Diagnostics on Real JL/JS Targets" begin
        # Gap 1: Narrow / unsigned integer widths (`Int32`, `UInt32`) are skipped by Stage 1.
        g_i32 = verify(JL._encoded_len, (Int32,))
        @test length(g_i32.obligations) == 1 && g_i32.obligations[1].status === :skipped

        g_u32 = verify(JS.span, (JS.GreenNode{JS.SyntaxHead},))
        @test length(g_u32.obligations) == 1 && g_u32.obligations[1].status === :skipped

        # Gap 2: Bitwise shift (`>>`) on `UInt16` flags is not modeled by Stage 1 linear arithmetic.
        g_bit = verify(JS.numeric_flags, (UInt16,))
        @test length(g_bit.obligations) == 1 && g_bit.obligations[1].status === :failed

        # Gap 3: Field-level `@requires` facts (`source.first_line >= 1`, `src.line >= 0`) are
        #        not yet propagated through `getfield` into linear arithmetic obligations.
        g_sf = verify(JS._source_line, (JS.SourceFile, Int))
        @test length(g_sf.obligations) == 1 && g_sf.obligations[1].status === :failed

        g_lnn = verify(JS.source_line, (LineNumberNode,))
        @test length(g_lnn.obligations) == 1 && g_lnn.obligations[1].status === :failed

        # Gap 4: Read-only `audit_inbounds` on `JS.peek`:
        #        requires struct-field invariants (`stream.lookahead_index >= 1`).
        a_peek = audit_inbounds(JS.peek, (JS.ParseStream, Int))
        @test length(a_peek.sites) == 3 && all(s -> s.status === :unproved, a_peek.sites)
    end

end

println("Wave 4E deep lowering/syntax contracts formalization suite passed.")
