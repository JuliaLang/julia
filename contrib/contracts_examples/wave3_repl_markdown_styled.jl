# This file is a part of Julia. License is MIT: https://julialang.org/license
#
# Wave 3D Contracts Formalization Example:
#   Stdlib.StyledStrings (and Base.AnnotatedString / Base.AnnotatedIOBuffer),
#   Stdlib.JuliaSyntaxHighlighting, Stdlib.Markdown, Stdlib.REPL, and
#   Stdlib.InteractiveUtils.
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave3_repl_markdown_styled.jl

import Compiler
if !isdefined(Base.Experimental, :Contracts)
    Base.include(Base.Experimental, joinpath(@__DIR__, "..", "..", "base", "contracts.jl"))
end
using Base.Experimental.Contracts
const CP = Compiler.ContractsPass

# Ensure `verify` / `audit_inbounds` use the active Compiler package's verifier.
if Base.Experimental.Contracts._verifier_module() !== Compiler.ContractsVerifier
    @eval Base.Experimental.Contracts _verifier_module() = $(Compiler.ContractsVerifier)
end

using StyledStrings
using JuliaSyntaxHighlighting
using Markdown
using REPL
using REPL.TerminalMenus: AbstractMenu, RadioMenu, MultiSelectMenu, Config, MultiSelectConfig,
                          Pager, move_up!, move_down!, page_up!, page_down!, numoptions
using REPL.REPLCompletions: complete_from_list!, Completion, KeywordCompletion
using REPL.History: HistEntry, FilterSpec, addcache!, filterchunkrev!, matchregions
using InteractiveUtils

const CHECK_BOUNDS_YES = Base.JLOptions().check_bounds == 1

function print_section(title::String)
    println("\n", "="^74)
    println("  ", title)
    println("="^74)
end

# Track summary totals
const proved_contracts = String[]
const verifier_gaps = Pair{String, String}[]
const folded_totals = Pair{String, Int}[]

function check_proved_contract(label::String, f, argtypes::Tuple)
    rep = verify(f, argtypes)
    ensures_obs = [o for o in rep.obligations if o.kind === :ensures]
    @assert !isempty(ensures_obs) "Expected at least one @ensures obligation for $label"
    @assert all(o -> o.status === :proved, ensures_obs) "Expected all @ensures proved for $label, got: $([(o.status, o.need_desc) for o in ensures_obs])"
    push!(proved_contracts, label)
    println("  [PROVED] ", rpad(label, 48), " (", length(ensures_obs), " ensures)")
    return rep
end

function record_gap(label::String, f, argtypes::Tuple, reason::String)
    rep = verify(f, argtypes)
    statuses = [(o.kind, o.status) for o in rep.obligations]
    push!(verifier_gaps, label => reason)
    println("  [GAP]    ", rpad(label, 48), " ", statuses, " — ", reason)
    return rep
end

function check_pass_fold(label::String, f, argtypes::Tuple; expect_min_folds::Int = 1)
    stats = CP.PassStats()
    interp = CP.ContractVerifyingInterpreter(; stats)
    ir_v, _ = CP.code_ircode_verified(f, argtypes; interp)
    rem = CP.count_boundschecks(ir_v)
    if !CHECK_BOUNDS_YES
        @assert stats.folded_boundschecks >= expect_min_folds "Expected >= $expect_min_folds folded boundschecks for $label, got $(stats.folded_boundschecks)"
    end
    push!(folded_totals, label => stats.folded_boundschecks)
    println("  [FOLD]   ", rpad(label, 48),
            " folded=", lpad(stats.folded_boundschecks, 2),
            "  remaining(true=", rem.bc_true, ", false=", rem.bc_false, ")")
    return stats
end

# ============================================================================
# 1. Out-of-Line `@contract` Specifications (Proved by Stage 1 Verifier)
# ============================================================================
print_section("1. Proved Out-of-Line @contract Specifications Across All 5 Stdlibs")

# --- StyledStrings & Base.AnnotatedString ---
@contract StyledStrings.ansi_4bit(code::Integer, background::Bool) begin
    @requires 0 <= code && code <= 15
    @ensures r -> 30 <= r && r <= 107
end
check_proved_contract("StyledStrings.ansi_4bit(Int, Bool)", StyledStrings.ansi_4bit, (Int, Bool))

@contract StyledStrings.ansi_4bit(code::Integer) begin
    @requires 0 <= code && code <= 15
    @ensures r -> 30 <= r && r <= 97
end
check_proved_contract("StyledStrings.ansi_4bit(Int)", StyledStrings.ansi_4bit, (Int,))

@contract Base.length(si::Base.RegionIterator) begin
    @ensures r -> r >= 0
end
check_proved_contract("Base.length(RegionIterator{String})", Base.length, (Base.RegionIterator{String},))

@contract Base._annotate!(annlist::Vector{Base.RegionAnnotation}, region::UnitRange{Int}, label::Symbol, value::Any) begin
    @ensures length(annlist) <= @old(length(annlist)) + 1
end
check_proved_contract("Base._annotate!(..., ::Symbol)", Base._annotate!,
                      (Vector{Base.RegionAnnotation}, UnitRange{Int}, Symbol, Symbol))

# --- Markdown ---
@contract Base.length(md::Markdown.MD) begin
    @ensures r -> r >= 0
end
check_proved_contract("Base.length(Markdown.MD)", Base.length, (Markdown.MD,))

@contract Base.firstindex(md::Markdown.MD) begin
    @ensures r -> r == 1
end
check_proved_contract("Base.firstindex(Markdown.MD)", Base.firstindex, (Markdown.MD,))

@contract Base.lastindex(md::Markdown.MD) begin
    @ensures r -> r >= 0
end
check_proved_contract("Base.lastindex(Markdown.MD)", Base.lastindex, (Markdown.MD,))

# --- REPL.TerminalMenus ---
@contract move_up!(m::AbstractMenu, cursor::Int, lastoption::Int) begin
    @requires 1 <= cursor && cursor <= lastoption && m.pagesize >= 1
    @ensures r -> 1 <= r && r <= lastoption
end
check_proved_contract("TerminalMenus.move_up!(RadioMenu)", move_up!, (RadioMenu{Config}, Int, Int))
check_proved_contract("TerminalMenus.move_up!(MultiSelectMenu)", move_up!, (MultiSelectMenu{MultiSelectConfig}, Int, Int))

@contract move_down!(m::AbstractMenu, cursor::Int, lastoption::Int) begin
    @requires 1 <= cursor && cursor <= lastoption && m.pagesize >= 1
    @ensures r -> 1 <= r && r <= lastoption
end
check_proved_contract("TerminalMenus.move_down!(RadioMenu)", move_down!, (RadioMenu{Config}, Int, Int))
check_proved_contract("TerminalMenus.move_down!(MultiSelectMenu)", move_down!, (MultiSelectMenu{MultiSelectConfig}, Int, Int))

@contract numoptions(m::AbstractMenu) begin
    @ensures r -> r >= 0
end
check_proved_contract("TerminalMenus.numoptions(RadioMenu)", numoptions, (RadioMenu{Config},))
check_proved_contract("TerminalMenus.numoptions(MultiSelectMenu)", numoptions, (MultiSelectMenu{MultiSelectConfig},))

# --- REPL.History ---
@contract addcache!(cache::Vector{T}, state::Unsigned, new::T) where {T} begin
    @ensures length(cache) >= @old(length(cache)) && length(cache) <= @old(length(cache)) + 1
end
check_proved_contract("REPL.History.addcache!(Vector{Int}, UInt8, Int)", addcache!, (Vector{Int}, UInt8, Int))

# ============================================================================
# 2. `audit_inbounds` Safety Audits on Real Stdlib Methods
# ============================================================================
print_section("2. audit_inbounds Audits on Real Stdlib Methods")

for (label, fn, tt) in [
    ("Base._clear_annotations_in_region!", Base._clear_annotations_in_region!, (Vector{Base.RegionAnnotation}, UnitRange{Int})),
    ("Markdown.colwidths", Markdown.colwidths, (Vector{Vector{String}},)),
    ("REPL.History.matchregions", matchregions, (FilterSpec, String)),
    ("Base.iterate(RegionIterator)", Base.iterate, (Base.RegionIterator{String}, Int)),
]
    rep = audit_inbounds(fn, tt)
    n_proved = count(s -> s.status === :proved, rep.sites)
    println("  [AUDIT]  ", rpad(label, 48), " proved=", n_proved, "/", length(rep.sites),
            " statuses=", [s.status for s in rep.sites])
    if label == "Markdown.colwidths"
        @assert n_proved == length(rep.sites) && n_proved >= 1
    elseif label == "Base._clear_annotations_in_region!"
        @assert n_proved >= 1
    end
end

# ============================================================================
# 3. `Compiler.ContractsPass` Verification-Guided Boundscheck Folding
# ============================================================================
print_section("3. Compiler.ContractsPass Boundscheck Folding (All 5 Stdlibs)")

# StyledStrings & Base.AnnotatedString / AnnotatedIOBuffer
check_pass_fold("Base._clear_annotations_in_region!", Base._clear_annotations_in_region!, (Vector{Base.RegionAnnotation}, UnitRange{Int}); expect_min_folds=3)
check_pass_fold("Base._insert_annotations!", Base._insert_annotations!, (Vector{Base.RegionAnnotation}, Vector{Base.RegionAnnotation}, Int); expect_min_folds=1)
check_pass_fold("Base.eachregion(AnnotatedString)", Base.eachregion, (Base.AnnotatedString{String},); expect_min_folds=3)
check_pass_fold("StyledStrings.getface(Vector{Annotation})", StyledStrings.getface, (Vector{Base.Annotation},); expect_min_folds=2)

# JuliaSyntaxHighlighting
check_pass_fold("JuliaSyntaxHighlighting._hl_annotations", JuliaSyntaxHighlighting._hl_annotations,
                (String, Base.JuliaSyntax.GreenNode{Base.JuliaSyntax.SyntaxHead}); expect_min_folds=7)
check_pass_fold("JuliaSyntaxHighlighting.highlight(String)", JuliaSyntaxHighlighting.highlight, (String,); expect_min_folds=8)

# Markdown
check_pass_fold("Markdown.colwidths", Markdown.colwidths, (Vector{Vector{String}},); expect_min_folds=1)
check_pass_fold("Markdown.plain(Vector)", Markdown.plain, (IOBuffer, Vector{Any}); expect_min_folds=1)
check_pass_fold("Markdown.rst(Vector)", Markdown.rst, (IOBuffer, Vector{Any}); expect_min_folds=1)
check_pass_fold("Markdown.rowlength!", Markdown.rowlength!, (Vector{String}, Int); expect_min_folds=1)
check_pass_fold("Markdown.parsealign", Markdown.parsealign, (Vector{SubString{String}},); expect_min_folds=1)

# REPL (History, StylingPasses, docview)
check_pass_fold("REPL.StylingPasses.merge_annotations", REPL.StylingPasses.merge_annotations, (Vector{Base.AnnotatedString{String}},); expect_min_folds=1)
check_pass_fold("REPL.StylingPasses.find_enclosing_parens", REPL.StylingPasses.find_enclosing_parens,
                (String, Base.JuliaSyntax.GreenNode{Base.JuliaSyntax.SyntaxHead}, Int); expect_min_folds=1)
check_pass_fold("REPL.History.matchregions", matchregions, (FilterSpec, String); expect_min_folds=1)
check_pass_fold("REPL.History.filterchunkrev!", filterchunkrev!, (Vector{HistEntry}, Vector{HistEntry}, FilterSpec, Int); expect_min_folds=1)
check_pass_fold("REPL.matchinds", REPL.matchinds, (String, String); expect_min_folds=1)
check_pass_fold("REPL.levenshtein", REPL.levenshtein, (String, String); expect_min_folds=1)

# InteractiveUtils
check_pass_fold("InteractiveUtils.print_llvm_tokens", InteractiveUtils.print_llvm_tokens, (IOBuffer, String); expect_min_folds=10)
check_pass_fold("InteractiveUtils.print_llvm_operand", InteractiveUtils.print_llvm_operand, (IOBuffer, String); expect_min_folds=10)
check_pass_fold("InteractiveUtils.print_warntype_mi", InteractiveUtils.print_warntype_mi, (IOBuffer, Core.MethodInstance); expect_min_folds=10)
check_pass_fold("InteractiveUtils.print_native_tokens", InteractiveUtils.print_native_tokens, (IOBuffer, String, Val{:arm}); expect_min_folds=10)

# ============================================================================
# 4. Same-MethodInstance Dual-CodeInstance Handoff (Domain Kernel)
# ============================================================================
print_section("4. Dual-CodeInstance Verified-Caller Handoff (Domain Kernel)")

# Models the core index-safe region/column slice pattern used across
# Markdown table formatting and StyledStrings annotation clamping.
@noinline function clamp_region_spans!(out::Vector{Int}, starts::Vector{Int}, stops::Vector{Int})
    n = length(out)
    for i in 1:n
        s = starts[i]
        e = stops[i]
        out[i] = e >= s ? (e - s + 1) : 0
    end
    return out
end

@contract clamp_region_spans!(out::Vector{Int}, starts::Vector{Int}, stops::Vector{Int}) begin
    @requires length(out) <= length(starts) && length(out) <= length(stops)
    @ensures length(out) == @old(length(out))
end

function format_region_spans!(out::Vector{Int}, starts::Vector{Int}, stops::Vector{Int})
    (length(out) <= length(starts) && length(out) <= length(stops)) ||
        throw(DimensionMismatch("output vector exceeds span arrays"))
    return clamp_region_spans!(out, starts, stops)
end

rep_crs = verify(clamp_region_spans!, (Vector{Int}, Vector{Int}, Vector{Int}))
@assert all(o -> o.status === :proved, rep_crs.obligations)
push!(proved_contracts, "clamp_region_spans! (domain kernel)")

handoff_stats = CP.PassStats()
handoff_interp = CP.ContractVerifyingInterpreter(; stats = handoff_stats)
ir_caller, _ = CP.code_ircode_verified(format_region_spans!, (Vector{Int}, Vector{Int}, Vector{Int}); interp = handoff_interp)
if !CHECK_BOUNDS_YES
    @assert handoff_stats.dual_entry_handoffs >= 1 "Expected dual-entry handoff, got $(handoff_stats.dual_entry_handoffs)"
    @assert handoff_stats.folded_boundschecks >= 3 "Expected >= 3 folded boundschecks in unchecked callee, got $(handoff_stats.folded_boundschecks)"
end
push!(folded_totals, "clamp_region_spans! (dual-entry handoff)" => handoff_stats.folded_boundschecks)
println("  [HANDOFF] format_region_spans! -> clamp_region_spans!: ",
        "handoffs=", handoff_stats.dual_entry_handoffs,
        " folded_bc=", handoff_stats.folded_boundschecks)

# Runtime sanity check
@assert format_region_spans!(zeros(Int, 3), [1, 5, 10], [3, 4, 15]) == [3, 0, 6]

# ============================================================================
# 5. Documented Stage 1 Verifier Gaps Exposed by Real Stdlib Contracts
# ============================================================================
print_section("5. Stage 1 Verifier Gaps Exposed by Real Stdlib Routines")

@contract JuliaSyntaxHighlighting.paren_type(k::Base.JuliaSyntax.Kind) begin
    @ensures ((d, _),) -> -1 <= d && d <= 1
end
record_gap("JuliaSyntaxHighlighting.paren_type", JuliaSyntaxHighlighting.paren_type, (Base.JuliaSyntax.Kind,),
           "tuple-destructuring @ensures on mixed-type Tuple{Int,Symbol} skipped")

@contract Markdown.padding(width, twidth, a) begin
    @requires 0 <= width && width <= twidth
    @ensures ((l, r),) -> l >= 0 && r >= 0
end
record_gap("Markdown.padding", Markdown.padding, (Int, Int, Symbol),
           "tuple-destructuring @ensures with Float64 floor/ceil skipped")

@contract Markdown.rowlength!(row, len) begin
    @requires len >= 0
    @ensures length(row) == len
end
record_gap("Markdown.rowlength!", Markdown.rowlength!, (Vector{String}, Int),
           "while-loop push!/pop! length convergence not synthesized")

@contract page_up!(m::AbstractMenu, cursor::Int, lastoption::Int) begin
    @requires 1 <= cursor && cursor <= lastoption && m.pagesize >= 1
    @ensures r -> 1 <= r && r <= lastoption
end
record_gap("TerminalMenus.page_up!", page_up!, (RadioMenu{Config}, Int, Int),
           "custom getproperty(:pagesize) + signed subtraction overflow bound")

@contract Base.annotations(s::Base.AnnotatedString, pos::UnitRange{<:Integer}) begin
    @ensures r -> length(r) <= length(s.annotations)
end
record_gap("Base.annotations(AnnotatedString, UnitRange)", Base.annotations, (Base.AnnotatedString{String}, UnitRange{Int}),
           "struct-field length relation length(r) <= length(s.annotations) outside Stage 1")

@contract complete_from_list!(suggestions::Vector{Completion}, T::Type, list::Vector{String}, s::String) begin
    @ensures length(suggestions) >= @old(length(suggestions))
end
record_gap("REPLCompletions.complete_from_list!", complete_from_list!,
           (Vector{Completion}, Type{KeywordCompletion}, Vector{String}, String),
           "monotonic length across abstract Vector{Completion} push! loop")

# ============================================================================
# Summary
# ============================================================================
print_section("Wave 3D Formalization Summary")
total_folded = sum(last, folded_totals)
println("  Proved @contract specifications : ", length(proved_contracts))
println("  Boundschecks folded (PassStats) : ", total_folded, CHECK_BOUNDS_YES ? " (--check-bounds=yes)" : "")
println("  Dual-entry handoffs             : ", handoff_stats.dual_entry_handoffs)
println("  Documented Stage 1 verifier gaps: ", length(verifier_gaps))
println("  Status: ALL CHECKS PASSED")
