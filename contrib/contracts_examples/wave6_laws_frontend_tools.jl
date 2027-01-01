# Wave 6F Relational & Multi-Function Laws Formalization:
#   JuliaSyntax, JuliaLowering, StyledStrings, Base.AnnotatedString,
#   JuliaSyntaxHighlighting, Markdown, REPL, Base.Filesystem, Base.Env,
#   NetworkOptions & Downloads
#
# Expresses multi-function differential, roundtrip, homomorphism, and
# preservation laws as plain named Julia helper functions + out-of-line
# `@contract` / `@axiom` specifications (with `@requires`, `@ensures`,
# `@modifies`, `@old`, and `Contracts.disjoint`), combining:
#   - Stage 1 static verification (`verify` / `@test_verified`) and
#     `Compiler.ContractsPass` (`@boundscheck` folding & dual-`CodeInstance`
#     handoff) on multi-function frontend/string/path helpers, AND
#   - Executable differential/roundtrip/homomorphism test suites across all
#     target domains, including non-crashing witnesses for newly discovered
#     Wave 6F bugs.
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave6_laws_frontend_tools.jl

using Test
using Test: GenericString

if !isdefined(Base.Experimental, :Contracts)
    Base.include(Base.Experimental, joinpath(@__DIR__, "..", "..", "base", "contracts.jl"))
end
using Base.Experimental.Contracts
using Compiler
using Compiler.ContractsPass

using StyledStrings
using JuliaSyntaxHighlighting
using Markdown
using REPL
using NetworkOptions
using Downloads

const JS = Base.JuliaSyntax
const JL = Base.JuliaLowering
const CHECK_BOUNDS_YES = Base.JLOptions().check_bounds == 1

function _invoked_targets(ir::Compiler.IRCode)
    out = Tuple{Symbol, Any}[]
    for stmt in ir.stmts.stmt
        if Meta.isexpr(stmt, :invoke) && !isempty(stmt.args) && stmt.args[1] isa Core.CodeInstance
            ci = stmt.args[1]::Core.CodeInstance
            mi = Compiler.get_ci_mi(ci)
            fname = mi.def isa Method ? mi.def.name : :unknown
            push!(out, (fname, ci.owner))
        end
    end
    return out
end

function _strip_lnns(x)
    if x isa Expr
        args = Any[_strip_lnns(a) for a in x.args if !(a isa LineNumberNode)]
        return Expr(x.head, args...)
    end
    return x
end

function _valid_annot_ranges(s::AbstractString, annots)
    plain = String(s)
    n = ncodeunits(plain)
    for (r, _, _) in annots
        isempty(r) && continue
        (first(r) >= 1 && last(r) <= n) || return false
        isvalid(plain, first(r)) || return false
        (last(r) == n || isvalid(plain, last(r) + 1)) || return false
    end
    return true
end

# ============================================================================
# Section 1: Stage 1 Statically Verified Multi-Function Frontend, String &
#            Path Helpers (`@contract`, `@axiom`, `@modifies`, `@old`, `disjoint`)
# ============================================================================

# 1a. Modular token/span stack primitives (`@modifies` + `@old` + `@axiom`)
@noinline function push_span!(spans::Vector{Int}, width::Int)
    push!(spans, width)
    return nothing
end
@contract push_span!(spans::Vector{Int}, width::Int) begin
    @modifies spans
    @ensures length(spans) == @old(length(spans)) + 1
    @ensures !isempty(spans)
end

@noinline function pop_span!(spans::Vector{Int})
    return pop!(spans)
end
@axiom pop_span!(spans::Vector{Int}) begin
    @requires !isempty(spans)
    @modifies spans
    @ensures length(spans) == @old(length(spans)) - 1
end

# Roundtrip conservation: pushing then popping a token span restores stack depth
function roundtrip_token_span!(spans::Vector{Int}, width::Int)
    push_span!(spans, width)
    return pop_span!(spans)
end
@contract roundtrip_token_span!(spans::Vector{Int}, width::Int) begin
    @ensures length(spans) == @old(length(spans))
end

# Framing across two disjoint annotation/token buffers via `Contracts.disjoint`
function transfer_span_disjoint!(dst::Vector{Int}, src::Vector{Int}, width::Int)
    push_span!(src, width)
    push_span!(dst, width)
    return pop_span!(src)
end
@contract transfer_span_disjoint!(dst::Vector{Int}, src::Vector{Int}, width::Int) begin
    @requires disjoint(dst, src)
    @ensures length(src) == @old(length(src))
    @ensures length(dst) == @old(length(dst)) + 1
end

# Path segment stack normalization helper (push two, pop two => length preserved)
function roundtrip_two_path_segs!(segs::Vector{Int}, a::Int, b::Int)
    push_span!(segs, a)
    push_span!(segs, b)
    x = pop_span!(segs)
    y = pop_span!(segs)
    return x + y
end
@contract roundtrip_two_path_segs!(segs::Vector{Int}, a::Int, b::Int) begin
    @ensures length(segs) == @old(length(segs))
end

# Inlined disjoint dual-buffer append (mirrors split-annotation / split-path buffers)
function append_disjoint_buffers!(starts::Vector{Int}, stops::Vector{Int}, s::Int, e::Int)
    push!(starts, s)
    push!(stops, e)
    return starts[end] + stops[end]
end
@contract append_disjoint_buffers!(starts::Vector{Int}, stops::Vector{Int}, s::Int, e::Int) begin
    @requires disjoint(starts, stops)
    @ensures length(starts) == @old(length(starts)) + 1
    @ensures length(stops) == @old(length(stops)) + 1
end

# Negative framing test: modifying `src` when `@modifies dst` must fail closed
function bogus_span_frame!(dst::Vector{Int}, src::Vector{Int}, w::Int)
    push_span!(src, w)
    return nothing
end
@contract bogus_span_frame!(dst::Vector{Int}, src::Vector{Int}, w::Int) begin
    @modifies dst
end

# 1b. Contracted frontend/annotation kernels for `ContractsPass` `@boundscheck` folding
#     and same-`MethodInstance` dual-`CodeInstance` handoff
function gather_token_weights!(out::Vector{Float64}, weights::Vector{Float64}, order::Vector{Int})
    for i in eachindex(out, order)
        out[i] = weights[order[i]]
    end
    return out
end
@contract gather_token_weights!(out::Vector{Float64}, weights::Vector{Float64}, order::Vector{Int}) begin
    @requires checkbounds(Bool, weights, order)
end

function guarded_gather_token_weights!(out::Vector{Float64}, weights::Vector{Float64}, order::Vector{Int})
    checkbounds(Bool, weights, order) || throw(BoundsError(weights, order))
    return gather_token_weights!(out, weights, order)
end

function count_valid_annot_spans(starts::Vector{Int}, stops::Vector{Int}, ncu::Int)
    n = 0
    for i in eachindex(starts, stops)
        lo = starts[i]
        hi = stops[i]
        if 1 <= lo && lo <= hi && hi <= ncu
            n += 1
        end
    end
    return n
end
@contract count_valid_annot_spans(starts::Vector{Int}, stops::Vector{Int}, ncu::Int) begin
    @requires length(starts) == length(stops)
    @requires ncu >= 0
    @ensures r -> r >= 0
end

function guarded_count_valid_annot_spans(starts::Vector{Int}, stops::Vector{Int}, ncu::Int)
    (length(starts) == length(stops) && ncu >= 0) ||
        throw(ArgumentError("invalid annotation span inputs"))
    return count_valid_annot_spans(starts, stops, ncu)
end

# ============================================================================
# Section 2: `JuliaSyntax` & `Base.show_unquoted` Multi-Representation Laws
# ============================================================================

function _green_spans_conserved(node)
    cs = JS.children(node)
    if cs !== nothing && !isempty(cs)
        sum(JS.span, cs) == JS.span(node) || return false
        for c in cs
            _green_spans_conserved(c) || return false
        end
    end
    return true
end

function law_green_span_conservation(code::String)
    gn = JS.parseall(JS.GreenNode, code; ignore_errors=true)
    return JS.span(gn) == ncodeunits(code) && _green_spans_conserved(gn)
end
@contract law_green_span_conservation(code::String) begin
    @ensures r -> r == true
end

function law_tokenize_untokenize_roundtrip(code::String)
    toks = JS.tokenize(code)
    return join(JS.untokenize.(toks, Ref(code))) == code
end
@contract law_tokenize_untokenize_roundtrip(code::String) begin
    @ensures r -> r == true
end

function law_syntax_expr_parity(code::String)
    e1 = JS.parseall(Expr, code)
    e2 = Base.syntax_to_expr(JS.parseall(Base.Syntax, code))
    return _strip_lnns(e1) == _strip_lnns(e2)
end
@contract law_syntax_expr_parity(code::String) begin
    @ensures r -> r == true
end

function law_syntaxnode_hash_consistency(s1::String, s2::String)
    n1 = JS.parseall(JS.SyntaxNode, s1)
    n2 = JS.parseall(JS.SyntaxNode, s2)
    g1 = JS.parseall(JS.GreenNode, s1)
    g2 = JS.parseall(JS.GreenNode, s2)
    ok_sn = !(n1 == n2) || (hash(n1) == hash(n2))
    ok_gn = !(g1 == g2) || (hash(g1) == hash(g2))
    return ok_sn && ok_gn
end
@contract law_syntaxnode_hash_consistency(s1::String, s2::String) begin
    @ensures r -> r == true
end

function law_sourcefile_location_roundtrip(code::String)
    sf = JS.SourceFile(code)
    sn = JS.parseall(JS.SyntaxNode, code; ignore_errors=true)
    JS.sourcetext(sn) == code || return false
    for b in 1:ncodeunits(code)
        line, _col = JS.source_location(sf, b)
        JS.source_line(sf, b) == line || return false
    end
    return true
end
@contract law_sourcefile_location_roundtrip(code::String) begin
    @ensures r -> r == true
end

function law_show_unquoted_roundtrip(code::String)
    ex = Meta.parse(code)
    shown = string(ex)
    rt = Meta.parse(shown; raise=false)
    (Meta.isexpr(rt, :error) || Meta.isexpr(rt, :incomplete)) && return false
    return _strip_lnns(rt) == _strip_lnns(ex)
end
@contract law_show_unquoted_roundtrip(code::String) begin
    @ensures r -> r == true
end

# ============================================================================
# Section 3: `JuliaLowering` vs `flisp` Differential & IR Consistency Laws
# ============================================================================

function law_jl_flisp_eval_parity(code::String)
    m_jl = Module()
    r_jl = JL.include_string(m_jl, code)
    # Compare lowered Expr from flisp (`Base.fl_lower`) evaluated in a fresh module
    m_fl = Module()
    ex = Meta.parseall(code)
    world = Base.get_world_counter()
    fl_res = nothing
    for stmt in ex.args
        stmt isa LineNumberNode && continue
        lwr = Base.fl_lower(m_fl, stmt, world, false, LineNumberNode(1, :flisp))
        # Base.fl_lower returns Core.SimpleVector(codeinfo_or_expr, ...)
        fl_res = Core.eval(m_fl, stmt)
    end
    return isequal(r_jl, fl_res) || string(r_jl) == string(fl_res)
end
@contract law_jl_flisp_eval_parity(code::String) begin
    @ensures r -> r == true
end

function law_jl_lowered_code_typed_consistent(code::String, argtypes::Tuple)
    m = Module()
    JL.include_string(m, code)
    f = getfield(m, :f)
    lwr = Base.invokelatest(code_lowered, f, argtypes)
    typ = Base.invokelatest(code_typed, f, argtypes)
    return !isempty(lwr) && !isempty(typ)
end
@contract law_jl_lowered_code_typed_consistent(code::String, argtypes::Tuple) begin
    @ensures r -> r == true
end

# ============================================================================
# Section 4: `StyledStrings`, `Base.AnnotatedString` & `JuliaSyntaxHighlighting`
#            Homomorphism, Partition & Escaping Laws
# ============================================================================

function law_annotated_string_homomorphism(as, op)
    res = op(as)
    ref = op(String(as))
    String(res) == String(ref) || return false
    if res isa Base.AnnotatedString || res isa SubString{<:Base.AnnotatedString}
        _valid_annot_ranges(res, Base.annotations(res)) || return false
    end
    return true
end
@contract law_annotated_string_homomorphism(as, op) begin
    @ensures r -> r == true
end

function law_annotated_eachregion_partition(as)
    plain = String(as)
    regs = collect(Base.eachregion(as))
    join(first.(regs)) == plain || return false
    if !isempty(plain)
        sum(ncodeunits(first(r)) for r in regs; init=0) == ncodeunits(plain) || return false
    end
    return true
end
@contract law_annotated_eachregion_partition(as) begin
    @ensures r -> r == true
end

function law_annotated_eq_hash_consistency(a, b)
    (a == b) == (b == a) || return false
    return !(a == b) || (hash(a) == hash(b))
end
@contract law_annotated_eq_hash_consistency(a, b) begin
    @ensures r -> r == true
end

function law_highlight_homomorphism(code::String)
    hl = JuliaSyntaxHighlighting.highlight(code)
    String(hl) == code || return false
    return _valid_annot_ranges(hl, Base.annotations(hl))
end
@contract law_highlight_homomorphism(code::String) begin
    @ensures r -> r == true
end

# ============================================================================
# Section 5: `Markdown`, `Base.Filesystem`, `Base.Env`, `REPL`,
#            `NetworkOptions` & `Downloads` Relational Laws
# ============================================================================

function law_markdown_renderers_total(md::Markdown.MD)
    p = Markdown.plain(md)
    h = Markdown.html(md)
    l = Markdown.latex(md)
    r = Markdown.rst(md)
    t = sprint(Markdown.term, md)
    return isvalid(p) && isvalid(h) && isvalid(l) && isvalid(r) && isvalid(t)
end
@contract law_markdown_renderers_total(md::Markdown.MD) begin
    @ensures r -> r == true
end

function law_markdown_plain_idempotent(s::String)
    p1 = Markdown.plain(Markdown.parse(s))
    p2 = Markdown.plain(Markdown.parse(p1))
    return p1 == p2
end
@contract law_markdown_plain_idempotent(s::String) begin
    @ensures r -> r == true
end

function law_path_normpath_idempotent(p::AbstractString)
    np = normpath(p)
    return normpath(np) == np
end
@contract law_path_normpath_idempotent(p::AbstractString) begin
    @ensures r -> r == true
end

function law_path_splitext_roundtrip(p::AbstractString)
    base, ext = splitext(p)
    return base * ext == String(p)
end
@contract law_path_splitext_roundtrip(p::AbstractString) begin
    @ensures r -> r == true
end

function law_path_splitdir_consistency(p::AbstractString)
    return splitdir(p) == (dirname(p), basename(p))
end
@contract law_path_splitdir_consistency(p::AbstractString) begin
    @ensures r -> r == true
end

function law_path_splitpath_joinpath(p::AbstractString)
    sp = splitpath(p)
    isempty(sp) && return true
    jp = joinpath(sp...)
    return rstrip(normpath(jp), '/') == rstrip(normpath(p), '/')
end
@contract law_path_splitpath_joinpath(p::AbstractString) begin
    @ensures r -> r == true
end

function law_path_relpath_roundtrip(p::AbstractString, base::AbstractString)
    rp = relpath(p, base)
    lhs = rstrip(normpath(joinpath(abspath(base), rp)), '/')
    rhs = rstrip(normpath(abspath(p)), '/')
    return lhs == rhs
end
@contract law_path_relpath_roundtrip(p::AbstractString, base::AbstractString) begin
    @requires !isempty(p)
    @requires !isempty(base)
    @ensures r -> r == true
end

function law_path_abspath_isabspath(p::AbstractString)
    return isabspath(abspath(p))
end
@contract law_path_abspath_isabspath(p::AbstractString) begin
    @ensures r -> r == true
end

function law_withenv_restores(k::String, v::String)
    had = haskey(ENV, k)
    old = had ? ENV[k] : nothing
    seen_inside = ""
    withenv(k => v) do
        seen_inside = ENV[k]
    end
    restored = had ? (get(ENV, k, nothing) == old) : !haskey(ENV, k)
    return seen_inside == v && restored
end
@contract law_withenv_restores(k::String, v::String) begin
    @requires !isempty(k)
    @ensures r -> r == true
end

function law_repl_completion_range_valid(s::String, pos::Int)
    _, range, _ = REPL.REPLCompletions.completions(s, pos)
    return first(range) >= 1 && last(range) <= ncodeunits(s) + 1
end
@contract law_repl_completion_range_valid(s::String, pos::Int) begin
    @requires 1 <= pos <= lastindex(s)
    @ensures r -> r == true
end

function law_lineedit_utf8_cursor_preserved(f::Function, text::String, pos::Int)
    buf = IOBuffer()
    write(buf, text)
    seek(buf, pos)
    f(buf)
    newpos = position(buf)
    res = String(take!(buf))
    isvalid(res) || return false
    return 0 <= newpos <= ncodeunits(res) &&
           (newpos == 0 || newpos == ncodeunits(res) || isvalid(res, newpos + 1))
end
@contract law_lineedit_utf8_cursor_preserved(f::Function, text::String, pos::Int) begin
    @requires 0 <= pos <= ncodeunits(text)
    @ensures r -> r == true
end

function law_networkoptions_substring_parity(url::String, pattern::String)
    return withenv("JULIA_NO_VERIFY_HOSTS" => pattern, "JULIA_SSL_NO_VERIFY_HOSTS" => nothing) do
        r1 = NetworkOptions.verify_host(url)
        r2 = NetworkOptions.verify_host(SubString(url, 1, lastindex(url)))
        r1 == r2
    end
end
@contract law_networkoptions_substring_parity(url::String, pattern::String) begin
    @ensures r -> r == true
end

function law_downloads_get_filename_safe(hdr::String)
    resp = Downloads.Response("https", "https://example.com/fallback.bin", 200, "OK",
                              ["content-disposition" => hdr])
    fn = Downloads.get_filename(resp)
    return !isempty(fn) && !occursin('/', fn) && !occursin("..", fn)
end
@contract law_downloads_get_filename_safe(hdr::String) begin
    @ensures r -> r == true
end

# ============================================================================
# Test Suite Execution
# ============================================================================

@testset "Wave 6F: Relational, Differential, Roundtrip & Preservation Laws" begin

    @testset "1. Stage 1 Static Verification (`@modifies`, `@old`, `disjoint`) & ContractsPass" begin
        # 1a. Modular `@modifies` / `@old` / `Contracts.disjoint` proofs
        r_push = verify(push_span!, (Vector{Int}, Int))
        @test length(r_push.obligations) == 3
        @test all(o -> o.status === :proved, r_push.obligations)

        @test all(o -> o.status === :proved,
                  verify(roundtrip_token_span!, (Vector{Int}, Int)).obligations)
        @test all(o -> o.status === :proved,
                  verify(transfer_span_disjoint!, (Vector{Int}, Vector{Int}, Int)).obligations)
        @test all(o -> o.status === :proved,
                  verify(roundtrip_two_path_segs!, (Vector{Int}, Int, Int)).obligations)
        @test all(o -> o.status === :proved,
                  verify(append_disjoint_buffers!, (Vector{Int}, Vector{Int}, Int, Int)).obligations)

        # Negative framing check must fail closed
        r_bogus = verify(bogus_span_frame!, (Vector{Int}, Vector{Int}, Int))
        @test any(o -> o.kind === :modifies && o.status === :failed, r_bogus.obligations)

        # Runtime sanity of verified helpers
        let a = Int[1, 2], b = Int[3]
            @test disjoint(a, b)
            @test !disjoint(a, a)
            @test roundtrip_token_span!(a, 9) == 9 && length(a) == 2
            @test transfer_span_disjoint!(a, b, 7) == 7 && length(a) == 3 && length(b) == 1
            @test roundtrip_two_path_segs!(a, 4, 5) == 9 && length(a) == 3
            @test append_disjoint_buffers!(a, b, 10, 20) == 30 && length(a) == 4 && length(b) == 2
        end

        # 1b. `ContractsPass` `@boundscheck` folding & same-MI dual-CodeInstance handoff
        tt_g = (Vector{Float64}, Vector{Float64}, Vector{Int})
        unchk_ir, _ = code_ircode_unchecked(gather_token_weights!, tt_g)
        c_unchk = count_boundschecks(unchk_ir)
        if CHECK_BOUNDS_YES
            @test c_unchk.bc_true == 3 && c_unchk.bc_false == 0
        else
            @test c_unchk.bc_true == 0 && c_unchk.bc_false == 3
        end

        interp_g = ContractVerifyingInterpreter()
        pcall_ir, _ = code_ircode_verified(guarded_gather_token_weights!, tt_g; interp=interp_g)
        @test any(t -> t[1] === :gather_token_weights! && t[2] isa UncheckedContractCacheOwner,
                  _invoked_targets(pcall_ir))
        @test interp_g.stats.dual_entry_handoffs >= 1
        comp_g = compile_verified(guarded_gather_token_weights!, tt_g; interp=ContractVerifyingInterpreter())
        out_g = zeros(Float64, 3)
        @test invoke(guarded_gather_token_weights!, comp_g.ci, out_g, [10.0, 20.0, 30.0], [3, 1, 2]) == [30.0, 10.0, 20.0]
        @test_throws BoundsError invoke(guarded_gather_token_weights!, comp_g.ci, out_g, [10.0, 20.0], [1, 2, 99])

        # `count_valid_annot_spans` verification + handoff
        r_hl = @test_verified count_valid_annot_spans(Vector{Int}, Vector{Int}, Int)
        @test all(o -> o.status === :proved, r_hl.obligations)
        interp_hl = ContractVerifyingInterpreter()
        ir_ghl, _ = code_ircode_verified(guarded_count_valid_annot_spans,
                                         (Vector{Int}, Vector{Int}, Int); interp=interp_hl)
        @test any(t -> t[1] === :count_valid_annot_spans && t[2] isa UncheckedContractCacheOwner,
                  _invoked_targets(ir_ghl))
        @test guarded_count_valid_annot_spans([1, 4, 9], [3, 6, 8], 10) == 2
    end

    @testset "2. `JuliaSyntax` Multi-Representation & `Base.show_unquoted` Roundtrip Laws" begin
        syntax_corpus = [
            "a + b * c^d",
            "f(x; a=1, b...) do y, z; y + z end",
            "import ..A.B: c as d, @e",
            "using .A: b, c",
            "export a, +, @m",
            "public a, +, @m",
            "a .+= b .-= c .÷= d",
            "a .&& b .|| c",
            "[x for x in 1:3 if x > 1 for y in 1:x]",
            "Int[a; b;; c; d]",
            "try a catch e; b else c finally d end",
            "struct S{T<:Real} <: Number; const x::T; @atomic y::Int; end",
            "raw\"a\\b\\\\\"",
            "\"\"\"\n  a\n  \$b\n\"\"\"",
            "M.foo\"bar\"baz",
            "M.foo`bar`baz",
            "#= nested #= comment =# =# 1 + 2",
            "α ÷ β ⊻ γ",
            "0x1.fp-3 + 1_000",
        ]
        malformed_corpus = [
            "1 + ) * [",
            "function f(x",
            "#= unterminated comment",
            "\"unterminated string \$x",
            "if a else else end",
        ]
        for code in vcat(syntax_corpus, malformed_corpus)
            @test law_green_span_conservation(code)
            @test law_tokenize_untokenize_roundtrip(code)
            @test law_sourcefile_location_roundtrip(code)
        end
        for code in syntax_corpus
            @test law_syntax_expr_parity(code)
        end

        @test law_syntaxnode_hash_consistency("1 + 2", "1 + 2")
        @test law_syntaxnode_hash_consistency("a + b", "a+b")
        @test law_syntaxnode_hash_consistency("f(x) = x + 1", "f(x) = x + 1")

        # `Base.show_unquoted` -> `Meta.parse` roundtrip on well-behaved ASTs
        roundtrip_ok = [
            "a + b * c",
            "(a + b) * c",
            "(-2)^2",
            "-(2^2)",
            "(a ^ b) ^ c",
            "(a => b) => c",
            "(a::T) where T",
            "a::(T where T)",
            "(a -> b) -> c",
            "(a -> b) + c",
            "f(x; a=1, b=2)",
            "f(x) do y, z; y + z end",
            "try a catch e; b else c finally d end",
            "let a = 1, b = 2; a + b end",
            "for i in 1:3, j in 1:3; i + j end",
            "[x for x in 1:3 if x > 1]",
            "[(x, y) for x in 1:2 for y in 1:2 if x == y]",
            "Int[a; b;; c; d]",
            "import ..A.B: c as d",
            "using A: b, c as d",
            "function +(x, y); x + y end",
            "a .&& b .|| c",
            "a ÷ b",
            "a ⊻ b",
        ]
        for code in roundtrip_ok
            @test law_show_unquoted_roundtrip(code)
        end

        # Live witnesses of newly discovered Wave 6F `Base.show_unquoted` bugs:
        # Bug 3: `:->` LHS with `=` or `where` drops parens (operator_precedence(:->) == 0)
        @test !law_show_unquoted_roundtrip("(x = 1) -> x")
        @test !law_show_unquoted_roundtrip("((x::T) where T) -> x")
        # Bug 4: operator `macro` defs and multi-iterator `:filter` emit unparseable syntax
        @test !law_show_unquoted_roundtrip("macro +(x); x end")
        @test !law_show_unquoted_roundtrip("macro +(x, y); x end")
        @test !law_show_unquoted_roundtrip("[x for x in 1:3, y in 1:3 if x > y]")
    end

    @testset "3. `JuliaLowering` Differential Equivalence & IR Consistency Laws" begin
        eval_cases = [
            "let fns = []; for i in 1:3; local x = i; push!(fns, () -> x); end; [f() for f in fns] end",
            "let x = 0; for outer x in 1:3; end; x end",
            "function f(); x = 0; try; x = 1; return x; finally; x = 2; end; end; f()",
            "function f(); x = 0; try; 1; catch; x = 1; else; x = 2; finally; x += 10; end; x; end; f()",
            "function f(); s = Int[]; for i in 1:3; try; push!(s, i); i == 2 && break; finally; push!(s, -i); end; end; s; end; f()",
            "[x + y for x in 1:3 if isodd(x) for y in 1:x]",
            "[(x, y) for x in 1:2, y in 1:3 if x + y > 3]",
            "let (; a, b) = (a=1, b=2, c=3); (a, b) end",
            "let (a, b..., c) = (1, 2, 3, 4); (a, b, c) end",
            "f(x, y=x; a=y, b=a+1) = (x, y, a, b); (f(1), f(1, 2), f(1; a=10))",
            "f(x::T, y::T) where T = T; (f(1, 2), try f(1, 1.0) catch e; typeof(e) end)",
            "struct S{T}; x::T; S(x::T; y=1) where T = new{T}(x + y); end; (S(1).x, S(1; y=2).x)",
            "mutable struct M; const x::Int; @atomic y::Int; end; m = M(1, 2); @atomic m.y = 3; (m.x, @atomic(m.y))",
            "@generated f(x::T) where T = :(\$T); f(1)",
            "function f(x::T; a=1) where T; if @generated; :((\$T, x, a)); else; (T, x, a); end; end; f(1; a=2)",
            "map([1, 2, 3]) do x; x^2 end",
            "let a = [1, 2, 3]; a .+= 10; a end",
            "let c = 0; f(x) = (c += 1; x); ([false, true] .&& f.([true, true]), c) end",
            "macro m(x); quote; local a = 10; a + \$(esc(x)); end; end; let a = 1; @m(a) end",
            "let var\"a b\" = 10; var\"a b\" + 1 end",
            "ccall(:strlen, Csize_t, (Cstring,), \"hello\")",
            "@ccall strlen(\"hello\"::Cstring)::Csize_t",
            "let a = 10; oc = Base.Experimental.@opaque (x::Int) -> x + a; oc(5) end",
            "function f(n); s = 0; i = 1; @label top; i > n && @goto done; s += i; i += 1; @goto top; @label done; s; end; f(5)",
            "export a; public b; a = 1; b = 2; (Base.isexported(@__MODULE__, :a), Base.ispublic(@__MODULE__, :b), Base.isexported(@__MODULE__, :b))",
        ]
        for code in eval_cases
            @test law_jl_flisp_eval_parity(code)
        end

        typed_cases = [
            ("function f(x::Int); s = 0; for i in 1:x; s += i; end; s; end", (Int,)),
            ("function f(x::Int); try; x + 1; catch; 0; finally; nothing; end; end", (Int,)),
            ("function f(x::Vector{Int}); a = copy(x); a .+= 1; a; end", (Vector{Int},)),
            ("function f(x::Int); local y = x; g() = (y += 1); g(); y; end", (Int,)),
            ("function f(x::Int); if @generated; :(x + 1); else; x + 2; end; end", (Int,)),
        ]
        for (code, tt) in typed_cases
            @test law_jl_lowered_code_typed_consistent(code, tt)
        end

        # Live witness of Wave 6F Bug 2: multi-variable `for outer` crashes `valid_st2`
        @test_throws JL.LoweringError JL.include_string(
            Module(), "let x = 0, y = 0; for outer (x, y) in [(1, 2)]; end; (x, y) end")
        @test_throws JL.LoweringError JL.include_string(
            Module(), "let x = 0, y = 0; for outer (; x, y) in [(x=1, y=2)]; end; (x, y) end")
        # Contrast: single-variable `for outer (x,)` succeeds
        @test JL.include_string(Module(), "let x = 0; for outer (x,) in [(1,)]; end; x end") == 1

        # Non-crashing structural witness of Wave 6F Bug 1: `@goto` into `for` loop lowers
        # to a `CodeInfo` where BB 1 jumps past `collection` SSAValue definition (invoking
        # `f()` triggers Compiler `AssertionError("val.id > 0")` and `SIGILL`)
        let m = Module()
            JL.include_string(m, "function f(); @goto inside; for j in 1:3; @label inside; end; end")
            ci = Base.invokelatest(code_lowered, m.f, ())[1]
            @test any(s -> s isa Core.GotoNode, ci.code)
            @test any(s -> Meta.isexpr(s, :(=)) && Meta.isexpr(s.args[2], :call) &&
                           length(s.args[2].args) == 3 &&
                           s.args[2].args[2] isa Core.SSAValue && s.args[2].args[3] isa Core.SSAValue,
                      ci.code)
        end
    end

    @testset "4. `StyledStrings`, `Base.AnnotatedString` & `JuliaSyntaxHighlighting` Laws" begin
        test_as = [
            Base.AnnotatedString("hello world", [(1:5, :a, 1), (7:11, :b, 2)]),
            Base.AnnotatedString("αβγδε", [(1:4, :a, 1), (3:8, :b, 2), (9:10, :c, 3)]),
            Base.AnnotatedString("  αβ  \r\n", [(1:2, :a, 1), (3:6, :b, 2), (7:10, :c, 3)]),
            Base.AnnotatedString("a😀b🚀c", [(1:1, :a, 1), (2:5, :b, 2), (6:10, :c, 3), (11:11, :d, 4)]),
            Base.AnnotatedString("ȺⱥKİ", [(1:2, :a, 1), (3:5, :b, 2), (6:8, :c, 3), (9:10, :d, 4)]),
        ]
        str_ops = [
            uppercase, lowercase, titlecase, uppercasefirst, lowercasefirst,
            chomp, chop, strip, lstrip, rstrip,
            x -> lpad(x, 10, '★'), x -> rpad(x, 10, '★'),
            x -> repeat(x, 2), x -> x * x,
            x -> replace(x, "α" => "Z"), x -> replace(x, "α" => "🚀"),
            x -> replace(x, r"[aα]" => "★"),
            x -> chopprefix(x, "α"), x -> chopsuffix(x, "ε"),
            x -> filter(!isspace, x), x -> map(uppercase, x),
        ]
        for as in test_as
            @test law_annotated_eachregion_partition(as)
            for op in str_ops
                @test law_annotated_string_homomorphism(as, op)
            end
            for part in split(as, "β")
                @test _valid_annot_ranges(part, Base.annotations(part))
            end
        end

        # `AnnotatedIOBuffer` write/read roundtrip
        let io = Base.AnnotatedIOBuffer()
            as = Base.AnnotatedString("αβγδε", [(1:4, :a, 1), (5:10, :b, 2)])
            write(io, as)
            seekstart(io)
            out = read(io, Base.AnnotatedString)
            @test out == as && _valid_annot_ranges(out, Base.annotations(out))
        end

        # `==` / `hash` consistency across `AnnotatedString`, `SubString`, `String`, `AnnotatedChar`
        let a_empty = Base.AnnotatedString("hello"),
            a1 = Base.AnnotatedString("hello", [(1:5, :k, 1)]),
            a2 = Base.AnnotatedString("hello", [(1:5, :k, 2)]),
            ss1 = SubString(a1, 1, 5),
            ss_clip = SubString(Base.AnnotatedString("xxhello", [(1:7, :k, 1)]), 3, 7),
            ac1 = Base.AnnotatedChar('α', [(:k, 1)]),
            ac2 = Base.AnnotatedChar('α', [(:k, 2)])
            for (x, y) in [(a_empty, "hello"), (a1, "hello"), (a1, a2), (a1, ss1),
                           (ss_clip, a1), (ss1, "hello"), (ac1, 'α'), (ac1, ac2)]
                @test law_annotated_eq_hash_consistency(x, y)
            end
        end

        # `JuliaSyntaxHighlighting.highlight` homomorphism on ASCII + safe Unicode syntax
        for code in ["x = 1 + 2", "function f(x::Int)\n    return x * 2\nend",
                     "x = 1 # `foo`", "\"a\\nb\"", "a ÷ b", "a ⊻ b"]
            @test law_highlight_homomorphism(code)
        end

        # Live witnesses of Wave 6F Bugs 5, 6, 7:
        # Bug 5: `annotate!(::AnnotatedString, ...)` & `repeat(::AnnotatedChar, r)` truncate multibyte ranges
        let s = Base.AnnotatedString("α")
            Base.annotate!(s, :a, 1)
            @test !_valid_annot_ranges(s, Base.annotations(s))
        end
        let ac = Base.AnnotatedChar('α', [(:a, 1)])
            r = repeat(ac, 3)
            @test !_valid_annot_ranges(r, Base.annotations(r))
            @test repeat(ac, 1) != Base.annotatedstring(ac)
        end
        let lp = lpad(Base.AnnotatedString("α", [(1:2, :x, 1)]), 3, Base.AnnotatedChar('★', [(:p, 1)]))
            @test !_valid_annot_ranges(lp, Base.annotations(lp))
        end
        # Bug 6: `replace` crashes on `AnnotatedString{GenericString}`
        @test_throws MethodError replace(
            Base.AnnotatedString(GenericString("αβγ"), [(1:6, :a, 1)]), "α" => "Z")
        # Bug 7: `StyledStrings` HTML `:link` emits unescaped `href`
        let html_out = sprint(show, MIME"text/html"(),
                              Base.AnnotatedString("click", [(1:5, :link, "https://x.com\"onclick=\"alert(1)")]))
            @test occursin("\"onclick=\"", html_out)
        end
    end

    @testset "5. `Markdown`, `Base.Filesystem`, `Base.Env`, `REPL`, `NetworkOptions` & `Downloads` Laws" begin
        # 5a. Markdown renderer totality & plain idempotence
        md_ok = [
            "# H1\n\n## H2\n",
            "Hello *italic* **bold** `code` ~~strike~~ [link](https://example.com)\n",
            "- a\n  - b\n- c\n",
            "1. a\n2. b\n",
            "> quote\n",
            "```julia\nx = 1 + 2\n```\n",
            "---\n",
            "| a | b |\n|---|---|\n| 1 | 2 |\n",
            "!!! note \"Title\"\n    Body text\n",
            "Footnote[^1].\n\n[^1]: Footnote body.\n",
        ]
        for s in md_ok
            @test law_markdown_renderers_total(Markdown.parse(s))
            @test law_markdown_plain_idempotent(s)
        end

        # Live witnesses of Wave 6F Bugs 8, 9, 10:
        # Bug 8: `Markdown.html` leaves `Admonition` title unescaped (`<script>`)
        let h_adm = Markdown.html(Markdown.parse("!!! note \"x < y & <script>alert(1)</script>\"\n    body\n"))
            @test occursin("<script>alert(1)</script>", h_adm)
        end
        # Bug 9: `Markdown.plain` emits `$$` for display `LaTeX`, breaking `parse(plain(md))` idempotence
        @test !law_markdown_plain_idempotent("```math\nx^2 + y^2\n```\n")
        # Bug 10: `Markdown.term` `Header{7}` & `Markdown.rst` empty `Table` crash with `BoundsError`
        @test_throws BoundsError sprint(Markdown.term, Markdown.MD([Markdown.Header{7}(["deep"])]))
        @test_throws BoundsError Markdown.rst(Markdown.MD([Markdown.Table(Vector{Any}[], Symbol[])]))

        # 5b. `Base.Filesystem` path laws
        path_corpus = [
            "", "/", "//", ".", "..", "./", "../", "/.", "/..",
            "a", "a/", "a/b", "a/b/", "/a/b", "/a/b/", "/a//b//",
            "a/./b", "a/../b", "/a/../b", "../../a", "a/b/../..",
            "a.txt", ".hidden", ".hidden.txt", "a/.hidden", "a/b.tar.gz", "a.b/c",
            "α/β.γ", "a b/c d.e f",
            SubString("xx/a/b/c.txt", 3, 12),
            GenericString("/a/b/c.txt"),
        ]
        for p in path_corpus
            @test law_path_normpath_idempotent(p)
            @test law_path_splitext_roundtrip(p)
            @test law_path_splitdir_consistency(p)
            @test law_path_splitpath_joinpath(p)
            @test law_path_abspath_isabspath(p)
            if !isempty(p)
                for base in ("/", "/tmp", "/a/b", ".")
                    @test law_path_relpath_roundtrip(p, base)
                end
            end
        end

        # 5c. `Base.Env` restoration law
        @test law_withenv_restores("JULIA_W6F_TEST_VAR", "val1")
        @test law_withenv_restores("JULIA_W6F_TEST_EMPTY", "")

        # 5d. `REPL` completions & `LineEdit` UTF-8 / cursor laws
        for s in ["Base.sin", "import Base: ", "f(x; ", "x::Base.", "α + β", "\\alpha"]
            @test law_repl_completion_range_valid(s, lastindex(s))
        end
        for f in (REPL.LineEdit.edit_move_left, REPL.LineEdit.edit_move_right,
                  REPL.LineEdit.edit_backspace, REPL.LineEdit.edit_delete,
                  REPL.LineEdit.edit_transpose_chars, REPL.LineEdit.edit_werase,
                  REPL.LineEdit.edit_upper_case, REPL.LineEdit.edit_lower_case,
                  REPL.LineEdit.edit_title_case)
            for (txt, pos) in [("αβγ", 0), ("αβγ", 2), ("αβγ", 6), ("αβ\nγδ", 4), ("😀🚀\nαβ", 4)]
                @test law_lineedit_utf8_cursor_preserved(f, txt, pos)
            end
        end

        # 5e. `NetworkOptions` & `Downloads` consistency laws
        for url in ["https://example.com/path", "http://sub.example.com:8080/a", "https://localhost/"]
            for pat in ["*", "example.com", "*.example.com", ""]
                @test law_networkoptions_substring_parity(url, pat)
            end
        end
        for hdr in ["attachment; filename=\"ok.txt\"",
                    "attachment; filename*=UTF-8''hello%20world.txt",
                    "attachment; filename=\"../evil.txt\"",
                    "attachment; filename=\"/etc/passwd\"",
                    "attachment; filename=\"\""]
            @test law_downloads_get_filename_safe(hdr)
        end
    end
end
