# Within JL, :placeholder is used for never-read identifiers, but this magic
# symbol is used in the IR (its write-only properties are enforced in codegen).
const UNUSED = "#unused#"
# Method printing does stupid stuff with slot names; ideally move to provenance
# instead of reverse-engineering flisp slot naming
const ERASE_SLOTNAME_PREFIX = "#arg#"

"""
An error with detailed printing containing a main message, one or more
SyntaxTrees, and an optional message per tree.  If `!internal`, caused by bad
user code in `syntax` (flisp: `Expr(:error, msg)`).
"""
struct LoweringError <: Exception
    msg::String
    sts::Vector{SyntaxTree}
    msgs::Vector{Union{String, Nothing}}
    internal::Bool
end

@noinline LoweringError(st::SyntaxTree, msg::String) =
    LoweringError(msg, SyntaxTree[st], [nothing], false)

function Base.showerror(io::IO, exc::LoweringError)
    print(io, "syntax: ")
    print(io, exc.msg)
    if exc.internal
        print(io, " (internal lowering bug)")
    end
    for i in eachindex(exc.sts)
        st = exc.sts[i]
        msg = exc.msgs[i]
        src = sourceref(st)
        print(io, "\n")
        lnn = src isa LineNumberNode ? src : first_linenode(src)
        l_str = lnn.file === nothing ? "" : String(lnn.file)
        printstyled(io, "@ $(l_str):$(lnn.line)\n"; color=:light_black)
        if src isa LineNumberNode
            printstyled(io, "└───"; color=:light_black)
            if msg isa String
                print(io, "$msg\n    ")
            end
            print(io, "Expression: ")
            # For an interpolated Expr, `prov_end(st)` is not a part of it
            while st.source isa SyntaxTree && head(st.source) !== :interpolated
                st = st.source::SyntaxTree
            end
            show(io, MIME"text/x.sexpression"(), st)
        else
            highlight(io, src; note=msg)
        end
        i !== lastindex(exc.sts) && print(io, "\n")
    end
    if exc.internal
        print(io, "\nDetailed provenance:\n  ")
        _show_provtree(io, exc.sts[1], "  ")
    end
end

function _show_provtree(io::IO, ex::SyntaxTree, indent)
    print(io, ex)
    if ex.jl_source !== nothing
        printstyled(io, " @$(ex.jl_source)", color=:light_black)
    end
    prov = provenance(ex)

    print(io, "\n")

    src = ex.source
    msrc = macro_prov(ex)
    printstyled(io, string(
        indent, msrc === nothing ? "└─ " : "├─ "); color=:light_black)
    if src isa SyntaxTree
        _show_provtree(io, src, string(indent, msrc === nothing ? "   " : "│  "))
    else
        @jl_assert ex.source isa Union{LineNumberNode, SourceRef} ex
        lno = first_linenode(ex)
        printstyled(io, "@ $(lno.file):$(lno.line)\n", color=:light_black)
    end
    if msrc isa SyntaxTree
        printstyled(io, string(indent, "└─ "); color=:light_black)
        _show_provtree(io, msrc, indent*"   ")
    end
end

function showprov(io::IO, exs::AbstractVector;
                  note=nothing, include_location::Bool=true, highlight_kwargs...)
    for (i,ex) in enumerate(Iterators.reverse(exs))
        sr = sourceref(ex)
        if i > 1
            print(io, "\n\n")
        end
        k = head(ex)
        ex_note = !isnothing(note) ? note :
            i > 1 && k == :macrocall  ? "in macro expansion" :
            i > 1 && k == :$          ? "interpolated here"  :
            "in source"
        highlight(io, sr; note=ex_note, highlight_kwargs...)

        if include_location
            line, _ = source_location(sr)
            locstr = "$(filename(ex)):$line"
            JuliaSyntax._printstyled(io, "\n# @ $locstr", fgcolor=:light_black)
        end
    end
end

function showprov(io::IO, ex::SyntaxTree; showprov_kwargs...)
    showprov(io, flattened_provenance(ex); showprov_kwargs...)
end

function subscript_str(i)
     replace(string(i),
             "0"=>"₀", "1"=>"₁", "2"=>"₂", "3"=>"₃", "4"=>"₄",
             "5"=>"₅", "6"=>"₆", "7"=>"₇", "8"=>"₈", "9"=>"₉")
end

function _deref_ssa(stmts, ex)
    while head(ex) == :ssavalue
        ex = stmts[syntax_id(ex)]
    end
    ex
end

function _is_define_method_call(e)
    head(e) == :call && numchildren(e) >= 1 &&
        head(e[1]) == :core && syntax_name(e[1]) == "define_method"
end

function _find_method_lambda(ex0, name)
    ex = head(ex0) === :thunk ? ex0[1] : ex0
    @jl_assert head(ex) == :code_info ex
    # Heuristic search through outer thunk for the method in question.
    stmts = children(ex[2])
    for e in stmts
        if _is_define_method_call(e) && numchildren(e) == 5
            # define_method(module, fname, sig, lam)
            sig = _deref_ssa(stmts, e[4])
            @jl_assert head(sig) == :call ex
            arg_types = _deref_ssa(stmts, sig[2])
            @jl_assert head(arg_types) == :call ex
            self_type = _deref_ssa(stmts, arg_types[2])
            if head(self_type) == :globalref && occursin(name, syntax_name(self_type))
                return e[5]
            end
        end
    end
end

function print_ir(io::IO, ex, method_filter=nothing)
    @jl_assert head(ex) == :code_info || head(ex) == :thunk ex
    if !isnothing(method_filter)
        filtered = _find_method_lambda(ex, method_filter)
        if isnothing(filtered)
            @warn "Method not found with method filter $method_filter"
        else
            ex = filtered
        end
    end
    _print_ir(io, ex, "")
end

# TODO: JuliaLowering-the-module should always print the same way, ignoring parent modules
function _print_ir(io::IO, ex0, indent)
    added_indent = "    "
    (ex, is_toplevel_thunk) = head(ex0) === :thunk ? (ex0[1],true) : (ex0,false)
    @jl_assert ((head(ex) == :lambda || head(ex) == :code_info)
                && head(ex[2]) == :block) ex
    if !is_toplevel_thunk && head(ex) == :code_info
        slots = ex[1].value
        print(io, indent, "slots: [")
        for (i,slot) in enumerate(slots)
            print(io, "slot$(subscript_str(i))/$(slot.name)")
            flags = String[]
            slot.is_nospecialize   && push!(flags, "nospecialize")
            !slot.is_read          && push!(flags, "!read")
            slot.is_single_assign  && push!(flags, "single_assign")
            slot.is_called         && push!(flags, "called")
            if !isempty(flags)
                print(io, "($(join(flags, ",")))")
            end
            if i < length(slots)
                print(io, " ")
            end
        end
        println(io, "]")
    end
    stmts = children(ex[2])
    for (i, e) in enumerate(stmts)
        lno = rpad(i, 3)
        if _is_define_method_call(e) && numchildren(e) == 5
            # define_method(module, fname, sig, lam)
            print(io, indent, lno, " (call core.define_method ",
                  string(e[2]), " ", string(e[3]), " ", string(e[4]))
            if head(e[5]) == :lambda || head(e[5]) == :code_info
                println(io)
                print(io, indent, "    --- code_info")
                println(io)
                _print_ir(io, e[5], indent*added_indent)
            else
                println(io, " ", string(e[5]), ")")
            end
        elseif head(e) == :opaque_closure_method
            @jl_assert numchildren(e) == 5 e
            print(io, indent, lno, " --- opaque_closure_method ")
            for i=1:4
                print(io, " ", e[i])
            end
            println(io)
            _print_ir(io, e[5], indent*added_indent)
        elseif head(e) == :code_info
            println(io, indent, lno, " --- ", "code_info")
            _print_ir(io, e, indent*added_indent)
        else
            code = string(e)
            println(io, indent, lno, " ", code)
        end
    end
end

# Wrap a function body in Base.Compiler.@zone for profiling
if isdefined(Base.Compiler, Symbol("@zone")) && DEBUG
    macro fzone(str, f)
        @assert(f isa Expr && f.head === :function && length(f.args) === 2 && str isa String,
                "usage: @fzone name_string <function expression>")
        esc(Expr(:function, f.args[1],
                 # Use source of our caller, not of this macro.
                 Expr(:macrocall, :(Base.Compiler.var"@zone"), __source__, str, f.args[2])))
    end
else
    macro fzone(str, f)
        esc(f)
    end
end

function _flatten_blocks(st::SyntaxTree)
    if head(st) === :block
        out = SyntaxList()
        for c in children(st)
            append!(out, _flatten_blocks(c))
        end
        # special case: an empty final block has value nothing
        if (length(children(st)) > 0 && head(st[end]) === :block &&
            numchildren(st[end]) == 0)
            push!(out, @ast _ st[end] (::nothing))
        end
        return out
    elseif is_quoted(st)
        SyntaxList(st)
    else
        SyntaxList(mapchildren(flatten_blocks, st))
    end
end

# Splat the contents of any block in `st` whose parent is also a block
function flatten_blocks(st::SyntaxTree)
    if head(st) === :block
        @mknode(st; children=_flatten_blocks(st))
    elseif is_quoted(st)
        st
    else
        mapchildren(flatten_blocks, st)
    end
end

# Hack.  Used to repeat code: the type in assignments to variables with `decl`,
# since it may change between assignments, and `finally` blocks.  Also makes new
# labels for those defined in `st`.  flisp: renumber-assigned-ssavalues
function renumber_assigned_ssavalues(ctx, st)
    ssamap = Dict{IdTag, IdTag}()
    labels = Dict{NameKey, SyntaxContext}()
    _find_assigned_ssavars!(ctx, ssamap, labels, st)
    isempty(ssamap) && isempty(labels) && return st
    _replace_binding_ids(ctx, ssamap, st, labels)
end
function _find_assigned_ssavars!(ctx, ssamap, labels, st)
    k = head(st)
    if k === :symboliclabel
        # All loops use the same two labels, also nested ones.  These are not renamed,
        # because a `break` or `continue` in `st` can be for a loop around `st`
        if !isnothing(labels) && !(syntax_name(st) in ("loop-exit", "loop-cont"))
            labels[NameKey(st)] = new_internal_context(st)
        end
        return
    end
    (is_leaf(st) || is_quoted(st)) && return
    if k == :(=) && head(st[1]) == :bindingid
        b = get_binding(ctx, st[1])
        if b.is_ssa
            ssamap[b.id] = syntax_id(ssavar(ctx, st[1], b.name))
        elseif b.kind == :typevar
            ssamap[b.id] = _new_binding(
                ctx.bindings, b.node_id, b.name, :typevar).id
        end
    end
    # `break` only refers to its label.  The labels in a lambda are its own.
    args = k === :break ? children(st)[2:end] : children(st)
    labels2 = k === :lambda ? nothing : labels
    foreach(e->_find_assigned_ssavars!(ctx, ssamap, labels2, e), args)
end
function _replace_binding_ids(ctx, ssamap, st, labels=nothing)
    k = head(st)
    if k == :bindingid
        id = get(ssamap, syntax_id(st), nothing)
        isnothing(id) ? st : newleaf(st, :bindingid, id)
    elseif k === :symboliclabel || k === :symbolicgoto
        sc = isnothing(labels) ? nothing : get(labels, NameKey(st), nothing)
        isnothing(sc) ? st : @mknode(st; context=sc)
    elseif is_leaf(st) || is_quoted(st)
        st
    else
        labels2 = k === :lambda ? nothing : labels
        mapchildren(e->_replace_binding_ids(ctx, ssamap, e, labels2), st)
    end
end
