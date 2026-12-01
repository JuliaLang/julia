# This file is a part of Julia. License is MIT: https://julialang.org/license

# The classification of names as operators that Julia's printing uses to decide
# how to show code (Base.isoperator, Base.operator_precedence etc., and the
# runtime's jl_is_operator), derived from this parser's tokenizer. It follows
# the flisp parser, which classifies them while bootstrapping, except that
# precedences are this parser's `PrecedenceLevel`s.

"""
    OperatorInfo

How a name classifies as an operator (see [`operator_info`](@ref)): whether
it is an operator, a unary operator, both a unary and a binary operator, or a
syntactic operator, and its precedence as a binary operator (a
`PrecedenceLevel`, or `0` for none).
"""
struct OperatorInfo
    isop::Bool
    unary::Bool
    unary_binary::Bool
    syntactic::Bool
    prec::Cint
end
const NOT_AN_OP = OperatorInfo(false, false, false, false, 0)

# Operators with their own token kind whose RawToken does not carry a usable
# `op_precedence`, or whose flisp answers differ from what the kind suggests.
function _fixed_kind_info(k, dotted::Bool)
    if k == K"="
        return OperatorInfo(true, false, false, true, Cint(PREC_ASSIGNMENT))
    elseif k == K":="
        return OperatorInfo(true, false, false, true, Cint(PREC_ASSIGNMENT))
    elseif k == K"~"
        # `~` is at assignment precedence; unary even when dotted, but
        # unary-and-binary only in its undotted form
        return OperatorInfo(true, true, !dotted, false, Cint(PREC_ASSIGNMENT))
    elseif k == K"&&"
        return OperatorInfo(true, false, false, true, Cint(PREC_LAZYAND))
    elseif k == K"||"
        return OperatorInfo(true, false, false, true, Cint(PREC_LAZYOR))
    elseif k == K"<:" || k == K">:"
        return OperatorInfo(true, !dotted, false, false, Cint(PREC_COMPARISON))
    elseif k == K"::"
        return OperatorInfo(true, false, false, false, Cint(PREC_DECL))
    elseif k == K"->"
        # syntactic, and not a binary operator
        return OperatorInfo(true, false, false, true, 0)
    elseif k == K"?"
        return OperatorInfo(true, false, false, false, Cint(PREC_CONDITIONAL))
    elseif k == K"'"
        return OperatorInfo(true, false, false, false, 0)
    elseif k == K"&"
        return OperatorInfo(true, false, !dotted, false, Cint(PREC_TIMES))
    elseif k == K"."
        return OperatorInfo(true, false, false, true, Cint(PREC_DOT))
    elseif k == K"where"
        return OperatorInfo(false, false, false, false, 0)
    elseif k == K"in" || k == K"isa"
        # word operators: not `operator?`s in flisp, but they do have
        # comparison precedence
        return OperatorInfo(false, false, false, false, Cint(PREC_COMPARISON))
    end
    return nothing
end

function _classify_token(k, jsprec::PrecedenceLevel, dotted::Bool, base::String)
    fixed = _fixed_kind_info(k, dotted)
    fixed !== nothing && return fixed
    (is_operator(k) && !is_error(k)) || return NOT_AN_OP
    if jsprec == PREC_COMPOUND_ASSIGN
        return OperatorInfo(true, false, false, true, Cint(PREC_ASSIGNMENT))
    end
    prec = Cint(jsprec)
    # n.b. by string, not kind: unicode lookalikes (e.g. − U+2212) share a
    # kind with their ascii canonical form but are not unary in flisp
    unary = base in ("+", "-", "!", "~", "¬", "√", "∛", "∜", "⋆", "±", "∓") # dotop allowed
    unary_binary = base in ("+", "-", "⋆", "±", "∓") ||
        (base in ("\$", "&", "~") && !dotted)
    return OperatorInfo(true, unary, unary_binary, false, prec)
end

# Operators that cannot take a `.` prefix
function _undottable(k)
    return k in KSet"-> . ? ' $ :: : where in isa := = Identifier"
end

# Operators that cannot take a suffix; mirrors the tokenizer, which attaches
# suffix characters only to non-syntactic symbolic operator tokens.
function _unsuffixable(k)
    return is_syntactic_operator(k) ||
        k in KSet"<: >: :: ' ? . $ where in isa && || Identifier"
end

function _strip_suffix(s::String)
    isempty(s) && return s, false
    i = lastindex(s)
    found = false
    while i >= firstindex(s) && Tokenize.isopsuffix(s[i])
        found = true
        i = i == firstindex(s) ? 0 : prevind(s, i)
    end
    i <= 0 && return "", found # all suffix characters
    return s[firstindex(s):i], found
end

# Tokenize `s` and return (kind, jsprec) if it consists of a single token
# spanning the whole string, else nothing.
function _single_token(s::String)
    found = nothing
    for t in Tokenize.tokenize(s)
        k = kind(t)
        k == K"EndMarker" && break
        found === nothing || return nothing # more than one token
        Int(t.endbyte) - Int(t.startbyte) + 1 == sizeof(s) || return nothing
        found = (k, t.op_precedence)
    end
    return found
end

# Compound assignment operators tokenize as [op(PREC_COMPOUND_ASSIGN), =]
function _compound_assign(s::String)
    toks = collect(Tokenize.tokenize(s))
    length(toks) == 3 || return false # op, =, EndMarker
    kind(toks[3]) == K"EndMarker" || return false
    toks[1].op_precedence == PREC_COMPOUND_ASSIGN || return false
    return kind(toks[2]) == K"=" &&
        Int(toks[2].endbyte) + 1 == sizeof(s)
end

function _operator_info(s::String)
    isempty(s) && return NOT_AN_OP
    # Tokens built from `.` never tokenize as a unit; classify by string.
    if s == "."
        return OperatorInfo(true, false, false, true, Cint(PREC_DOT))
    elseif s == ".."
        return OperatorInfo(true, false, false, false, Cint(PREC_COLON))
    elseif s == "..."
        return OperatorInfo(true, false, false, true, 0)
    elseif s == ".="
        return OperatorInfo(true, false, false, true, Cint(PREC_ASSIGNMENT))
    elseif s == ".'"
        return OperatorInfo(true, false, false, false, 0)
    end
    dotted = false
    if startswith(s, ".") && !startswith(s, "..")
        dotted = true
        s = s[2:end]
    end
    s, suffixed = _strip_suffix(s)
    isempty(s) && return NOT_AN_OP
    if !dotted && s == "🢲"
        # an identifier character (see jl_id_start_char), but still present
        # in the flisp precedence table; the dotted form is a normal operator
        return OperatorInfo(false, false, false, false, Cint(PREC_ARROW))
    end
    if _compound_assign(s)
        # `\$` cannot be dotted, including in its compound-assignment form
        (dotted && startswith(s, "\$")) && return NOT_AN_OP
        info = OperatorInfo(true, false, false, true, Cint(PREC_ASSIGNMENT))
        k = nothing
    else
        tok = _single_token(s)
        tok === nothing && return NOT_AN_OP
        k, jsprec = tok
        info = _classify_token(k, jsprec, dotted, s)
    end
    if !info.isop
        # `in`/`isa` have a precedence despite not being operators, but
        # only in their plain form
        return (dotted || suffixed) ? NOT_AN_OP : info
    end
    if dotted && k !== nothing && _undottable(k)
        return NOT_AN_OP
    end
    if suffixed
        # assignment-level and colon-level operators (including `~` and the
        # unicode `:=`-family) do not take suffixes
        if k === nothing || _unsuffixable(k) || info.prec == Cint(PREC_ASSIGNMENT) || info.prec == Cint(PREC_COLON)
            return NOT_AN_OP
        end
        info = OperatorInfo(true, false, false, false, info.prec)
    end
    return info
end

"""
    operator_info(name)

How `name` (an operator name, like `:+`, `:.+` or `:+₁`) classifies as an
operator, as an [`OperatorInfo`](@ref).
"""
operator_info(name::AbstractString) = _operator_info(String(name))

# Names are classified once: printing asks about the same few over and over.
const _operator_info_cache = Dict{Symbol,OperatorInfo}()
const _operator_info_lock = ReentrantLock()

function operator_info(name::Symbol)
    @lock _operator_info_lock get!(_operator_info_cache, name) do
        _operator_info(String(name))
    end
end

#-------------------------------------------------------------------------------
# The runtime's jl_is_operator
#
# The runtime's printing (jl_static_show) asks whether a name is an operator
# from where Julia code cannot run: while the GC is running, on a thread that
# the runtime does not know, in the middle of reporting an error. So it answers
# from tables in C, `src/operator_tables.inc` in Julia's source, which
# `write_operator_tables` generates from `_operator_info`'s answers. They are
# checked in, and Julia's tests check that they are up to date.
#
# `_operator_info` takes a name apart into a `.` prefix, a base, and operator
# suffix characters (unless it is one of the few names that are built from
# `.`), and its answer depends on the base, and on whether the other two are
# there. So the tables are which of these four forms is an operator, for every
# base for which one is, and which characters are suffix characters.

# Every base that the tokenizer could make an operator of: a string of ASCII
# operator characters (the longest are `>>>=` and `<-->`), or any other
# operator character, by itself or as an updating operator (`÷=`).
function _operator_base_candidates(opchars::Vector{Char})
    # (`#` and `@` start a token that is not an operator)
    ascii = filter(c -> isascii(c) && c != '#' && c != '@', opchars)
    '.' in ascii || push!(ascii, '.')
    cands = [string(c) for c in ascii]
    longest = cands
    for _ in 2:4
        longest = [string(s, c) for s in longest for c in ascii]
        append!(cands, longest)
    end
    for c in opchars
        isascii(c) && continue
        push!(cands, string(c), string(c, '='))
    end
    return cands
end

# The bases with the forms of each that are operators (as the bits of
# `JL_OP_PLAIN` etc. in the C), sorted by their bytes, and the sorted ranges of
# the code points of the operator suffix characters
function _operator_tables()
    opchars = Char[]
    suffixes = UnitRange{UInt32}[]
    for u in UInt32(0):UInt32(0x10ffff)
        (0xd800 <= u <= 0xdfff) && continue
        c = Char(u)
        Tokenize.is_operator_start_char(c) && push!(opchars, c)
        if Tokenize.isopsuffix(c)
            # (the C reads them as UTF-8 of more than one byte)
            @assert !isascii(c)
            if !isempty(suffixes) && last(suffixes[end]) + 1 == u
                suffixes[end] = first(suffixes[end]):u
            else
                push!(suffixes, u:u)
            end
        end
    end
    bases = Pair{String,UInt8}[]
    for base in _operator_base_candidates(opchars)
        # a name with a `.` prefix has a base that does not start with one
        # (`..+` has no prefix)
        prefixed = startswith(base, ".")
        (prefixed && !startswith(base, "..")) && continue
        # the tokenizer has to make an operator of it, in every form
        (_compound_assign(base) || _single_token(base) !== nothing) || continue
        forms = 0x00
        _operator_info(base).isop && (forms |= 0x01)
        !prefixed && _operator_info("." * base).isop && (forms |= 0x02)
        _operator_info(base * "₁").isop && (forms |= 0x04)
        !prefixed && _operator_info("." * base * "₁").isop && (forms |= 0x08)
        forms == 0x00 || push!(bases, base => forms)
    end
    sort!(bases, by=first)
    return (bases = bases, suffixes = suffixes)
end

# `s` as a C string literal
function _c_string_literal(s::String)
    io = IOBuffer()
    print(io, '"')
    for b in codeunits(s)
        if b == UInt8('"') || b == UInt8('\\') || b == UInt8('?') # (`??=` is a trigraph)
            print(io, '\\', Char(b))
        elseif 0x20 <= b <= 0x7e
            print(io, Char(b))
        else
            print(io, '\\', string(b, base=8, pad=3))
        end
    end
    print(io, '"')
    return String(take!(io))
end

const _OPERATOR_FORM_NAMES = ("JL_OP_PLAIN", "JL_OP_DOTTED", "JL_OP_PLAIN_SUFFIXED", "JL_OP_DOTTED_SUFFIXED")

"""
    write_operator_tables(io::IO)
    write_operator_tables(filename::AbstractString)

Write the tables from which the runtime's `jl_is_operator` answers whether a
name is an operator, as C: `src/operator_tables.inc` in Julia's source, which
`make -C src operator-tables` regenerates with this.
"""
function write_operator_tables(io::IO)
    tables = _operator_tables()
    print(io, """
    // This file is a part of Julia. License is MIT: https://julialang.org/license

    // GENERATED FILE, DO NOT EDIT. `JuliaSyntax.write_operator_tables` writes it
    // (`make -C src operator-tables`), from JuliaSyntax's classification of names
    // as operators (`JuliaSyntax.operator_info`). jl_is_operator (ast.c) answers
    // from it, and Julia's tests check that it is up to date.

    // A name that is an operator is one of the few that are built from `.` (`.`,
    // `..`, `...`, `.=`, `.'`), or a base, possibly in one of its other forms: with
    // a `.` prefix, operator suffix characters, or both (`+`, `.+`, `+₁`, `.+₁`).
    // These are the forms that are operators of every base for which one is,
    // sorted by the bytes of the base.
    #define JL_OP_PLAIN 0x1
    #define JL_OP_DOTTED 0x2
    #define JL_OP_PLAIN_SUFFIXED 0x4
    #define JL_OP_DOTTED_SUFFIXED 0x8
    static const struct {
        const char *base;
        uint8_t forms;
    } jl_operator_bases[] = {
    """)
    for (base, forms) in tables.bases
        flags = join([_OPERATOR_FORM_NAMES[i] for i in 1:4 if forms & (0x01 << (i - 1)) != 0], " | ")
        print(io, "    {", _c_string_literal(base), ", ", flags, "},")
        isascii(base) || print(io, " // ", base)
        println(io)
    end
    print(io, """
    };

    // The code points of the operator suffix characters, as sorted ranges. (They
    // all take more than one byte in UTF-8.)
    static const struct {
        uint32_t lo, hi;
    } jl_opsuffix_ranges[] = {
    """)
    for r in tables.suffixes
        println(io, "    {0x", string(first(r), base=16, pad=4), ", 0x", string(last(r), base=16, pad=4), "},")
    end
    println(io, "};")
    return nothing
end
write_operator_tables(filename::AbstractString) = open(write_operator_tables, filename, "w")
