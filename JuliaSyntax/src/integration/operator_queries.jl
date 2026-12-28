# This file is a part of Julia. License is MIT: https://julialang.org/license

# The classification of names as operators that Julia's printing uses to decide
# how to show code (Base.isoperator, Base.operator_precedence etc.), derived
# from this parser's tokenizer. It follows the flisp parser, which classifies
# them while bootstrapping, except that precedences are this parser's
# `PrecedenceLevel`s.

"""
    OperatorInfo

How a name classifies as an operator (see [`operator_info`](@ref)): whether
it is an operator, a unary operator, both a unary and a binary operator, or a
syntactic operator, its precedence as a binary operator (a `PrecedenceLevel`,
or `0` for none), and whether it is another operator with a `.` prefix.
"""
struct OperatorInfo
    isop::Bool
    unary::Bool
    unary_binary::Bool
    syntactic::Bool
    prec::Cint
    dotted::Bool
end
OperatorInfo(isop, unary, unary_binary, syntactic, prec) =
    OperatorInfo(isop, unary, unary_binary, syntactic, prec, false)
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
        return OperatorInfo(true, false, false, true, Cint(PREC_ASSIGNMENT), true)
    elseif s == ".'"
        return OperatorInfo(true, false, false, false, 0, true)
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
    return OperatorInfo(info.isop, info.unary, info.unary_binary, info.syntactic, info.prec, dotted)
end

#-------------------------------------------------------------------------------
# `operator_info` is a table lookup
#
# `_operator_info` takes a name apart into a `.` prefix, a base, and operator
# suffix characters (unless it is one of the few names that are built from
# `.`), and its answer depends only on the base, and on whether the other two
# are there. So `operator_info` takes a name apart the same way, and looks up
# the base in a table of `_operator_info`'s answers for it in these four forms,
# which has every base for which they are not all `NOT_AN_OP`. The table is
# made when this file is loaded, which takes the tokenizer a fraction of a
# second, as code: a tree of comparisons of the base, as a number, with those
# of the table, with the answers in its leaves.

# Every base that the tokenizer could make an operator of: a string of ASCII
# operator characters (the longest are `>>>=` and `<-->`), any other operator
# character, by itself or as an updating operator (`÷=`), and the spellings of
# all kinds (`in`, `isa`).
function _operator_base_candidates()
    opchars = Char[]
    for u in UInt32(0):UInt32(0x10ffff)
        (0xd800 <= u <= 0xdfff) && continue
        Tokenize.is_operator_start_char(Char(u)) && push!(opchars, Char(u))
    end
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
        isascii(c) || push!(cands, string(c), string(c, '='))
    end
    append!(cands, values(_kind_int_to_str))
    return unique!(cands)
end

# A base as a number: its length, and its bytes
const _OPERATOR_KEY_MAXLEN = 7
function _operator_key(p::Ptr{UInt8}, n::Int)
    key = UInt64(n) << 56
    for i in 1:n
        key |= UInt64(unsafe_load(p, i)) << (8 * (n - i))
    end
    return key
end
_operator_key(s::String) = GC.@preserve s _operator_key(pointer(s), sizeof(s))

# For each base, as a number, `_operator_info`'s answers for it plain, with a
# `.` prefix, with suffix characters, and with both, sorted by the base
function _operator_table()
    table = Pair{UInt64,NTuple{4,OperatorInfo}}[]
    for base in _operator_base_candidates()
        # a name that starts with a single `.` has that as a prefix, and one
        # that starts with `..` has none (`..+`)
        (startswith(base, ".") && !startswith(base, "..")) && continue
        prefixable = !startswith(base, "..")
        infos = (_operator_info(base),
                 prefixable ? _operator_info("." * base) : NOT_AN_OP,
                 _operator_info(base * "₁"),
                 prefixable ? _operator_info("." * base * "₁") : NOT_AN_OP)
        all(==(NOT_AN_OP), infos) && continue
        @assert sizeof(base) <= _OPERATOR_KEY_MAXLEN
        push!(table, _operator_key(base) => infos)
    end
    return sort!(table, by=first)
end

# An expression that is `leaf(i)` for the index `i` of the last of the sorted
# `keys` that is `<= x`, or 0 if there is none, which it finds by comparisons
function _search_expr(x::Symbol, keys::Vector, leaf, lo::Int=0, hi::Int=length(keys))
    lo == hi && return leaf(lo)
    mid = (lo + hi + 1) >>> 1
    return :($x < $(keys[mid]) ? $(_search_expr(x, keys, leaf, lo, mid - 1)) :
                                 $(_search_expr(x, keys, leaf, mid, hi)))
end

# The operator suffix characters, as the sorted ranges `lo => hi`
function _opsuffix_ranges()
    ranges = Pair{Char,Char}[]
    for u in UInt32(0):UInt32(0x10ffff)
        (0xd800 <= u <= 0xdfff) && continue
        c = Char(u)
        Tokenize.isopsuffix(c) || continue
        if !isempty(ranges) && UInt32(last(ranges[end])) + 1 == u
            ranges[end] = first(ranges[end]) => c
        else
            push!(ranges, c => c)
        end
    end
    return ranges
end

let table = _operator_table(),
    dots = sort!([_operator_key(s) => _operator_info(s) for s in (".", ".=", ".'")], by=first),
    suffixes = _opsuffix_ranges()
    # `_operator_info`'s answer for the base `key` in the form `form` (1:4,
    # as in `_operator_table`)
    @eval function _base_operator_info(key::UInt64, form::Int)
        $(_search_expr(:key, first.(table),
            i -> i == 0 ? NOT_AN_OP : :(key == $(table[i][1]) ? $(table[i][2])[form] : NOT_AN_OP)))
    end
    # that for the names that start with a single `.` that is not a prefix
    @eval function _dot_operator_info(key::UInt64)
        $(_search_expr(:key, first.(dots),
            i -> i == 0 ? nothing : :(key == $(dots[i][1]) ? $(dots[i][2]) : nothing)))
    end
    # `Tokenize.isopsuffix(c)` for a valid `c` (n.b. a `Char` compares as its
    # UTF-8 bytes, which is as its code point if it is valid)
    @eval function _is_valid_opsuffix(c::Char)
        $(_search_expr(:c, first.(suffixes), i -> i == 0 ? false : :(c <= $(last(suffixes[i])))))
    end
end

# The size in bytes of the last character of the `n` bytes at `p`, if it is an
# operator suffix character (valid UTF-8, of more than one byte), or 0
function _opsuffix_size(p::Ptr{UInt8}, n::Int)
    unsafe_load(p, n) < 0x80 && return 0 # (ASCII)
    u = UInt32(0) # a Char is its UTF-8 bytes, from the most significant one
    for i in 0:min(n, 4) - 1
        b = unsafe_load(p, n - i)
        u = (u >> 8) | (UInt32(b) << 24)
        if b & 0xc0 != 0x80 # the first byte of the character, which says how many it has
            c = reinterpret(Char, u)
            return leading_ones(b) == i + 1 && isvalid(c) && _is_valid_opsuffix(c) ? i + 1 : 0
        end
    end
    return 0
end

# `_operator_info` of the `n` bytes at `p`
function _lookup_operator_info(p::Ptr{UInt8}, n::Int)
    n == 0 && return NOT_AN_OP
    dotted = unsafe_load(p) == UInt8('.')
    if dotted
        if n <= 2
            info = _dot_operator_info(_operator_key(p, n))
            info === nothing || return info
        end
        dotted = n == 1 || unsafe_load(p, 2) != UInt8('.')
    end
    base = p + Int(dotted)
    len = n - Int(dotted)
    suffixed = false
    while len > 0
        size = _opsuffix_size(base, len)
        size == 0 && break
        len -= size
        suffixed = true
    end
    0 < len <= _OPERATOR_KEY_MAXLEN || return NOT_AN_OP
    return _base_operator_info(_operator_key(base, len), 1 + Int(dotted) + 2 * Int(suffixed))
end

# (`operator_info` is not propagated into with constants: Base's printing asks
# about constant names, as in `operator_precedence(:(=))`, and inference would
# gain nothing from them.)
"""
    operator_info(name)

How `name` (an operator name, like `:+`, `:.+` or `:+₁`) classifies as an
operator, as an [`OperatorInfo`](@ref).
"""
function operator_info end

Base.@constprop :none function operator_info(name::Symbol)
    # (a Symbol is never freed)
    p = Base.unsafe_convert(Ptr{UInt8}, name)
    return _lookup_operator_info(p, Int(ccall(:strlen, Csize_t, (Ptr{UInt8},), p)))
end

Base.@constprop :none function operator_info(name::AbstractString)
    s = String(name)
    return GC.@preserve s _lookup_operator_info(pointer(s), sizeof(s))
end
