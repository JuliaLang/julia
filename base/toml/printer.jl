# This file is a part of Julia. License is MIT: https://julialang.org/license

import Base: @invokelatest
import ..isvalid_barekey_char # from Parser
import ..Comments, ..CommentBlock, ..CommentPath # from Parser

function print_toml_escaped(io::IO, s::AbstractString)
    for c::AbstractChar in s
        if !isvalid(c)
            error("TOML print: invalid character $(repr(c)) encountered when printing string")
        end
        if c == '\b'
            Base.print(io, '\\', 'b')
        elseif c == '\t'
            Base.print(io, '\\', 't')
        elseif c == '\n'
            Base.print(io, '\\', 'n')
        elseif c == '\f'
            Base.print(io, '\\', 'f')
        elseif c == '\r'
            Base.print(io, '\\', 'r')
        elseif c == '"'
            Base.print(io, '\\', '"')
        elseif c == '\\'
            Base.print(io, "\\", '\\')
        elseif Base.iscntrl(c)
            Base.print(io, "\\u")
            Base.print(io, string(UInt32(c), base=16, pad=4))
        else
            Base.print(io, c)
        end
    end
end

const BaseTOMLValue = Union{AbstractVector, AbstractDict, Bool, Integer, AbstractFloat, AbstractString,
                            Base.TOML.DateTime, Base.TOML.Time, Base.TOML.Date}

is_valid_toml_value(@nospecialize(::Any)) = false
is_valid_toml_value(@nospecialize(::BaseTOMLValue)) = true

# Printing takes two steps, so that methods defined in packages cannot invalidate it:
# `lower` turns the data into the nodes below, and is the only code that calls functions on
# values of unknown type. The printing itself only sees the nodes.

struct TableNode
    keys::Vector{String}
    values::Vector{Any} # nodes
    inline::Bool        # in `inline_tables`
    header::Bool        # empty, or with an entry that was not tabular before conversion
end

struct ArrayNode
    values::Vector{Any} # nodes
    tables::Bool        # not empty and only tables, none of them inline
end

const Node = Union{TableNode, ArrayNode, String} # a `String` is a printed scalar

is_tabular(@nospecialize(node)) =
    node isa TableNode ? !node.inline : node isa ArrayNode && node.tables

function is_array_of_tables end # TODO: remove once Pkg's precompile statements do not name it

############
# Lowering #
############

struct Lowering{F<:Function, B<:Function, S<:IdSet}
    f::F
    sorted::Bool
    by::B
    inline_tables::S
    buf::IOBuffer
end

# `from` is the type of the value that the conversion function returned `value` for
function lower(l::Lowering, @nospecialize(value), @nospecialize(from=nothing))
    # The types the parser returns are told apart here, without dynamic dispatch
    value isa String && return lower_value(l, value, from)
    value isa Dict{String, Any} && return lower_value(l, value, from)
    value isa Vector{Any} && return lower_value(l, value, from)
    value isa Vector{String} && return lower_value(l, value, from)
    value isa Vector{Int64} && return lower_value(l, value, from)
    value isa Vector{Float64} && return lower_value(l, value, from)
    value isa Vector{Bool} && return lower_value(l, value, from)
    value isa Vector{UInt64} && return lower_value(l, value, from)
    value isa Bool && return lower_value(l, value, from)
    value isa Int64 && return lower_value(l, value, from)
    value isa Float64 && return lower_value(l, value, from)
    value isa UInt64 && return lower_value(l, value, from)
    value isa Int128 && return lower_value(l, value, from)
    value isa UInt128 && return lower_value(l, value, from)
    value isa Base.TOML.DateTime && return lower_value(l, value, from)
    value isa Base.TOML.Date && return lower_value(l, value, from)
    value isa Base.TOML.Time && return lower_value(l, value, from)
    return lower_dynamic(l, value, from)
end

# Runs `lower_value` for the type of `value`, so that it is not compiled for an abstract one.
# This is the only dynamic call of the printer: an override for JuliaC under `--trim`.
@noinline lower_dynamic(l::Lowering, @nospecialize(value), @nospecialize(from)) =
    (@invokelatest lower_value(l, value, from))::Node

function lower_value(l::Lowering, a::AbstractDict, @nospecialize(from))
    ks = collect(keys(a))
    l.sorted && sort!(ks; by = l.by)
    names = String[]
    values = Any[]
    header = isempty(ks)
    for k in ks
        v = a[k]
        node = isconcretetype(valtype(a)) ? lower_value(l, v, nothing) : lower(l, v)
        header |= !((v isa AbstractDict || v isa AbstractVector) && is_tabular(node))
        push!(names, String(k)::String)
        push!(values, node)
    end
    return TableNode(names, values, a in l.inline_tables, header)
end

function lower_value(l::Lowering, a::AbstractVector, @nospecialize(from))
    values = Any[]
    tables = !isempty(a)
    for x in a
        node = isconcretetype(eltype(a)) ? lower_value(l, x, nothing) : lower(l, x)
        tables &= x isa AbstractDict && !(node::TableNode).inline
        push!(values, node)
    end
    return ArrayNode(values, tables)
end

function lower_value(l::Lowering, value, @nospecialize(from))
    if !is_valid_toml_value(value)
        if from !== nothing
            error(lazy"TOML syntax function for type `$from` did not return a valid TOML type but a `$(typeof(value))`")
        elseif l.f === identity
            error(lazy"type `$(typeof(value))` is not a valid TOML type, pass a conversion function to `TOML.print`")
        end
        return lower(l, l.f(value), typeof(value))
    end
    printvalue(l.f, l.buf, value, l.sorted)
    return String(take!(l.buf))
end

########
# Keys #
########

function printkey(io::IO, k::String)
    if length(k) == 0
        # empty key
        Base.print(io, "\"\"")
    elseif any(!isvalid_barekey_char, k)
        # quoted key
        Base.print(io, "\"")
        print_toml_escaped(io, k)
        Base.print(io, "\"")
    else
        Base.print(io, k)
    end
end

function printkey(io::IO, keys::Vector{String})
    for (i, k) in enumerate(keys)
        i != 1 && Base.print(io, ".")
        printkey(io, k)
    end
end

##########
# Values #
##########

# Prints a scalar. Packages add methods for the types that they declare with
# `is_valid_toml_value`.
printvalue(f::Function, io::IO, value, sorted::Bool) =
    error(lazy"no method to print a `$(typeof(value))` as a TOML value")

function printvalue(f::Function, io::IO, value::Base.TOML.DateTime, sorted::Bool)
    printvalue(f, io, value.date, sorted)
    Base.print(io, "T")
    printvalue(f, io, value.time, sorted)
    Base.print(io, "Z")
end

function printvalue(f::Function, io::IO, value::Base.TOML.Time, sorted::Bool)
    Base.print(io, string(value.hour, pad=2))
    Base.print(io, ":")
    Base.print(io, string(value.minute, pad=2))
    Base.print(io, ":")
    Base.print(io, string(value.second, pad=2))
    if value.ms != 0
        Base.print(io, ".")
        Base.print(io, string(value.ms, pad=3))
    end
end

function printvalue(f::Function, io::IO, value::Base.TOML.Date, sorted::Bool)
    Base.print(io, string(value.year, pad=4))
    Base.print(io, "-")
    Base.print(io, string(value.month, pad=2))
    Base.print(io, "-")
    Base.print(io, string(value.day, pad=2))
end

function printvalue(f::Function, io::IO, value::Bool, sorted::Bool)
    Base.print(io, value ? "true" : "false")
end

function printvalue(f::Function, io::IO, value::Integer, sorted::Bool)
    value isa Signed && return Base.show(io, value)
    # unsigned integers are printed as hex
    n = 2 * ndigits(value, base=256)
    Base.print(io, "0x", string(value, base=16, pad=n))
    return
end

function printvalue(f::Function, io::IO, value::AbstractFloat, sorted::Bool)
    # The early conversion here avoids invalidations from isnan/isinf
    value = Float64(value)

    if isnan(value)
        Base.print(io, "nan")
    elseif isinf(value)
        Base.print(io, value > 0 ? "+inf" : "-inf")
    else
        Base.print(io, value) # TOML specifies IEEE 754 binary64 for float
    end
end

function printvalue(f::Function, io::IO, value::AbstractString, sorted::Bool)
    qmark = Base.contains(value, "\n") ? "\"\"\"" : "\""
    Base.print(io, qmark)
    print_toml_escaped(io, value)
    Base.print(io, qmark)
end

function print_value(io::IO, @nospecialize(node))
    if node isa String
        Base.print(io, node)
    elseif node isa ArrayNode
        Base.print(io, "[")
        for (i, x) in enumerate(node.values)
            i != 1 && Base.print(io, ", ")
            print_value(io, x)
        end
        Base.print(io, "]")
    else
        print_inline_table(io, node::TableNode)
    end
end

function print_inline_table(io::IO, table::TableNode)
    Base.print(io, "{")
    for (i, k) in enumerate(table.keys)
        i != 1 && Base.print(io, ", ")
        printkey(io, k)
        Base.print(io, " = ")
        print_value(io, table.values[i])
    end
    Base.print(io, "}")
end


############
# Comments #
############

# Sanitize comment text so it cannot introduce TOML syntax.

function print_comment_line(io::IO, indentstr::String, text::AbstractString)
    Base.print(io, indentstr, '#')
    # Preserve captured whitespace, but format programmatic comments as `# text`.
    if !(isempty(text) || first(text) == ' ' || first(text) == '\t')
        Base.print(io, ' ')
    end
    for c::AbstractChar in text
        if c == '\n'
            Base.print(io, '\n', indentstr, "# ")
        elseif c == '\t' || !Base.iscntrl(c)
            Base.print(io, c)
        end
    end
    Base.print(io, '\n')
end

function print_comments_above(io::IO, comments::Comments, path::CommentPath, indentstr::String)
    block = get(comments.items, path, nothing)
    block === nothing && return
    for line in block.above
        print_comment_line(io, indentstr, line)
    end
end

function print_comment_inline(io::IO, comments::Comments, path::CommentPath)
    block = get(comments.items, path, nothing)
    block === nothing && return
    text = block.inline
    text === nothing && return
    Base.print(io, " #")
    if !(isempty(text) || first(text) == ' ' || first(text) == '\t')
        Base.print(io, ' ')
    end
    for c::AbstractChar in text
        if c == '\t' || (c != '\n' && !Base.iscntrl(c))
            Base.print(io, c)
        else
            Base.print(io, ' ')
        end
    end
end

has_comments(comments::Comments, path::CommentPath) =
    haskey(comments.items, path) || haskey(comments.floating, path)

# Hoist nested comments to an inline table's owning entry.
function print_hoisted_inline_comments(io::IO, comments::Comments, table::TableNode,
                                       path::CommentPath, indentstr::String)
    floating = get(comments.floating, path, nothing)
    if floating !== nothing
        for line in floating
            print_comment_line(io, indentstr, line)
        end
    end
    for (i, k) in enumerate(table.keys)
        kpath = [path; k]
        block = get(comments.items, kpath, nothing)
        if block !== nothing
            for line in block.above
                print_comment_line(io, indentstr, line)
            end
            block.inline === nothing || print_comment_line(io, indentstr, block.inline)
        end
        v = table.values[i]
        v isa TableNode && print_hoisted_inline_comments(io, comments, v, kpath, indentstr)
    end
end

function print_comments_floating(io::IO, comments::Comments, path::CommentPath, indentstr::String)
    lines = get(comments.floating, path, nothing)
    lines === nothing && return false
    for line in lines
        print_comment_line(io, indentstr, line)
    end
    return !isempty(lines)
end

##########
# Tables #
##########

function print_table(io::IO, table::TableNode, comments::Union{Comments, Nothing},
                     ks::Vector{String} = String[], indent::Int = 0, first_block::Bool = true)
    if table.inline
        print_inline_table(io, table)
        return
    end

    entry_indentstr = ' '^4max(0, indent-1)
    if comments !== nothing
        if print_comments_floating(io, comments, ks, entry_indentstr)
            println(io)
        end
    end

    # First print non-tabular entries
    for (i, key) in enumerate(table.keys)
        value = table.values[i]
        is_tabular(value) && continue

        if comments !== nothing
            entry_path = [ks; key]
            print_comments_above(io, comments, entry_path, entry_indentstr)
            if value isa TableNode
                print_hoisted_inline_comments(io, comments, value, entry_path, entry_indentstr)
            end
        end
        Base.print(io, entry_indentstr)
        printkey(io, key)
        Base.print(io, " = ") # print separator
        print_value(io, value)
        if comments !== nothing
            print_comment_inline(io, comments, [ks; key])
        end
        Base.print(io, "\n")  # new line?
        first_block = false
    end

    for (i, key) in enumerate(table.keys)
        value = table.values[i]
        is_tabular(value) || continue
        push!(ks, key)
        if value isa TableNode
            header = value.header
            if !header && comments !== nothing
                # Preserve headers that anchor comments.
                header = has_comments(comments, ks)
            end
            if header
                # print table
                first_block || println(io)
                first_block = false
                if comments !== nothing
                    print_comments_above(io, comments, ks, ' '^4indent)
                end
                Base.print(io, ' '^4indent)
                Base.print(io,"[")
                printkey(io, ks)
                Base.print(io,"]")
                if comments !== nothing
                    print_comment_inline(io, comments, ks)
                end
                Base.print(io,"\n")
            end
            print_table(io, value, comments, ks, indent + header, header)
        else
            # print array of tables
            first_block || println(io)
            first_block = false
            if comments !== nothing
                print_comments_above(io, comments, ks, ' '^4indent)
            end
            for v in (value::ArrayNode).values
                Base.print(io, ' '^4indent)
                Base.print(io,"[[")
                printkey(io, ks)
                Base.print(io,"]]\n")
                print_table(io, v::TableNode, comments, ks, indent + 1)
            end
        end
        pop!(ks)
    end
    return
end


#######
# API #
#######

function print(f::F, io::IO, a::AbstractDict; sorted::Bool=false, by::B=identity, inline_tables::IdSet{<:AbstractDict}=IdSet{Dict{String}}(), comments::Union{Comments, Nothing}=nothing) where {F<:Function, B}
    table = lower(Lowering(f, sorted, by, inline_tables, IOBuffer()), a)::TableNode
    print_table(io, table, comments)
end
print(f::F, a::AbstractDict; sorted::Bool=false, by::B=identity, inline_tables::IdSet{<:AbstractDict}=IdSet{Dict{String}}(), comments::Union{Comments, Nothing}=nothing) where {F<:Function, B} =
    print(f, stdout, a; sorted, by, inline_tables, comments)
print(io::IO, a::AbstractDict; sorted::Bool=false, by::B=identity, inline_tables::IdSet{<:AbstractDict}=IdSet{Dict{String}}(), comments::Union{Comments, Nothing}=nothing) where {B} =
    print(identity, io, a; sorted, by, inline_tables, comments)
print(a::AbstractDict; sorted::Bool=false, by::B=identity, inline_tables::IdSet{<:AbstractDict}=IdSet{Dict{String}}(), comments::Union{Comments, Nothing}=nothing) where {B} =
    print(identity, stdout, a; sorted, by, inline_tables, comments)
