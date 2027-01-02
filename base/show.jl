# This file is a part of Julia. License is MIT: https://julialang.org/license

using .Meta: _isoperator, is_id_start_char, is_normalized_name,
    is_unary_and_binary_operator, is_valid_identifier

function show(io::IO, ::MIME"text/plain", u::UndefInitializer)
    show(io, u)
    get(io, :compact, false)::Bool && return
    print(io, ": array initializer with undefined values")
end

# first a few multiline show functions for types defined before the MIME type:

show(io::IO, ::MIME"text/plain", r::AbstractRange) = show(io, r) # always use the compact form for printing ranges

function show(io::IO, ::MIME"text/plain", r::UnitRange)
    show(io, r)
    if !(get(io, :compact, false)::Bool) && isempty(r)
        print(io, " (empty range)")
    end
end

function show(io::IO, ::MIME"text/plain", r::LinRange)
    isempty(r) && return show(io, r)
    # show for LinRange, e.g.
    # range(1, stop=3, length=7)
    # 7-element LinRange{Float64}:
    #   1.0,1.33333,1.66667,2.0,2.33333,2.66667,3.0
    summary(io, r)
    println(io, ":")
    print_range(io, r)
end

function show(io::IO, ::MIME"text/plain", r::LogRange)  # display LogRange like LinRange
    isempty(r) && return show(io, r)
    summary(io, r)
    println(io, ":")
    print_range(io, r, " ", ", ", "", " \u2026 ")
end

function _isself(ft::DataType)
    ftname = ft.name
    name = ftname.singletonname
    ftname.name === name && return false
    mod = parentmodule(ft)
    bpart = lookup_binding_partition(tls_world_age(), GlobalRef(mod, name))
    if binding_kind(bpart) == PARTITION_KIND_BACKDATED_CONST
        # Read the constant directly, since `getglobal` would warn about (or with
        # `--depwarn=error`, refuse) accessing it from a world prior to its definition
        return ft === typeof(partition_restriction(bpart))
    end
    return isdefinedglobal(mod, name) && ft === typeof(getglobal(mod, name))
end

function show(io::IO, ::MIME"text/plain", f::Function)
    get(io, :compact, false)::Bool && return show(io, f)
    ft = typeof(f)
    name = ft.name.singletonname
    if isa(f, Core.IntrinsicFunction)
        print(io, f)
        id = Core.Intrinsics.bitcast(Int32, f)
        print(io, " (intrinsic function #$id)")
    elseif isa(f, Core.Builtin)
        print(io, name, " (built-in function)")
    else
        n = length(methods(f))
        m = n==1 ? "method" : "methods"
        sname = string(name)
        if _isself(ft) || '#' in sname
            print(io, sname)
        elseif was_global_function(ft.name)
            show_global_name(io, ft.name, true)
        else
            print(io, string("(::", ft, ")"))
        end
        what = startswith(sname, '@') ? "macro" : "generic function"
        print(io, " (", what, " with $n $m)")
    end
end

show(io::IO, ::MIME"text/plain", c::ComposedFunction) = show(io, c)
show(io::IO, ::MIME"text/plain", c::Returns) = show(io, c)
show(io::IO, ::MIME"text/plain", s::Splat) = show(io, s)

# Pseudo-character representing an ANSI delimiter
struct ANSIDelimiter
    del::SubString{String}
end
ncodeunits(c::ANSIDelimiter) = ncodeunits(c.del)
textwidth(::ANSIDelimiter) = 0

# An iterator similar to `pairs(::String)` but whose values are Char or ANSIDelimiter
struct ANSIIterator{S<:Union{String,SubString{String}}}
    str::S
end
ANSIIterator(s::AbstractString) = ANSIIterator(String(s))

function _ansi_escape_end(str, start)
    start > ncodeunits(str) && return nothing
    byte = codeunit(str, start)
    UInt8('@') <= byte <= UInt8('_') || return nothing
    byte == UInt8('[') || return start
    idx = start + 1
    while idx <= ncodeunits(str) && UInt8('0') <= codeunit(str, idx) <= UInt8('?')
        idx += 1
    end
    while idx <= ncodeunits(str) && UInt8(' ') <= codeunit(str, idx) <= UInt8('/')
        idx += 1
    end
    idx <= ncodeunits(str) && UInt8('@') <= codeunit(str, idx) <= UInt8('~') || return nothing
    return idx
end

IteratorSize(::Type{<:ANSIIterator}) = SizeUnknown()
eltype(::Type{<:ANSIIterator}) = Pair{Int, Union{Char,ANSIDelimiter}}
function iterate(iter::ANSIIterator, idx=1)
    str = iter.str
    item = iterate(str, idx)
    item === nothing && return nothing
    char, next = item
    if char == '\e'
        stop = _ansi_escape_end(str, next)
        if stop !== nothing
            return (idx => ANSIDelimiter(SubString(str, idx, stop)), stop + 1)
        end
    end
    return (idx => char, next)
end
textwidth(I::ANSIIterator) = mapreduce(textwidth∘last, +, I; init=0)

function _truncate_at_width_or_chars(ignore_ANSI::Bool, str::AbstractString, width::Int, rpad::Bool=false, chars="\r\n", truncmark="…")
    truncwidth = textwidth(truncmark)
    (width <= 0 || width < truncwidth) && return ""
    wid = truncidx = lastidx = 0
    # if str needs to be truncated, truncidx is the index of truncation.
    stop = false # once set, only ANSI delimiters will be kept as new characters.
    needANSIend = false # set if the last ANSI delimiter before truncidx is not "\033[0m".
    I = ignore_ANSI ? ANSIIterator(str) : pairs(str)
    for (i, c) in I
        if c isa ANSIDelimiter
            truncidx == 0 && (needANSIend = c.del != "\033[0m")
            lastidx = i + ncodeunits(c) - 1
        else
            stop && break
            wid += textwidth(c)
            truncidx == 0 && wid > (width - truncwidth) && (truncidx = lastidx)
            lastidx = i
            c in chars && break
            stop = wid >= width
        end
    end
    lastidx == 0 && return rpad ? ' '^width : ""
    str[lastidx] in chars && (lastidx = prevind(str, lastidx))
    ANSIend = needANSIend ? "\033[0m" : ""
    pad = rpad ? repeat(' ', max(0, width-wid)) : ""
    truncidx == 0 && (truncidx = lastidx)
    if lastidx < lastindex(str)
        return string(SubString(str, 1, truncidx), ANSIend, truncmark, pad)
    else
        return string(str, ANSIend, pad)
    end
end

function show(io::IO, ::MIME"text/plain", iter::Union{KeySet,ValueIterator})
    isempty(iter) && get(io, :compact, false)::Bool && return show(io, iter)
    summary(io, iter)
    isempty(iter) && return
    print(io, ". ", isa(iter,KeySet) ? "Keys" : "Values", ":")
    limit = get(io, :limit, false)::Bool
    if limit
        sz = displaysize(io)
        rows, cols = sz[1] - 3, sz[2]
        rows < 2 && (print(io, " …"); return)
        cols < 4 && (cols = 4)
        cols -= 2 # For prefix "  "
        rows -= 1 # For summary
    else
        rows = cols = typemax(Int)
    end

    for (i, v) in enumerate(iter)
        print(io, "\n  ")
        i == rows < length(iter) && (print(io, "⋮"); break)

        if limit
            str = sprint(show, v, context=io, sizehint=0)
            str = _truncate_at_width_or_chars(get(io, :color, false)::Bool, str, cols)
            print(io, str)
        else
            show(io, v)
        end
    end
end

function show(io::IO, ::MIME"text/plain", t::AbstractDict{K,V}) where {K,V}
    (isempty(t) || !haslength(t)) && return show(io, t)
    # show more descriptively, with one line per key/value pair
    recur_io = IOContext(io, :SHOWN_SET => t)
    limit = get(io, :limit, false)::Bool
    if !haskey(io, :compact)
        recur_io = IOContext(recur_io, :compact => true)
    end
    recur_io_k = IOContext(recur_io, :typeinfo=>keytype(t))
    # the summary `pairs(::NamedTuple)` does not tell the types of the values
    valinfo = t isa Pairs{Symbol, <:Any, Nothing, <:NamedTuple} ? Any : valtype(t)
    recur_io_v = IOContext(recur_io, :typeinfo=>valinfo)

    summary(io, t)
    isempty(t) && return
    print(io, ":")
    show_circular(io, t) && return
    keywidth = 0
    if limit
        sz = displaysize(io)
        rows, cols = sz[1] - 3, sz[2]
        rows < 2   && (print(io, " …"); return)
        cols < 12  && (cols = 12) # Minimum widths of 2 for key, 4 for value
        cols -= 6 # Subtract the widths of prefix "  " separator " => "
        rows -= 1 # Subtract the summary

        # determine max key width to align the output, caching the strings
        hascolor = get(recur_io, :color, false)
        ks = Vector{String}(undef, min(rows, length(t)))
        vs = Vector{String}(undef, min(rows, length(t)))
        valwidth = 0
        for (i, (k, v)) in enumerate(t)
            i > rows && break
            ks[i] = sprint(show, k, context=recur_io_k, sizehint=0)
            vs[i] = sprint(show, v, context=recur_io_v, sizehint=0)
            keywidth = clamp(hascolor ? textwidth(ANSIIterator(ks[i])) : textwidth(ks[i]), keywidth, cols)
            valwidth = clamp(hascolor ? textwidth(ANSIIterator(vs[i])) : textwidth(vs[i]), valwidth, cols)
        end
        if keywidth > max(div(cols, 2), cols - valwidth)
            keywidth = max(cld(cols, 3), cols - valwidth)
        end
    else
        rows = cols = typemax(Int)
    end

    for (i, (k, v)) in enumerate(t)
        print(io, "\n  ")
        if i == rows < length(t)
            print(io, rpad("⋮", keywidth), " => ⋮")
            break
        end

        if limit
            key = _truncate_at_width_or_chars(hascolor, ks[i], keywidth, true)
        else
            key = sprint(show, k, context=recur_io_k, sizehint=0)
        end
        print(recur_io, key)
        print(io, " => ")

        if limit
            val = _truncate_at_width_or_chars(hascolor, vs[i], cols - keywidth)
            print(io, val)
        else
            show(recur_io_v, v)
        end
    end
end

function summary(io::IO, t::AbstractSet)
    n = length(t)
    showarg(io, t, true)
    print(io, " with ", n, (n==1 ? " element" : " elements"))
end

function show(io::IO, ::MIME"text/plain", t::AbstractSet{T}) where T
    isempty(t) && return show(io, t)
    # show more descriptively, with one line per value
    recur_io = IOContext(io, :SHOWN_SET => t)
    limit = get(io, :limit, false)::Bool

    summary(io, t)
    isempty(t) && return
    print(io, ":")
    show_circular(io, t) && return
    if limit
        sz = displaysize(io)
        rows, cols = sz[1] - 3, sz[2]
        rows < 2   && (print(io, " …"); return)
        cols -= 2 # Subtract the width of prefix "  "
        cols < 4  && (cols = 4) # Minimum widths of 4 for value
        rows -= 1 # Subtract the summary
    else
        rows = cols = typemax(Int)
    end

    for (i, v) in enumerate(t)
        print(io, "\n  ")
        if i == rows < length(t)
            print(io, rpad("⋮", 2))
            break
        end

        if limit
            str = sprint(show, v, context=recur_io, sizehint=0)
            print(io, _truncate_at_width_or_chars(get(io, :color, false)::Bool, str, cols))
        else
            show(recur_io, v)
        end
    end
end

function show(io::IO, ::MIME"text/plain", opt::JLOptions)
    println(io, "JLOptions(")
    fields = fieldnames(JLOptions)
    nfields = length(fields)
    for (i, f) in enumerate(fields)
        v = getfield(opt, i)
        if isa(v, Ptr{UInt8})
            v = (v != C_NULL) ? unsafe_string(v) : ""
        elseif isa(v, Ptr{Ptr{UInt8}})
            v = unsafe_load_commands(v)
        end
        println(io, "  ", f, " = ", repr(v), i < nfields ? "," : "")
    end
    print(io, ")")
end

function show(io::IO, ::MIME"text/plain", t::Task)
    show(io, t)
    if istaskfailed(t)
        println(io)
        show_task_exception(io, t, indent = false)
    end
end

# Compact summary: the default field-recursive show would descend the
# intrusive child list (unbounded, possibly very deep) via `child_head`.
function show(io::IO, src::Core.CancellationTokenSource)
    print(io, "CancellationTokenSource(")
    sev = cancel_severity(src)
    if sev === nothing
        print(io, "active")
    else
        r = sev.request
        print(io, r == 0x1 ? "cancelled" :
                  r == 0x3 ? "cancelled, abandon external" :
                  r == 0x4 ? "cancelled, abandon all" :
                  "cancelled, severity $(repr(r))")
    end
    np = Int(src.nparents)
    np > 0 && print(io, ", ", np, np == 1 ? " parent" : " parents")
    print(io, ")")
end


print(io::IO, s::Symbol) = (write(io,s); nothing)

"""
    IOContext

`IOContext` provides a mechanism for passing output configuration settings among [`show`](@ref) methods.

In short, it is an immutable dictionary that is a subclass of `IO`. It supports standard
dictionary operations such as [`getindex`](@ref), and can also be used as an I/O stream.
"""
struct IOContext{IO_t <: IO} <: AbstractPipe
    io::IO_t
    dict::ImmutableDict{Symbol, Any}

    function IOContext{IO_t}(io::IO_t, dict::ImmutableDict{Symbol, Any}) where IO_t<:IO
        io isa IOContext && (io = io.io) # implicitly unwrap, since the io.dict field is not useful anymore, and could confuse pipe_reader consumers
        return new(io, dict)
    end
end

# (Note that TTY and TTYTerminal io types have an implied :color property.)
ioproperties(io::IO) = get(io, :color, false) ? ImmutableDict{Symbol,Any}(:color, true) : ImmutableDict{Symbol,Any}()
ioproperties(io::IOContext) = io.dict
# these can probably be deprecated, but there is a use in the ecosystem for them
unwrapcontext(io::IO) = (io,)
unwrapcontext(io::IOContext) = (io.io,)

function IOContext(io::IO, dict::ImmutableDict{Symbol, Any})
    return IOContext{typeof(io)}(io, dict)
end

function IOContext(io::IOContext, dict::ImmutableDict{Symbol, Any})
    return typeof(io)(io.io, dict)
end


convert(::Type{IOContext}, io::IOContext) = io
convert(::Type{IOContext}, io::IO) = IOContext(io, ioproperties(io))::IOContext
convert(::Type{IOContext{IO_t}}, io::IOContext{IO_t}) where {IO_t} = io
convert(::Type{IOContext{IO_t}}, io::IO) where {IO_t} = IOContext{IO_t}(io, ioproperties(io))::IOContext{IO_t}

IOContext(io::IO) = convert(IOContext, io)
IOContext{IO_t}(io::IO) where {IO_t} = convert(IOContext{IO_t}, io)

function IOContext(io::IO, KV::Pair)
    d = ioproperties(io)
    return IOContext(io, ImmutableDict{Symbol,Any}(d, KV[1], KV[2]))
end

"""
    IOContext(io::IO, context::IOContext)

Create an `IOContext` that wraps an alternate `IO` but inherits the properties of `context`.

!!! note
    Unless explicitly set in the wrapped `io` the `displaysize` of `io` will not be inherited.
    This is because by default `displaysize` is not a property of IO objects themselves, but lazily inferred,
    as the size of the terminal window can change during the lifetime of the IO object.
"""
IOContext(io::IO, context::IO) = IOContext(io, ioproperties(context))

"""
    IOContext(io::IO, KV::Pair...)
    IOContext(io::IO, KVs::Tuple{Vararg{Pair}})

Create an `IOContext` that wraps a given stream, adding the specified `key=>value` pairs to
the properties of that stream (note that `io` can itself be an `IOContext`).

 - use `(key => value) in io` to see if this particular combination is in the properties set
 - use `get(io, key, default)` to retrieve the most recent value for a particular key

The following properties are in common use:

 - `:compact`: Boolean specifying that values should be printed more compactly, e.g.
   that numbers should be printed with fewer digits. Containers may set this when
   printing their elements, e.g. when there is little space per element as in
   multi-column matrices. `:compact` output should not contain line breaks.
 - `:limit`: Boolean specifying that containers should be truncated, e.g. showing `…` in
   place of most elements.
 - `:displaysize`: A `Tuple{Int,Int}` giving the size in rows and columns to use for text
   output. This can be used to override the display size for called functions, but to
   get the size of the screen use the `displaysize` function.
 - `:typeinfo`: a `Type` characterizing the information already printed
   concerning the type of the object about to be displayed. This is mainly useful when
   displaying a collection of objects of the same type, so that redundant type information
   can be avoided (e.g. `[Float16(0)]` can be shown as "Float16[0.0]" instead
   of "Float16[Float16(0.0)]" : while displaying the elements of the array, the `:typeinfo`
   property will be set to `Float16`).
 - `:color`: Boolean specifying whether ANSI color/escape codes are supported/expected.
   By default, this is determined by whether `io` is a compatible terminal and by any
   `--color` command-line flag when `julia` was launched.
 - `:hexunsigned`: Boolean specifying whether to print unsigned integers in
   hexadecimal. Defaults to `true`, otherwise they will be printed in decimal.

!!! compat "Julia 1.14"
    The `:hexunsigned` option requires Julia 1.14 or later.

!!! compat "Julia 1.15"
    Passing the pairs as a tuple requires Julia 1.15 or later.

# Examples

```jldoctest
julia> io = IOBuffer();

julia> printstyled(IOContext(io, :color => true), "string", color=:red)

julia> takestring!(io)
"\\e[31mstring\\e[39m"

julia> printstyled(io, "string", color=:red)

julia> takestring!(io)
"string"
```

```jldoctest
julia> print(IOContext(stdout, :compact => false), 1.12341234)
1.12341234
julia> print(IOContext(stdout, :compact => true), 1.12341234)
1.12341
```

```jldoctest
julia> function f(io::IO)
           if get(io, :short, false)
               print(io, "short")
           else
               print(io, "loooooong")
           end
       end
f (generic function with 1 method)

julia> f(stdout)
loooooong
julia> f(IOContext(stdout, :short => true))
short
```
"""
IOContext(io::IO, KV::Pair, KVs::Pair...) = IOContext(IOContext(io, KV), KVs...)
IOContext(io::IO, KVs::Tuple{Vararg{Pair}}) = IOContext(io, KVs...)

show(io::IO, ctx::IOContext) = (print(io, "IOContext("); show(io, ctx.io); print(io, ")"))

pipe_reader(io::IOContext) = io.io
pipe_writer(io::IOContext) = io.io
lock(io::IOContext) = lock(io.io)
unlock(io::IOContext) = unlock(io.io)

in(key_value::Pair, io::IOContext) = in(key_value, io.dict, ===)
in(key_value::Pair, io::IO) = false
haskey(io::IOContext, key) = haskey(io.dict, key)
haskey(io::IO, key) = false
getindex(io::IOContext, key) = getindex(io.dict, key)
getindex(io::IO, key) = throw(KeyError(key))
get(io::IOContext, key, default) = get(io.dict, key, default)
get(io::IO, key, default) = default
keys(io::IOContext) = keys(io.dict)
keys(io::IO) = keys(ImmutableDict{Symbol,Any}())

displaysize(io::IOContext) = haskey(io, :displaysize) ? io[:displaysize]::Tuple{Int,Int} : displaysize(io.io)::Tuple{Int,Int}

show_circular(io::IO, @nospecialize(x)) = false
function show_circular(io::IOContext, @nospecialize(x))
    d = 1
    for (k, v) in io.dict
        if k === :SHOWN_SET
            if v === x
                printstyled(io, "#= circular reference @-$d =#"; color = :yellow)
                return true
            end
            d += 1
        end
    end
    return false
end

"""
    show([io::IO = stdout], x)

Write a text representation of a value `x` to the output stream `io`. New types `T`
should overload `show(io::IO, x::T)`. The representation used by `show` generally
includes Julia-specific formatting and type information, and should be parseable
Julia code when possible.

[`repr`](@ref) returns the output of `show` as a string.

For a more verbose human-readable text output for objects of type `T`, define
`show(io::IO, ::MIME"text/plain", ::T)` in addition. Checking the `:compact`
[`IOContext`](@ref) key (often checked as `get(io, :compact, false)::Bool`)
of `io` in such methods is recommended,
since some containers show their elements by calling this method with
`:compact => true`.

See also [`print`](@ref), which writes un-decorated representations.

# Examples
```jldoctest
julia> show("Hello World!")
"Hello World!"
julia> print("Hello World!")
Hello World!
```
"""
show(io::IO, @nospecialize(x)) = show_default(io, x)

show(x) = show(stdout, x)

# avoid inferring show_default on the type of `x`
show_default(io::IO, @nospecialize(x)) = _show_default(io, inferencebarrier(x))

function _show_default(io::IO, @nospecialize(x))
    t = typeof(x)
    show(io, inferencebarrier(t)::DataType)
    print(io, '(')
    nf = nfields(x)
    nb = sizeof(x)::Int
    if nf != 0 || nb == 0
        if !show_circular(io, x)
            recur_io = IOContext(io, Pair{Symbol,Any}(:SHOWN_SET, x),
                                 Pair{Symbol,Any}(:typeinfo, Any))
            for i in 1:nf
                f = fieldname(t, i)
                if !isdefined(x, f)
                    print(io, undef_ref_str)
                else
                    show(recur_io, getfield(x, i))
                end
                if i < nf
                    print(io, ", ")
                end
            end
        end
    else
        print(io, "0x")
        r = Ref{Any}(x)
        nbits = Core.bitsizeof(t)
        nbytes = cld(nbits, 8)
        GC.@preserve r begin
            p = unsafe_convert(Ptr{Cvoid}, r)
            for i in (nbytes - 1):-1:0
                byte = unsafe_load(convert(Ptr{UInt8}, p + i))
                if i == nbytes - 1 && nbits % 8 != 0
                    byte &= (UInt8(1) << (nbits % 8)) - UInt8(1)
                    print(io, string(byte, base = 16, pad = cld(nbits % 8, 4)))
                else
                    print(io, string(byte, base = 16, pad = 2))
                end
            end
        end
    end
    print(io,')')
end

function active_module()
    if ccall(:jl_is_in_pure_context, Bool, ())
        error("active_module() should not be called from a pure context")
    end
    if !@isdefined(active_repl) || active_repl === nothing
        return Main
    end
    return invokelatest(active_module, active_repl)::Module
end

module UsesBaseOnly
end

function show_function(io::IO, f::Function, compact::Bool, fallback::Function)
    fname = typeof(f).name
    if fname.name === fname.singletonname
        fallback(io, f)
    elseif compact
        print(io, fname.singletonname)
    elseif isdefined(fname, :module) && isdefinedglobal(fname.module, fname.singletonname) && isconst(fname.module, fname.singletonname) &&
            getglobal(fname.module, fname.singletonname) === f
        # this used to call the removed internal function `is_exported_from_stdlib`, which effectively
        # just checked for exports from Base.
        mod = get(io, :module, UsesBaseOnly)
        if !(isvisible(fname.singletonname, fname.module, mod) || fname.module === mod)
            print(io, fname.module, ".")
            show_field_sym(io, fname.singletonname)
        else
            show_sym(io, fname.singletonname)
        end
    elseif was_global_function(fname)
        show_global_name(io, fname, true, get(io, :module, UsesBaseOnly)::Union{Module,Nothing})
    else
        fallback(io, f)
    end
end

show(io::IO, f::Function) = show_function(io, f, get(io, :compact, false)::Bool, show_default)
print(io::IO, f::Function) = show_function(io, f, true, show)

function show(io::IO, f::Core.IntrinsicFunction)
    if !(get(io, :compact, false)::Bool)
        print(io, "Core.Intrinsics.")
    end
    print(io, nameof(f))
end

print(io::IO, f::Core.IntrinsicFunction) = print(io, nameof(f))

show(io::IO, ::MIME"text/plain", ::Core.TypeofBottom) = print(io, "Union{}")

function print_without_params(@nospecialize(x))
    b = unwrap_unionall(x)
    return isa(b, DataType) && b.name.wrapper === x
end

function has_free_typevar_name(@nospecialize(x), name::Symbol)
    for v in find_free_typevars(x)
        v isa TypeVar && v.name === name && return true
    end
    return false
end

# Take the outer `where`s off `x`, and return their variables and the body. A variable is
# renamed if it would capture another one with the same name that is free in `x`, whether
# that one belongs to a `where` around `x` or to none. The name `_` is always replaced,
# since it can't be used as a value.
function unwrap_wheres(@nospecialize(x))
    wheres = TypeVar[]
    while x isa UnionAll
        var = x.var
        name = var.name
        counter = 0
        while name === :_ || has_free_typevar_name(x, name)
            counter += 1
            name = Symbol(var.name, counter)
        end
        if counter == 0
            x = x.body
        else
            var = TypeVar(name, var.lb, var.ub)
            x = x{var}
        end
        push!(wheres, var)
    end
    return wheres, x
end

modulesof!(s::Set{Module}, x::TypeVar) = modulesof!(s, x.ub)
modulesof!(s::Set{Module}, ::Core.TypeApp) = s
function modulesof!(s::Set{Module}, x::TypeEq)
    p = type_parameter(x)
    # the parameter may be a non-type value, e.g. `Type{1}` (#62897)
    p isa Union{Core.AnyType,TypeVar} ? modulesof!(s, p) : s
end
modulesof!(s::Set{Module}, x::Core.TypeEgal) = modulesof!(s, type_parameter(x))
function modulesof!(s::Set{Module}, x::Type)
    x = unwrap_unionall(x)
    if x isa DataType
        push!(s, parentmodule(x))
    elseif x isa TypeEq
        modulesof!(s, x)
    elseif x isa Core.TypeEgal
        modulesof!(s, x)
    elseif x isa Union
        modulesof!(s, x.a)
        modulesof!(s, x.b)
    end
    s
end

function has_other_free_typevars(@nospecialize(x), free_before)
    has_free_typevars(x) || return false
    for v in find_free_typevars(x)
        seen = false
        for p in free_before
            if p === v
                seen = true
                break
            end
        end
        seen || return true
    end
    return false
end

# Whether `env` has a TypeVar that isn't in `applied`, the alias applied to `env`, so that there is
# no value to show for this parameter. For example, `NTuple{0,T}` is `Tuple{}` for any `T`.
function has_unused_typevar(env::SimpleVector, @nospecialize(applied))
    for p in env
        p isa TypeVar && !has_typevar(applied, p) && return true
    end
    return false
end

# Return a copy of the type alias `alias` with every bounded binder replaced by
# an unbounded one, so that `typeintersect_env` can match an open `x` (whose free
# typevars are not yet known to satisfy the alias' bounds) against the alias.
# The binders are rewritten from the innermost outward, so that a bound that
# references an outer binder is rewritten consistently with that binder.
function unbounded_typealias(@nospecialize(alias))
    alias isa UnionAll || return alias
    body = unbounded_typealias(alias.body)
    var = alias.var
    if var.lb === Union{} && var.ub === Any
        body === alias.body && return alias
        return UnionAll(var, body)
    end
    newvar = TypeVar(var.name)
    return UnionAll(newvar, UnionAll(var, body){newvar})
end

# Reconstruct the closed type that the (possibly open) `x` is a piece of, by
# re-wrapping it in the typevars bound by the surrounding printing context (the
# `:unionall_env` entries of `io`). Subtype tests use this so that the
# context-bound typevars are quantified rather than treated as rigid free
# variables, while the rest of the alias machinery keeps operating on the open
# `x` whose free typevars must be matched against the alias' parameters.
function reapply_unionall_env(io::Union{IO,Nothing}, @nospecialize(x))
    if io isa IOContext
        for (key, val) in io.dict
            if key === :unionall_env && val isa TypeVar
                x = UnionAll(val, x)
            end
        end
    end
    return x
end

function make_typealias(@nospecialize(x::Type), io::Union{IO,Nothing}=nothing)
    Any === x && return nothing
    x <: Tuple && return nothing
    mods = modulesof!(Set{Module}(), x)
    replace!(mods, Core=>Base)
    properx = reapply_unionall_env(io, x)
    # Match the aliases against the body of `x`, so that both sides of the comparison below
    # have the same typevars. If they were bound by a `where`, subtyping would have to match
    # them, which can take exponential time.
    body = unwrap_unionall(x)
    free_before = find_free_typevars(body)
    aliases = Tuple{GlobalRef,SimpleVector}[]
    for mod in mods
        for name in unsorted_names(mod)
            if isdefinedglobal(mod, name) && !isdeprecated(mod, name) && isconst(mod, name)
                alias = getglobal(mod, name)
                if alias isa Type && !has_free_typevars(alias) && !print_without_params(alias) && properx <: alias
                    if alias isa UnionAll
                        (_ti, env) = typeintersect_env(body, unbounded_typealias(alias))
                        # ti === Union{} && continue # impossible, since we already checked that x <: alias
                        env = env::SimpleVector
                        # unwrap `svec(tvar, constrained)` env markers down to the TypeVar
                        env = Core.svec(Any[e isa SimpleVector ? e[1] : e for e in env]...)
                        # TODO: In some cases (such as the following), the `env` is over-approximated.
                        #       We'd like to disable `fix_inferred_var_bound` since we'll already do that fix-up here.
                        #       (or detect and reverse the computation of it here).
                        #   T = Array{Array{T,1}, 1} where T
                        #   (ti, env) = ccall(:jl_type_intersection_with_env, Any, (Any, Any), T, Vector)
                        #   env[1].ub.var == T.var
                        applied = try
                                # this can fail if `x` contains a covariant
                                # union, and the non-matching branch of the
                                # union has additional restrictions on the
                                # bounds of the environment that are not met by
                                # the instantiation found above, or if a part of
                                # the alias that `x` doesn't have is invalid, as
                                # `NTuple{0,Tuple{Union{}}}`
                                alias{env...}
                            catch ex
                                ex isa Union{TypeError,ErrorException} || rethrow()
                                continue
                            end
                        has_unused_typevar(env, applied) && continue
                        applied = rewrap_free_typevars(applied, free_before)
                        has_other_free_typevars(applied, free_before) && continue
                        applied == body || continue # it couldn't figure out the parameter matching
                    elseif alias === x
                        env = Core.svec()
                    else
                        continue # not a complete match
                    end
                    push!(aliases, (GlobalRef(mod, name), env))
                end
            end
        end
    end
    if length(aliases) > 1
        # Compare the original aliases, before applying their parameters.
        # Equivalent or incomparable aliases remain ambiguous.
        candidates = aliases
        aliases = filter(candidates) do (name, _)
            alias = getglobal(name.mod, name.name)
            !any(candidates) do (other_name, _)
                other = getglobal(other_name.mod, other_name.name)
                other <: alias && !(alias <: other)
            end
        end
    end
    if length(aliases) == 1
        return aliases[1]
    end
end

isgensym(s::Symbol) = '#' in string(s)

function show_can_elide(p::TypeVar, wheres::Vector, elide::Int, env::SimpleVector, skip::Int)
    elide == 0 && return false
    wheres[elide] === p || return false
    for i = (elide + 1):length(wheres)
        v = wheres[i]::TypeVar
        has_typevar(v.lb, p) && return false
        has_typevar(v.ub, p) && return false
    end
    for i = eachindex(env)
        i == skip && continue
        has_typevar(env[i], p) && return false
    end
    return true
end

# Show the type or value `p` as a type parameter. `show` prints `Int32(7)` like the `Int` 7, but
# `Val{Int32(7)}` and `Val{7}` are different types, so the type of the integer is needed here.
function show_typeparam(io::IO, @nospecialize(p))
    if p isa BitSigned && !(p isa Int)
        show(io, typeof(p))
        print(io, "(", p, ")")
    elseif (p isa Tuple || p isa NamedTuple) && nfields(p) > 0
        n = nfields(p)
        print(io, "(")
        for i = 1:n
            i > 1 && print(io, ", ")
            if p isa NamedTuple
                show_sym(io, fieldname(typeof(p), i))
                print(io, " = ")
            end
            show_typeparam(io, getfield(p, i))
        end
        print(io, n == 1 ? ",)" : ")")
    else
        show(io, p)
    end
    nothing
end

function show_typeparams(io::IO, env::SimpleVector, orig::SimpleVector, wheres::Vector)
    n = length(env)
    elide = length(wheres)
    function egal_var(p::TypeVar, @nospecialize o)
        return o isa TypeVar &&
            ccall(:jl_types_struct_equiv, Cint, (Any, Any), p.ub, o.ub) != 0 &&
            ccall(:jl_types_struct_equiv, Cint, (Any, Any), p.lb, o.lb) != 0
    end
    for i = n:-1:1
        p = env[i]
        if p isa TypeVar
            if i == n && egal_var(p, orig[i]) && show_can_elide(p, wheres, elide, env, i)
                n -= 1
                elide -= 1
            elseif p.lb === Union{} && isgensym(p.name) && show_can_elide(p, wheres, elide, env, i)
                elide -= 1
            elseif p.ub === Any && isgensym(p.name) && show_can_elide(p, wheres, elide, env, i)
                elide -= 1
            end
        end
    end
    if n > 0
        print(io, "{")
        for i = 1:n
            p = env[i]
            if p isa TypeVar
                if p.lb === Union{} && something(findfirst(@nospecialize(w) -> w === p, wheres), 0) > elide
                    print(io, "<:")
                    show(io, p.ub)
                elseif p.ub === Any && something(findfirst(@nospecialize(w) -> w === p, wheres), 0) > elide
                    print(io, ">:")
                    show(io, p.lb)
                else
                    show(io, p)
                end
            else
                show_typeparam(io, p)
            end
            i < n && print(io, ", ")
        end
        print(io, "}")
    end
    resize!(wheres, elide)
    nothing
end

function show_typealias_name(io::IO, name::GlobalRef)
    if !(get(io, :compact, false)::Bool)
        # Print module prefix unless alias is visible from module passed to
        # IOContext. If :module is not set, default to Main.
        # nothing can be used to force printing prefix.
        from = get(io, :module, Main)
        if (from === nothing || !isvisible(name.name, name.mod, from))
            show(io, name.mod)
            print(io, ".")
        end
    end
    print(io, name.name)
    return nothing
end

function show_typealias(io::IO, name::GlobalRef, env::SimpleVector, wheres::Vector)
    show_typealias_name(io, name)
    isempty(env) && return
    io = IOContext(io)
    for p in wheres
        io = IOContext(io, :unionall_env => p)
    end
    orig = getfield(name.mod, name.name)
    vars = TypeVar[]
    while orig isa UnionAll
        push!(vars, orig.var)
        orig = orig.body
    end
    show_typeparams(io, env, Core.svec(vars...), wheres)
    nothing
end

# When `x` is printed as an alias with the parameters `env`, some variables need a `where`
# after it. Return these variables, and the parameters. Variables with clashing names are
# renamed in both.
function make_wheres(io::IO, env::SimpleVector, @nospecialize(x::Type))
    seen = IdSet()
    wheres = TypeVar[]
    # record things printed by the context
    if io isa IOContext
        for (key, val) in io.dict
            if key === :unionall_env && val isa TypeVar && has_typevar(x, val)
                push!(seen, val)
            end
        end
    end
    # record things in x to print outermost
    while x isa UnionAll
        if !(x.var in seen)
            push!(seen, x.var)
            push!(wheres, x.var)
        end
        x = x.body
    end
    # record remaining things in env to print innermost
    for i = length(env):-1:1
        p = env[i]
        if p isa TypeVar && !(p in seen)
            push!(seen, p)
            pushfirst!(wheres, p)
        end
    end
    isempty(wheres) && return wheres, env
    # put the parameters into a type, so that renaming a variable also reaches the bounds of
    # the others
    params = Tuple{Any[Val{p} for p in env]...}
    for i = length(wheres):-1:1
        params = UnionAll(wheres[i], params)
    end
    wheres, params = unwrap_wheres(params)
    env = Any[(p::DataType).parameters[1] for p in (params::DataType).parameters]
    return wheres, Core.svec(env...)
end

function show_wheres(io::IO, wheres::Vector{TypeVar})
    isempty(wheres) && return
    io = IOContext(io)
    n = length(wheres)
    for i = 1:n
        p = wheres[i]
        print(io, n == 1 ? " where " : i == 1 ? " where {" : ", ")
        show(io, p)
        io = IOContext(io, :unionall_env => p)
    end
    n > 1 && print(io, "}")
    nothing
end

function show_typealias(io::IO, @nospecialize(x::Type))
    alias = make_typealias(x, io)
    alias === nothing && return false
    wheres, env = make_wheres(io, alias[2], x)
    show_typealias(io, alias[1], env, wheres)
    show_wheres(io, wheres)
    return true
end

# Return the members of the union `x`, each with a `where` for just the typevars that it uses.
function closed_uniontypes(@nospecialize(x::Type))
    members = Any[]
    for p in uniontypes(unwrap_unionall(x))
        t = rewrap_unionall(p, x)
        push!(members, rewrap_free_typevars(unwrap_unionall(t), find_free_typevars(t)))
    end
    return members
end

# Whether one of `types` is the same as `t`, up to the names of typevars.
function has_equivalent_type(types::Vector{Any}, @nospecialize(t))
    for p in types
        ccall(:jl_types_struct_equiv, Cint, (Any, Any), t, p) != 0 && return true
    end
    return false
end

# Test `a <: b` for two unions, but without trying to match typevars that are bound by a `where`
# in `a` with those in `b`, for which subtyping may need exponential time. So each member of `a`
# has to be the same as one of `b`, up to the names of typevars, or a subtype of `b` after taking
# the `where`s off, which makes sense only for typevars that have a `where` in both.
function is_union_subtype(@nospecialize(a::Type), @nospecialize(b::Type))
    b_members = closed_uniontypes(b)
    b_body = Union{Any[unwrap_unionall(p) for p in b_members]...}
    b_vars = find_free_typevars(b_body)
    b_free = find_free_typevars(b)
    for t in closed_uniontypes(a)
        has_equivalent_type(b_members, t) && continue
        body = t
        while body isa UnionAll
            (body.var in b_vars && !(body.var in b_free)) || return false
            body = body.body
        end
        (body isa TypeVar || b_body isa TypeVar) && return false
        body <: b_body || return false
    end
    return true
end

function make_typealiases(@nospecialize(x::Type))
    aliases = SimpleVector[]
    Any === x && return aliases, Union{}
    x <: Tuple && return aliases, Union{}
    mods = modulesof!(Set{Module}(), x)
    replace!(mods, Core=>Base)
    free_before = find_free_typevars(x)
    xenv = UnionAll[]
    each = Any[]
    for p in uniontypes(unwrap_unionall(x))
        p isa UnionAll && push!(xenv, p)
        push!(each, rewrap_unionall(p, x))
    end
    x isa UnionAll && push!(xenv, x)
    for mod in mods
        for name in unsorted_names(mod)
            if isdefinedglobal(mod, name) && !isdeprecated(mod, name) && isconst(mod, name)
                alias = getglobal(mod, name)
                if alias isa Type && !has_free_typevars(alias) && !print_without_params(alias) && !(alias <: Tuple)
                    (ti, env) = typeintersect_env(x, unbounded_typealias(alias))
                    ti === Union{} && continue
                    # make sure this alias wasn't from an unrelated part of the Union
                    mod2 = modulesof!(Set{Module}(), alias)
                    mod in mod2 || (mod === Base && Core in mod2) || continue
                    env = env::SimpleVector
                    # unwrap `svec(tvar, constrained)` env markers down to the TypeVar
                    env = Core.svec(Any[e isa SimpleVector ? e[1] : e for e in env]...)
                    applied = alias
                    if !isempty(env)
                        applied = try
                                # this can fail if `x` contains a covariant
                                # union, and the non-matching branch of the
                                # union has additional restrictions on the
                                # bounds of the environment that are not met by
                                # the instantiation found above, or if a part of
                                # the alias that `x` doesn't have is invalid, as
                                # `NTuple{0,Tuple{Union{}}}`
                                alias{env...}
                            catch ex
                                ex isa Union{TypeError,ErrorException} || rethrow()
                                continue
                            end
                    end
                    has_unused_typevar(env, applied) && continue
                    ul = unionlen(applied)
                    for p in xenv
                        applied = rewrap_unionall(applied, p)
                    end
                    applied = rewrap_free_typevars(applied, free_before)
                    has_other_free_typevars(applied, free_before) && continue
                    is_union_subtype(applied, x) || continue # parameter matching didn't make a subtype
                    print_without_params(x) && (env = Core.svec())
                    for typ in each # check that the alias also fully subsumes at least component of the input
                        typ isa TypeVar && continue
                        if is_union_subtype(typ, applied)
                            push!(aliases, Core.svec(GlobalRef(mod, name), env, applied, (ul, -length(env))))
                            break
                        end
                    end
                end
            end
        end
    end
    if isempty(aliases)
        return aliases, Union{}
    end
    sort!(aliases, by = x -> x[4]::Tuple{Int,Int}, rev = true) # heuristic sort by "best" environment
    let applied = Union{}
        applied1 = Union{}
        keep = SimpleVector[]
        prev = (0, 0)
        for alias in aliases
            alias4 = alias[4]::Tuple{Int,Int}
            if alias4[1] < 2
                if !is_union_subtype(alias[3], applied)
                    applied1 = Union{applied1, alias[3]}
                    push!(keep, alias)
                end
            elseif alias4 == prev || !is_union_subtype(alias[3], applied)
                applied = applied1 = Union{applied1, alias[3]}
                push!(keep, alias)
                prev = alias4
            end
        end
        return keep, applied1
    end
end

function show_unionaliases(io::IO, x::Union)
    aliases, applied = make_typealiases(x)
    isempty(aliases) && return false
    first = true
    tvar = false
    for typ in uniontypes(x)
        if isa(typ, TypeVar)
            tvar = true # sort bare TypeVars to the end
            continue
        elseif is_union_subtype(typ, applied)
            continue
        end
        print(io, first ? "Union{" : ", ")
        first = false
        show(io, typ)
    end
    if first && !tvar && length(aliases) == 1
        alias = aliases[1]
        wheres, env = make_wheres(io, alias[2]::SimpleVector, alias[3])
        show_typealias(io, alias[1], env, wheres)
        show_wheres(io, wheres)
    else
        for alias in aliases
            print(io, first ? "Union{" : ", ")
            first = false
            wheres, env = make_wheres(io, alias[2]::SimpleVector, alias[3])
            show_typealias(io, alias[1], env, wheres)
            show_wheres(io, wheres)
        end
        if tvar
            for typ in uniontypes(x)
                if isa(typ, TypeVar)
                    print(io, ", ")
                    show(io, typ)
                end
            end
        end
        print(io, "}")
    end
    return true
end

function show(io::IO, ::MIME"text/plain", @nospecialize(x::Type))
    if !print_without_params(x)
        body = unwrap_unionall(x)
        if make_typealias(x, io) !== nothing || (body isa Union && is_union_subtype(body, make_typealiases(body)[2]))
            show(IOContext(io, :compact => true), x)
            if !(get(io, :compact, false)::Bool)
                printstyled(io, " (alias for "; color = :light_black)
                printstyled(IOContext(io, :compact => false), x, color = :light_black)
                printstyled(io, ")"; color = :light_black)
            end
            return
        end
    end
    show(io, x)
    # give a helpful hint for function types
    if x isa DataType && x !== UnionAll && !(get(io, :compact, false)::Bool)
        tn = x.name::Core.TypeName
        globname = tn.singletonname
        if is_global_function(tn, globname)
            print(io, " (singleton type of function ")
            show_sym(io, globname)
            print(io, ", subtype of Function)")
        end
    end
end

function show_typeegal(io::IO, @nospecialize(x::Core.TypeEgal))
    print(io, "Core.TypeEgal{")
    show(io, type_parameter(x))
    print(io, "}")
end
function show(io::IO, @nospecialize(x::Core.AnyType))
    if x isa Core.TypeofBottom
        print(io, "Union{}")
    elseif x isa Core.TypeEgal
        show_typeegal(io, x)
    elseif x isa TypeEq
        show_typeeq(io, x)
    else
        _show_type(io, inferencebarrier(x))
    end
end
# `Type{T}` is the familiar user-facing spelling and is used for all normal
# (compact) printing. In non-compact contexts (e.g. the REPL's `text/plain`
# display) the canonical kind name `TypeEq{T}` is shown instead, so that a
# concrete `Type{T}` renders as `Type{T} (alias for TypeEq{T})`.
function show_typeeq(io::IO, @nospecialize(x::TypeEq), wheres::Vector{TypeVar}=TypeVar[])
    print(io, get(io, :compact, true)::Bool ? "Type" : "TypeEq")
    # `nothing` instead of the variable of `Type`, so that `{T}` is never left
    # out: the kind `TypeEq` is not the same as `TypeEq{T} where T`.
    show_typeparams(io, Core.svec(type_parameter(x)), Core.svec(nothing), wheres)
end
function _show_type(io::IO, @nospecialize(x::Type))
    if x isa Core.TypeEgal
        show_typeegal(io, x)
        return
    elseif print_without_params(x)
        show_type_name(io, (unwrap_unionall(x)::DataType).name)
        return
    elseif get(io, :compact, true)::Bool && show_typealias(io, x)
        return
    elseif x isa TypeEq
        show_typeeq(io, x)
        return
    elseif x isa DataType
        show_datatype(io, x)
        return
    elseif x isa Union
        if get(io, :compact, true)::Bool && show_unionaliases(io, x)
            return
        end
        print(io, "Union")
        show_delim_array(io, uniontypes(x), '{', ',', '}', false)
        return
    elseif x === Union{}
        print(io, "Union{}")
        return
    end

    wheres, x = unwrap_wheres(x::UnionAll)
    let io = IOContext(io)
        for var in wheres
            io = IOContext(io, :unionall_env => var)
        end
        if x isa DataType
            show_datatype(io, x, wheres)
        elseif x isa TypeEq
            show_typeeq(io, x, wheres)
        else
            show(io, x)
        end
    end
    show_wheres(io, wheres)
end

# Check whether 'sym' (defined in module 'parent') is visible from module 'from'
# If an object with this name exists in 'from', we need to check that it's the same binding
# and that it's not deprecated.
# `@constprop :none` so concrete-eval doesn't bake binding edges (often on `Main.sym`)
# into the show machinery, where any rebinding of the name would invalidate it (#61667)
@constprop :none function isvisible(sym::Symbol, parent::Module, from::Module)
    isdeprecated(parent, sym) && return false
    isdefinedglobal(from, sym) || return false
    isdefinedglobal(parent, sym) || return false
    parent_binding = convert(Core.Binding, GlobalRef(parent, sym))
    from_binding = convert(Core.Binding, GlobalRef(from, sym))
    while true
        from_binding === parent_binding && return true
        partition = lookup_binding_partition(tls_world_age(), from_binding)
        is_some_explicit_imported(binding_kind(partition)) || break
        from_binding = partition_restriction(partition)::Core.Binding
    end
    parent_partition = lookup_binding_partition(tls_world_age(), parent_binding)
    from_partition = lookup_binding_partition(tls_world_age(), from_binding)
    if is_defined_const_binding(binding_kind(parent_partition)) && is_defined_const_binding(binding_kind(from_partition))
        return parent_partition.restriction === from_partition.restriction
    end
    return false
end

function is_global_function(tn::Core.TypeName, globname::Union{Symbol,Nothing})
    if globname !== nothing && isconcretetype(tn.wrapper) && tn !== DataType.name # ignore that typeof(DataType)===DataType, since it is valid but not useful
        globname_str = string(globname::Symbol)
        if '#' ∉ globname_str && '@' ∉ globname_str && isdefined(tn, :module)
            if isdefinedglobal(tn.module, globname) && isconst(tn.module, globname) &&
                    isa(getglobal(tn.module, globname), tn.wrapper)
                return true
            end
            return was_global_function(tn)
        end
    end
    return false
end

# Whether `tn` is the type of a function that was bound to its global name in earlier worlds only.
# Such a function can be shown with `show_global_name(io, tn, true)`.
function was_global_function(tn::Core.TypeName)
    return tn.name !== tn.singletonname && issingletontype(tn.wrapper) && isdefined(tn, :module) &&
        check_world_bounded(tn, true) !== nothing
end

# Find the last worlds in which the type `tn`, or its instance if `globfunc`, was bound to its global
# name. Return `nothing` if it still is in the latest world, or if it never was.
function check_world_bounded(tn::Core.TypeName, globfunc::Bool=false)
    name = globfunc ? tn.singletonname : tn.name
    bnd = ccall(:jl_get_module_binding, Ref{Core.Binding}, (Any, Any, Cint), tn.module, name, true)
    isdefined(bnd, :partitions) || return nothing
    partition = @atomic bnd.partitions
    while true
        if is_defined_const_binding(binding_kind(partition))
            cval = partition_restriction(partition)
            if globfunc ? isa(cval, tn.wrapper) : (isa(cval, Type) && cval <: tn.wrapper)
                max_world = @atomic partition.max_world
                max_world == typemax(UInt) && return nothing
                return Int(partition.min_world):Int(max_world)
            end
        end
        next = @atomic partition.next
        # The last partition's `next` is a backreference to the owning Binding.
        next isa Core.BindingPartition || return nothing
        partition = next
    end
end

function show_type_name(io::IO, tn::Core.TypeName)
    if tn === UnionAll.name
        # by coincidence, `typeof(Type)` is a valid representation of the UnionAll type.
        # intercept this case and print `UnionAll` instead.
        return print(io, "UnionAll")
    end
    globfunc = is_global_function(tn, tn.singletonname)
    globfunc && print(io, "typeof(")
    show_global_name(io, tn, globfunc)
    globfunc && print(io, ")")
    nothing
end

# Print the global name of the type `tn`, or that of its instance if `globfunc`. If the name has
# another value now, print it with `@world`, so that it can still be evaluated.
# `@constprop :none` since the name of a type is almost always a constant for inference, which would
# then analyze all of this once more for each new type that something shows.
@constprop :none function show_global_name(io::IO, tn::Core.TypeName, globfunc::Bool,
                          from::Union{Module,Nothing}=get(io, :module, Main)::Union{Module,Nothing})
    sym = (globfunc ? tn.singletonname : tn.name)::Symbol
    quo = false
    world = check_world_bounded(tn, globfunc)
    world !== nothing && print(io, "@world(")
    if !(get(io, :compact, false)::Bool)
        # Print module prefix unless type is visible from module passed to
        # IOContext If :module is not set, default to Main.
        # nothing can be used to force printing prefix
        if isdefined(tn, :module) && (from === nothing || !isvisible(sym, tn.module, from))
            show(io, tn.module)
            print(io, ".")
            if isoperator(sym)
                print(io, ':')
                if needs_quote_parens(sym)
                    print(io, '(')
                    quo = true
                end
            end
        end
    end
    show_sym(io, sym)
    quo && print(io, ")")
    world !== nothing && print(io, ", ", world, ")")
    nothing
end

function maybe_kws_nt(x::DataType)
    # manually-written version of
    # x <: (Pairs{Symbol, eltype(NT), Nothing, NT} where NT <: NamedTuple)
    x.name === typename(Pairs) || return nothing
    length(x.parameters) == 4 || return nothing
    x.parameters[1] === Symbol || return nothing
    p4 = x.parameters[4]
    if (isa(p4, DataType) && p4.name === typename(NamedTuple) && length(p4.parameters) == 2)
        syms, types = p4.parameters
        types isa DataType || return nothing
        x.parameters[2] === eltype(p4) || return nothing
        isa(syms, Tuple) || return nothing
        x.parameters[3] === Nothing || return nothing
        return p4
    end
    return nothing
end

function show_datatype(io::IO, x::DataType, wheres::Vector{TypeVar}=TypeVar[])
    parameters = x.parameters::SimpleVector
    istuple = x.name === Tuple.name
    isnamedtuple = x.name === typename(NamedTuple)
    kwsnt = maybe_kws_nt(x)
    n = length(parameters)

    # Print tuple types with homogeneous tails longer than max_n compactly using `NTuple` or `Vararg`
    if istuple
        if n == 0
            print(io, "Tuple{}")
            return
        end

        # find the length of the homogeneous tail
        max_n = 3
        taillen = 1
        pn = parameters[n]
        fulln = n
        vakind = :none
        vaN = 0
        if pn isa Core.TypeofVararg
            if isdefined(pn, :N)
                vaN = pn.N
                if vaN isa Int
                    taillen = vaN
                    fulln += taillen - 1
                    vakind = :fixed
                else
                    vakind = :bound
                end
            else
                vakind = :unbound
            end
            pn = unwrapva(pn)
        end
        if !(pn isa TypeVar || pn isa Type)
            # prefer Tuple over NTuple if it contains something other than types
            # (e.g. if the user has switched the N and T accidentally)
            taillen = 0
        elseif vakind === :none || vakind === :fixed
            for i in (n-1):-1:1
                if parameters[i] === pn
                    taillen += 1
                else
                    break
                end
            end
        end

        # prefer NTuple over Tuple if it is a Vararg without a fixed length
        # and prefer Tuple for short lists of elements
        if (vakind == :bound && n == 1 == taillen) || (vakind === :fixed && taillen == fulln > max_n) ||
           (vakind === :none && taillen == fulln > max_n)
            print(io, "NTuple{")
            vakind === :bound ? show(io, vaN) : print(io, fulln)
            print(io, ", ")
            show(io, pn)
            print(io, "}")
        else
            print(io, "Tuple{")
            headlen = (taillen > max_n ? fulln - taillen : fulln)
            for i = 1:headlen
                i > 1 && print(io, ", ")
                if vakind === :unbound && i == n && pn === Any
                    print(io, "Vararg") # `Tuple{..., Vararg}` is stored as `Vararg{Any}`
                else
                    show_typeparam(io, vakind === :fixed && i >= n ? pn : parameters[i])
                end
            end
            if headlen < fulln
                headlen > 0 && print(io, ", ")
                print(io, "Vararg{")
                show(io, pn)
                print(io, ", ", fulln - headlen, "}")
            end
            print(io, "}")
        end
        return
    elseif isnamedtuple
        syms, types = parameters
        if syms isa Tuple && types isa DataType && length(types.parameters) == length(syms) && !isvatuple(types)
            print(io, "@NamedTuple{")
            show_at_namedtuple(io, syms, types)
            print(io, "}")
            return
        end
    elseif get(io, :backtrace, false)::Bool && kwsnt !== nothing
        # simplify the type representation of keyword arguments
        # when printing signature of keyword method in the stack trace
        print(io, "@Kwargs{")
        show_at_namedtuple(io, kwsnt.parameters[1]::Tuple, kwsnt.parameters[2]::DataType)
        print(io, "}")
        return
    end

    show_type_name(io, x.name)
    show_typeparams(io, parameters, (unwrap_unionall(x.name.wrapper)::DataType).parameters, wheres)
end

# Print `sym` as the name of a `NamedTuple` field, before `=` or `::`.
# Like `show_sym`, but escape operators too: `(& = 1,)` and `@NamedTuple{+::Int}` are not valid
function show_namedtuple_key(io::IO, sym::Symbol)
    if isidentifier(sym)
        show_sym(io, sym)
    else
        print(io, "var\"", escape_raw_string(string(sym)), '"')
    end
end

function show_at_namedtuple(io::IO, syms::Tuple, types::DataType)
    first = true
    for i in eachindex(syms)
        if !first
            print(io, ", ")
        end
        show_namedtuple_key(io, syms[i]::Symbol)
        typ = types.parameters[i]
        if typ !== Any
            print(io, "::")
            show_typeparam(io, typ)
        end
        first = false
    end
end

function show_supertypes(io::IO, typ::DataType)
    print(io, typ)
    while typ != Any
        typ = supertype(typ)
        print(io, " <: ", typ)
    end
end

show_supertypes(typ::DataType) = show_supertypes(stdout, typ)

"""
    @show exs...

Prints one or more expressions, and their results, to `stdout`, and returns the last result.

See also [`show`](@ref), [`@info`](@ref man-logging), [`println`](@ref).

# Examples
```jldoctest
julia> x = @show 1+2
1 + 2 = 3
3

julia> @show x^2 x/2;
x ^ 2 = 9
x / 2 = 1.5
```
"""
macro show(exs...)
    blk = Expr(:block)
    for ex in exs
        push!(blk.args, :(println($(sprint(show_unquoted,ex)*" = "),
                                  repr(begin local value = $(Expr(:block, __source__, esc(ex))) end))))
    end
    isempty(exs) || push!(blk.args, :value)
    return blk
end

function show(io::IO, tn::Core.TypeName)
    print(io, "typename(")
    show_type_name(io, tn)
    print(io, ")")
end

nonnothing_nonmissing_typeinfo(io::IO) = nonmissingtype(nonnothingtype(get(io, :typeinfo, Any)))
show(io::IO, b::Bool) = print(io, nonnothing_nonmissing_typeinfo(io) === Bool ? (b ? "1" : "0") : (b ? "true" : "false"))
show(io::IO, ::Nothing) = print(io, "nothing")
# Machine integers are written into an `IOBuffer` in place, without a temporary `String`.
print_dec(io::IO, n::Signed) = (write(io, string(n)); nothing)
print_dec(io::IO, n::Unsigned) = print(io, string(n))
print_dec(io::Union{IOBuffer,IOContext{IOBuffer}}, n::BitSigned) = print_dec(io, unsigned(abs(n)), n < 0)
print_dec(io::Union{IOBuffer,IOContext{IOBuffer}}, n::BitUnsigned) = print_dec(io, n, false)
print_dec(io::IOContext{IOBuffer}, x::BitUnsigned, neg::Bool) = print_dec(io.io, x, neg)
function print_dec(io::IOBuffer, x::BitUnsigned, neg::Bool)
    nd = ndigits(x)
    pos = reserve_end!(io, neg + nd)
    if pos == 0
        write(io, dec(x, 1, neg))
        return nothing
    end
    data = io.data
    neg && (@inbounds data[pos] = UInt8('-'))
    append_c_digits_fast(nd, x, data, pos + neg)
    commit_reserved!(io, pos + neg + nd)
    return nothing
end
show_hex(io::IO, n::Unsigned) = print(io, "0x", string(n, pad = cld(Core.bitsizeof(n), 4), base = 16))
show_hex(io::IOContext{IOBuffer}, x::BitUnsigned) = show_hex(io.io, x)
function show_hex(io::IOBuffer, x::BitUnsigned)
    nd = cld(Core.bitsizeof(x), 4)
    pos = reserve_end!(io, 2 + nd)
    pos == 0 && return @invoke show_hex(io::IO, x::Unsigned)
    data = io.data
    @inbounds data[pos] = UInt8('0')
    @inbounds data[pos + 1] = UInt8('x')
    i = pos + 1 + nd
    @inbounds while i > pos + 1 # a byte, two digits, at a time from the end
        d1, d2 = (x % UInt8) >> 0x4, (x % UInt8) & 0xf
        data[i - 1] = d1 + ifelse(d1 > 0x9, 0x57, 0x30)
        data[i] = d2 + ifelse(d2 > 0x9, 0x57, 0x30)
        x >>= 0x8
        i -= 2
    end
    commit_reserved!(io, pos + 2 + nd)
    return nothing
end

show(io::IO, n::Signed) = print_dec(io, n)
function show(io::IO, n::Unsigned)
    if get(io, :hexunsigned, true)::Bool
        show_hex(io, n)
    else
        if get(io, :typeinfo, Nothing)::Type == typeof(n)
            print(io, n)
        else
            print(io, typeof(n), "($(n))")
        end
    end
end
print(io::IO, n::Unsigned) = print_dec(io, n)

has_tight_type(p::Pair) =
    typeof(p.first)  == typeof(p).parameters[1] &&
    typeof(p.second) == typeof(p).parameters[2]

isdelimited(io::IO, x) = true
isdelimited(io::IO, x::Function) = !isoperator(nameof(x)) # don't print `x`, it may contain itself

# !isdelimited means that the Pair is printed with "=>" (like in "1 => 2"),
# without its explicit type (like in "Pair{Integer,Integer}(1, 2)")
isdelimited(io::IO, p::Pair) = !(has_tight_type(p) || get(io, :typeinfo, Any) == typeof(p))

# these are infix operators for the parser, although `isoperator` is false for their names
isdelimited(io::IO, ::Union{typeof(in), typeof(isa)}) = false

function gettypeinfos(io::IO, p::Pair)
    typeinfo = get(io, :typeinfo, Any)
    p isa typeinfo <: Pair ?
        fieldtype(typeinfo, 1) => fieldtype(typeinfo, 2) :
        Any => Any
end

function show(io::IO, p::Pair)
    isdelimited(io, p) && return show_pairtyped(io, p)
    typeinfos = gettypeinfos(io, p)
    for i = (1, 2)
        io_i = IOContext(io, :typeinfo => typeinfos[i])
        isdelimited(io_i, p[i]) || print(io, "(")
        show(io_i, p[i])
        isdelimited(io_i, p[i]) || print(io, ")")
        i == 1 && print(io, get(io, :compact, false)::Bool ? "=>" : " => ")
    end
end

function show_pairtyped(io::IO, p::Pair{K,V}) where {K,V}
    show(io, typeof(p))
    show(io, (p.first, p.second))
end

function show(io::IO, m::Module)
    if is_root_module(m)
        print(io, nameof(m))
    else
        print_fullname(io, m)
    end
end
# The call to print_fullname above was originally `print(io, join(fullname(m),"."))`,
# which allocates. The method below provides the same behavior without allocating.
# See https://github.com/JuliaLang/julia/pull/42773 for perf information.
function print_fullname(io::IO, m::Module)
    mp = parentmodule(m)
    if m === Main || m === Base || m === Core || mp === m
        show_sym(io, nameof(m))
    else
        print_fullname(io, mp)
        print(io, '.')
        show_sym(io, nameof(m))
    end
end

sourceinfo_slotnames(src::CodeInfo) = sourceinfo_slotnames(src.slotnames)
function sourceinfo_slotnames(slotnames::Vector{Symbol})
    names = Dict{String,Int}()
    printnames = Vector{String}(undef, length(slotnames))
    for i in eachindex(slotnames)
        if slotnames[i] === :var"#unused#"
            printnames[i] = "_"
            continue
        end
        name = string(slotnames[i])
        idx = get!(names, name, i)
        if idx != i || isempty(name)
            printname = "$name@_$i"
            idx > 0 && (printnames[idx] = "$name@_$idx")
            names[name] = 0
        else
            printname = name
        end
        printnames[i] = printname
    end
    return printnames
end

show(io::IO, mi::Core.MethodInstance) = show_mi(io, mi)
function show(io::IO, codeinst::Core.CodeInstance)
    print(io, "CodeInstance for ")
    def = codeinst.def
    if isa(def, Core.ABIOverride)
        show_mi(io, def.def)
        print(io, " (ABI Overridden)")
    else
        show_mi(io, def::MethodInstance)
    end
    if codeinst.owner !== nothing
        print(io, " (foreign)")
    end
end

function show_mi(io::IO, mi::Core.MethodInstance, from_stackframe::Bool=false)
    def = mi.def
    if isa(def, Method)
        if isdefined(def, :generator) && mi === def.generator
            print(io, "MethodInstance generator for ")
            show(io, def)
        else
            print(io, "MethodInstance for ")
            show_tuple_as_call(io, def.name, mi.specTypes; qualified=true)
        end
    else
        print(io, "Toplevel MethodInstance thunk")
        # `thunk` is not very much information to go on. If this
        # MethodInstance is part of a stacktrace, it gets location info
        # added by other means.  But if it isn't, then we should try
        # to print a little more identifying information.
        if !from_stackframe && isdefined(mi, :cache)
            ci = mi.cache
            if ci.owner === :uninferred
                di = ci.inferred.debuginfo
                file, line = IRShow.debuginfo_firstline(di)
                file = string(file)
                line = isempty(file) || line < 0 ? "<unknown>" : "$file:$line"
                print(io, " from ", def, " starting at ", line)
            end
        end
    end
end

function show_delim_array(io::IO, itr::Union{AbstractArray,SimpleVector}, op, delim, cl,
                          delim_one, i1=first(LinearIndices(itr)), l=last(LinearIndices(itr)))
    print(io, op)
    if !show_circular(io, itr)
        recur_io = IOContext(io, :SHOWN_SET => itr)
        first = true
        i = i1
        if l >= i1
            while true
                if !isassigned(itr, i)
                    print(io, undef_ref_str)
                else
                    x = itr[i]
                    show(recur_io, x)
                end
                if i == l
                    delim_one && first && print(io, delim)
                    break
                end
                i += 1
                first = false
                print(io, delim)
                print(io, ' ')
            end
        end
    end
    print(io, cl)
end

function show_delim_array(io::IO, itr, op, delim, cl, delim_one, i1=1, n=typemax(Int))
    print(io, op)
    if !show_circular(io, itr)
        recur_io = IOContext(io, :SHOWN_SET => itr)
        y = iterate(itr)
        first = true
        i0 = i1-1
        while i1 > 1 && y !== nothing
            y = iterate(itr, y[2])
            i1 -= 1
        end
        if y !== nothing
            typeinfo = get(io, :typeinfo, Any)
            while true
                x = y[1]
                y = iterate(itr, y[2])
                show(IOContext(recur_io, :typeinfo => itr isa typeinfo <: Tuple ?
                                             fieldtype(typeinfo, i1+i0) :
                                             typeinfo),
                     x)
                i1 += 1
                if y === nothing || i1 > n
                    delim_one && first && print(io, delim)
                    break
                end
                first = false
                print(io, delim)
                print(io, ' ')
            end
        end
    end
    print(io, cl)
end

show(io::IO, t::Tuple) = show_delim_array(io, t, '(', ',', ')', true)
show(io::IO, v::SimpleVector) = show_delim_array(io, v, "svec(", ',', ')', false)

show(io::IO, s::Symbol) = show_quoted_sym(io, s)

## Abstract Syntax Tree (AST) printing ##

# Summary:
#   print(io, ex) defers to show_unquoted(io, ex)
#   show(io, ex) defers to show_unquoted(io, QuoteNode(ex))
#   show_unquoted(io, ex) does the heavy lifting
#
# AST printing should follow two rules:
#   1. Meta.parse(string(ex)) == ex
#   2. eval(Meta.parse(repr(ex))) == ex
#
# Rule 1 means that printing an expression should generate Julia code which
# could be reparsed to obtain the original expression. This code should be
# unambiguous and as readable as possible.
#
# Rule 2 means that showing an expression should generate a quoted version of
# print’s output. Parsing and then evaling this output should return the
# original expression.
#
# This is consistent with many other show methods, i.e.:
#   show(Set([1,2,3]))                     # ==> "Set{Int64}([2,3,1])"
#   eval(Meta.parse("Set{Int64}([2,3,1])")) # ==> An actual set
# While this isn’t true of ALL show methods, it is of all ASTs.

const ExprNode = Union{Expr, QuoteNode, SlotNumber, LineNumberNode, SSAValue,
                       GotoNode, GotoIfNot, GlobalRef, PhiNode, PhiCNode, UpsilonNode,
                       ReturnNode}
# Operators have precedence levels from 1-N, and show_unquoted defaults to a
# precedence level of 0 (the fourth argument). The top-level print and show
# methods use a precedence of -1 to specially allow space-separated macro syntax.
# IOContext(io, :unquote_fallback => false) tells show_unquoted to treat any
# Expr whose head is :$ as if it is inside a quote, preventing fallback to the
# "unhandled" case: this is used by print/string to be lawful to Rule 1 above.
# On the contrary, show/repr have to follow Rule 2, requiring any Expr whose
# head is :$ and which is not inside a quote to fallback to the "unhandled" case:
# this is behavior is triggered by IOContext(io, :unquote_fallback => true)
print(        io::IO, ex::ExprNode)    = (show_unquoted(IOContext(io, :unquote_fallback => false), ex, 0, -1); nothing)
show(         io::IO, ex::ExprNode)    = show_unquoted_quote_expr(IOContext(io, :unquote_fallback => true), ex, 0, 0)
show_unquoted(io::IO, ex)              = show_unquoted(io, ex, 0, 0)
show_unquoted(io::IO, ex, indent::Int) = show_unquoted(io, ex, indent, 0)
show_unquoted(io::IO, ex, ::Int,::Int) = show(io, ex)
show_unquoted(io::IO, ex, indent::Int, prec::Int, ::Int) = show_unquoted(io, ex, indent, prec)

## AST printing constants ##

const indent_width = 4
# Operators that need parentheses after a `:`, as in `:(==)`. Otherwise, the `:` and a `:` or `=` at
# their start read as `::` or `:=`, and `..` and a dot after it, as in `a.:(..).(x)`, read as `...`.
const quoted_syms = Set{Symbol}([:(:),:(::),:(:=),:(=),:(==),:(===),:(=>),:(..)])
# Whether `sym` is one of them, or one with a suffix, as in `:(==₁)`
needs_quote_parens(sym::Symbol) = sym in quoted_syms || (startswith(string(sym), '=') && isoperator(sym))
const uni_syms = Set{Symbol}([:(::), :(<:), :(>:)])
const uni_ops = Set{Symbol}([:(+), :(-), :(!), :(¬), :(~), :(√), :(∛), :(∜), :(∓), :(±),
                             :.+, :.-, :.~, :.∓, :.±])
# operators that are not called when written in front of `(`: `<:(a...)` is `Expr(:<:, :(a...))`
const prefix_syntax_ops = Set{Symbol}([:(<:), :(>:), :(&), :($)])
const expr_infix_wide = Set{Symbol}([
    :(=), :(+=), :(-=), :(*=), :(/=), :(\=), :(^=), :(&=), :(|=), :(÷=), :(%=), :(>>>=), :(>>=), :(<<=),
    :(.=), :(.+=), :(.-=), :(.*=), :(./=), :(.\=), :(.^=), :(.&=), :(.|=), :(.÷=), :(.%=), :(.>>>=), :(.>>=), :(.<<=),
    :(&&), :(||), :(.&&), :(.||), :(<:), :($=), :(⊻=), :(>:), :(-->),
    :(:=), :(≔), :(⩴), :(≕)])
const expr_infix = Set{Symbol}([:(:), :(->), :(::)])
const expr_infix_any = union(expr_infix, expr_infix_wide)
const expr_calls  = Dict(:call => ('(',')'), :calldecl => ('(',')'),
                         :ref => ('[',']'), :curly => ('{','}'), :(.) => ('(',')'))
const expr_parens = Dict(:tuple=>('(',')'), :vcat=>('[',']'),
                         :hcat =>('[',']'), :row =>('[',']'), :vect=>('[',']'),
                         :ncat =>('[',']'), :nrow =>('[',']'),
                         :braces=>('{','}'), :bracescat=>('{','}'))


# (This asks the runtime's frontend, for bootstrapping: once Base has loaded
# JuliaSyntax, Base.jl replaces it with one that asks that, as it does
# Meta.isoperator etc.)
"""
    operator_precedence(s::Symbol)

Return an integer representing the precedence of a binary operator `s`, relative to
other operators. Higher-numbered operators take precedence over lower-numbered
operators. Return `0` if `s` is not a valid binary operator.

(The precedence of *unary* operators is handled differently, including cases like `+`
where an operator can be either unary or binary.)

# Examples
```jldoctest
julia> Base.operator_precedence(:+), Base.operator_precedence(:*), Base.operator_precedence(:.)
(11, 12, 18)

julia> Base.operator_precedence(:sin), Base.operator_precedence(:+=), Base.operator_precedence(:(=))  # (Note the necessary parens on `:(=)`)
(0, 1, 1)
```
"""
operator_precedence(s::Symbol) = Int(ccall(:jl_frontend_operator_precedence, Cint, (Cstring,), s))
operator_precedence(x::Any) = 0 # fallback for generic expression nodes
const prec_assignment = operator_precedence(:(=))
const prec_pair = operator_precedence(:(=>))
const prec_control_flow = operator_precedence(:(&&))
const prec_arrow = operator_precedence(:(-->))
const prec_comparison = operator_precedence(:(>))
const prec_power = operator_precedence(:(^))
const prec_decl = operator_precedence(:(::))

"""
    operator_associativity(s::Symbol)

Return a symbol representing the associativity of operator `s`. Left- and right-associative
operators return `:left` and `:right`, respectively. Return `:none` if `s` is non-associative
or an invalid operator.

# Examples
```jldoctest
julia> Base.operator_associativity(:-), Base.operator_associativity(:+), Base.operator_associativity(:^)
(:left, :none, :right)

julia> Base.operator_associativity(:⊗), Base.operator_associativity(:sin), Base.operator_associativity(:→)
(:left, :none, :right)
```
"""
function operator_associativity(s::Symbol)
    if operator_precedence(s) in (prec_arrow, prec_assignment, prec_control_flow, prec_pair, prec_power) ||
        (isunaryoperator(s) && !is_unary_and_binary_operator(s) && operator_precedence(s) != prec_comparison) ||
        (s === :<| || s === :|| || s == :?)
        return :right
    elseif operator_precedence(s) in (0, prec_comparison) || s in (:+, :++, :*)
        return :none
    end
    return :left
end

is_quoted(ex)            = false
is_quoted(ex::QuoteNode) = true
is_quoted(ex::Expr)      = is_expr(ex, :quote, 1) || is_expr(ex, :inert, 1)

unquoted(ex::QuoteNode)  = ex.value
unquoted(ex::Expr)       = ex.args[1]

# Whether the last thing shown for `ex` is a quoted operator, as in `:<`, `a.:<`, `1 + :<` and `x:::<`.
# What directly follows it may lex as part of the operator: `:<::T` is `:<: :T`, not `(:<)::T`.
function ends_in_quoted_operator(@nospecialize(ex))
    if isa(ex, GlobalRef)
        sym = ex.name
    elseif is_quoted(ex)
        sym = unquoted(ex)
    elseif is_expr(ex, :(.), 2) && is_quoted((ex::Expr).args[2])
        sym = unquoted((ex::Expr).args[2])
    elseif isa(ex, Expr) && !isempty(ex.args)
        # an operator expression ends with its last operand
        op = ex.head === :call ? ex.args[1] : ex.head
        return isa(op, Symbol) && isoperator(op) && ends_in_quoted_operator(ex.args[end])
    else
        return false
    end
    return isa(sym, Symbol) && isoperator(sym) && !isidentifier(sym) && !needs_quote_parens(sym)
end

## AST printing helpers ##

function printstyled end
function with_output_color end

emphasize(io, str::AbstractString, col = Base.error_color()) = get(io, :color, false)::Bool ?
    printstyled(io, str; color=col, bold=true) :
    print(io, uppercase(str))

show_linenumber(io::IO, line)       = printstyled(io, "#= line ", line, " =#", color=:light_black)
show_linenumber(io::IO, line, file) = printstyled(io, "#= ", file, ":", line, " =#", color=:light_black)
show_linenumber(io::IO, line, file::Nothing) = show_linenumber(io, line)

# show a block, e g if/for/etc
function show_block(io::IO, head, args::Vector, body, indent::Int, quote_level::Int)
    print(io, head)
    # as a condition, an assignment or a pair needs parentheses
    prec = head in (:if, :elseif, :while) ? prec_pair : 0
    # commas go between the bindings of `let` and `for`, but not after a line number
    last_binding = something(findlast(x -> !isa(x, LineNumberNode), args), 0)
    for (i, arg) in enumerate(args)
        print(io, ' ')
        if head === :for
            show_iteration_spec(io, arg, indent + indent_width, quote_level)
        else
            show_unquoted(io, arg, indent + indent_width, prec, quote_level)
        end
        i < last_binding && !isa(arg, LineNumberNode) && print(io, ',')
    end

    ind = head === :module || head === :baremodule ? indent : indent + indent_width
    exs = is_expr(body, :block) ? body.args : Any[body]
    for ex in exs
        print(io, '\n', " "^ind)
        show_unquoted(io, ex, ind, -1, quote_level)
    end
    print(io, '\n', " "^indent)
end
show_block(io::IO,head,    block,i::Int, quote_level::Int) = show_block(io,head, [], block,i, quote_level)
function show_block(io::IO, head, arg, block, i::Int, quote_level::Int)
    # A block is a list in `for i = a, j = b` and `let a = 1, b = 2`. The parser also wraps the
    # condition of `elseif` in a block, to record its line. Any other block is code.
    islist = is_expr(arg, :block) && (head === :for || head === :let ||
        head === :elseif && count(x -> !isa(x, LineNumberNode), arg.args) == 1)
    if islist
        show_block(io, head, arg.args, block, i, quote_level)
    else
        show_block(io, head, Any[arg], block, i, quote_level)
    end
end

# show an indented list
function show_list(io::IO, items, sep, indent::Int, prec::Int=0, quote_level::Int=0, enclose_operators::Bool=false,
                   kw::Bool=false)
    n = length(items)
    n == 0 && return
    indent += indent_width
    first = true
    for item in items
        !first && print(io, sep)
        parens = !is_quoted(item) &&
            (first && prec >= prec_power &&
             ((item isa Expr && item.head === :call && (callee = item.args[1]; isa(callee, Symbol) && callee in uni_ops)) ||
              (item isa Real && signbit(item)))) ||
            (enclose_operators && item isa Symbol && isoperator(item) && is_valid_identifier(item))
        parens && print(io, '(')
        if kw && is_expr(item, :kw, 2)
            item = item::Expr
            show_unquoted(io, Expr(:(=), item.args[1], item.args[2]), indent, parens ? 0 : prec, quote_level)
        elseif kw && is_expr(item, :(=), 2)
            item = item::Expr
            show_unquoted_expr_fallback(io, item)
        else
            show_unquoted(io, item, indent, parens ? 0 : prec, quote_level)
        end
        parens && print(io, ')')
        first = false
    end
end
# show items that are separated by spaces, i.e. the row of a matrix or the arguments of a macro
function show_spaced_list(io::IO, items, indent::Int, quote_level::Int)
    for (i, item) in enumerate(items)
        str = sprint(show_list, Any[item], "", indent, 0, quote_level, true; context=io)
        parens = i > 1 && starts_with_infix(str)
        i > 1 && print(io, ' ')
        print(io, parens ? "($str)" : str)
    end
end
# Whether `str` continues the item before it, if there is a space between them. An operator
# that can be infix does that in `a ::T`, `a .-b` and `a in(b)`, but not in `a -b` or `a :b`.
function starts_with_infix(str::String)
    isempty(str) && return false
    join(Iterators.takewhile(is_id_char, str)) in ("in", "isa", "where") && return true
    # these start with a character that is a prefix operator by itself
    any(op -> startswith(str, op), ("::", "!=", "++", "-->")) && return true
    c = first(str)
    op = Symbol(c)
    return !(c in (':', '&', '$')) && operator_precedence(op) > 0 && !isunaryoperator(op)
end
# show an indented list inside the parens (op, cl)
function show_enclosed_list(io::IO, op, items, sep, cl, indent, prec=0, quote_level=0, encl_ops=false, kw::Bool=false)
    print(io, op)
    show_list(io, items, sep, indent, prec, quote_level, encl_ops, kw)
    print(io, cl)
end


function show_callee(io::IO, head, func, indent, quote_level, func_args=())
    if (isa(func, Symbol) && func !== :(:) &&
            !(isoperator(func) && (head === :. || func in prefix_syntax_ops ||
                                   func in uni_ops && any(a -> is_expr(a, :parameters) || is_expr(a, :kw), func_args)))) ||
            (isa(func, Symbol) && !is_valid_identifier(func)) ||
            (isa(func, Expr) && (func.head === :. || func.head === :curly || func.head === :macroname)) ||
            isa(func, GlobalRef) ||
            isa(func, Core.BindingPartition)
        show_unquoted(io, func, indent, 0, quote_level)
    else
        print(io, '(')
        show_unquoted(io, func, indent, 0, quote_level)
        print(io, ')')
    end
end

# show a normal (non-operator) function call, e.g. f(x, y) or A[z]
# kw: `=` expressions are parsed with head `kw` in this context
function show_call(io::IO, head, func, func_args, indent, quote_level, kw::Bool)
    op, cl = expr_calls[head]
    show_callee(io, head, func, indent, quote_level, func_args)
    if head === :(.)
        print(io, '.')
    end
    if !isempty(func_args) && isa(func_args[1], Expr) && (func_args[1]::Expr).head === :parameters
        print(io, op)
        show_list(io, func_args[2:end], ", ", indent, 0, quote_level, false, kw)
        print(io, "; ")
        show_list(io, (func_args[1]::Expr).args, ", ", indent, 0, quote_level, false, kw)
        print(io, cl)
    else
        show_enclosed_list(io, op, func_args, ", ", cl, indent, 0, quote_level, false, kw)
    end
end

# Print `sym` as it would appear as an identifier name in code
# * Print valid identifiers & operators literally; also macros names if allow_macroname=true
# * Escape invalid identifiers with var"" syntax
function show_sym(io::IO, sym::Symbol; allow_macroname=false)
    if is_valid_identifier(sym)
        print(io, sym)
    elseif allow_macroname && (sym_str = string(sym); startswith(sym_str, '@'))
        print(io, '@')
        show_sym(io, Symbol(sym_str[2:end]))
    else
        print(io, "var\"", escape_raw_string(string(sym)), '"')
    end
end

# Print `sym` as it would appear after `M.`, where operators are quoted, as in `M.:+` and `M.:(==)`
function show_field_sym(io::IO, sym::Symbol)
    quoted = isoperator(sym)
    parens = quoted && needs_quote_parens(sym)
    quoted && print(io, ':')
    parens && print(io, '(')
    show_sym(io, sym)
    parens && print(io, ')')
    nothing
end

## AST printing ##

function show_unquoted(io::IO, val::SSAValue, ::Int, ::Int)
    if get(io, :maxssaid, typemax(Int))::Int < val.id
        # invalid SSAValue, print this in red for better recognition
        printstyled(io, "%", val.id; color=:red)
    else
        cls = Base.Compiler.IRShow.ssa_warn_type_class(io, val.id)
        if cls === Base.Compiler.IRShow.SSA_WARN_TYPE_STRONG
            printstyled(io, "%", val.id; color=:light_red, bold=true)
        elseif cls === Base.Compiler.IRShow.SSA_WARN_TYPE_MILD
            printstyled(io, "%", val.id; color=warn_color(), bold=true)
        else
            print(io, "%", val.id)
        end
    end
end
function show_unquoted(io::IO, sym::Symbol, ::Int, prec::Int)
    # `:` as a statement (prec == -1) needs parentheses, because no whitespace may follow it
    parens = sym === :(:) && prec < 0
    parens && print(io, '(')
    show_sym(io, sym, allow_macroname=false)
    parens && print(io, ')')
end
show_unquoted(io::IO, ex::LineNumberNode, ::Int, ::Int) = show_linenumber(io, ex.line, ex.file)
show_unquoted(io::IO, ex::GotoNode, ::Int, ::Int)       = print(io, "goto %", ex.label)
show_unquoted(io::IO, ex::GlobalRef, ::Int, ::Int)      = show_globalref(io, ex)
show_unquoted(io::IO, bpart::Core.BindingPartition, ::Int, ::Int) =
    show_globalref(io, partition_owner(bpart).globalref)

function show_globalref(io::IO, ex::GlobalRef; allow_macroname=false)
    print(io, ex.mod)
    print(io, '.')
    quoted = !isidentifier(ex.name) && !startswith(string(ex.name), "@")
    parens = quoted && (!isoperator(ex.name) || needs_quote_parens(ex.name))
    quoted && print(io, ':')
    parens && print(io, '(')
    show_sym(io, ex.name, allow_macroname=allow_macroname)
    parens && print(io, ')')
    nothing
end

function show_unquoted(io::IO, ex::SlotNumber, ::Int, ::Int)
    slotid = ex.id
    slotnames = get(io, :SOURCE_SLOTNAMES, false)
    if isa(slotnames, Vector{String}) && slotid ≤ length(slotnames)
        print(io, slotnames[slotid])
    else
        print(io, "_", slotid)
    end
end

function show_unquoted(io::IO, ex::QuoteNode, indent::Int, _prec::Int)
    if isa(ex.value, Symbol)
        show_unquoted_quote_expr(io, ex.value, indent, 0)
    else
        print(io, "\$(QuoteNode(")
        # QuoteNode does not allows for interpolation, so if ex.value is an
        # Expr it should be shown with quote_level equal to zero.
        # Calling show(io, ex.value) like this implicitly enforce that.
        show_quoted_value(io, ex.value)
        print(io, "))")
    end
end

# Show an argument of the calls in `$(QuoteNode(x))` and `$(Expr(head, x...))`, which has to
# evaluate to `x`. `show` prints a LineNumberNode as a comment, so call its constructor.
show_interpolated_arg(io::IO, @nospecialize(x)) = show(io, x)
# (`inferencebarrier`, since packages with `show` methods for their types would otherwise invalidate
# the code that prints an `Expr`)
show_interpolated_arg(io::IO, x::LineNumberNode) = inferencebarrier(show_default)(io, x)

# Show the argument of the call in `$(QuoteNode(x))`, `$(Expr(:quote, x))` or `$(Expr(:inert, x))`.
# `show` prints these IR nodes as the code that they stand for, for example `:(Base.sin)`, which
# evaluates to something else. A quoted node is a value, so call its constructor.
show_quoted_value(io::IO, @nospecialize(x)) = show_interpolated_arg(io, x)
function show_quoted_value(io::IO, @nospecialize(x::Union{GlobalRef, SlotNumber, SSAValue,
                                                         GotoNode, GotoIfNot, ReturnNode, UpsilonNode}))
    inferencebarrier(show)(io, typeof(x)) # as above
    print(io, '(')
    for i in 1:(x isa GlobalRef ? 2 : nfields(x)) # without the binding of the GlobalRef
        isdefined(x, i) || break # e.g. `ReturnNode()`
        i > 1 && print(io, ", ")
        show_quoted_value(io, getfield(x, i))
    end
    print(io, ')')
end

function show_quoted_sym(io::IO, sym::Symbol)
    if needs_quote_parens(sym) && is_normalized_name(string(sym))
        print(io, ":(", sym, ")")
    else
        if isidentifier(sym) ||
                (_isoperator(sym) && sym !== Symbol("'") && is_normalized_name(string(sym)))
            print(io, ":", sym)
        else
            print(io, "Symbol(", repr(String(sym)), ")")
        end
    end
end

function show_unquoted_quote_expr(io::IO, @nospecialize(value), indent::Int, quote_level::Int)
    if isa(value, Symbol)
        show_quoted_sym(io, value::Symbol)
    else
        if isa(value,Expr) && value.head === :block
            value = value::Expr
            show_block(IOContext(io, beginsym=>false), "quote", value, indent, quote_level)
            print(io, "end")
        else
            print(io, ":(")
            show_unquoted(io, value, indent+2, -1, quote_level)  # +2 for `:(`
            print(io, ")")
        end
    end
end

# An operator as the body gets parentheses, because `[: for i = x]` does not parse.
show_generator_body(io, ex, indent, quote_level) =
    show_list(io, Any[ex], "", indent - indent_width, 0, quote_level, true)

function show_generator(io, ex::Expr, indent, quote_level)
    if ex.head === :flatten
        fg::Expr = ex
        ranges = Any[]
        while isa(fg, Expr) && fg.head === :flatten
            push!(ranges, (fg.args[1]::Expr).args[2:end])
            fg = (fg.args[1]::Expr).args[1]::Expr
        end
        push!(ranges, fg.args[2:end])
        show_generator_body(io, fg.args[1], indent, quote_level)
        for r in ranges
            print(io, " for ")
            show_iteration_specs(io, r, indent, quote_level)
        end
    else
        show_generator_body(io, ex.args[1], indent, quote_level)
        print(io, " for ")
        show_iteration_specs(io, ex.args[2:end], indent, quote_level)
    end
end

# Show the `i = itr, outer j = itr` of a `for` loop or generator. `outer` is syntax only there. Unlike
# in an assignment, only operators that bind tighter than a comparison can be used in `itr` without
# parentheses.
function show_iteration_specs(io::IO, specs::Vector, indent::Int, quote_level::Int)
    for (i, spec) in enumerate(specs)
        i > 1 && print(io, ", ")
        show_iteration_spec(io, spec, indent + indent_width, quote_level)
    end
end
function show_iteration_spec(io::IO, @nospecialize(spec), indent::Int, quote_level::Int)
    if is_expr(spec, :(=), 2) && is_expr((spec::Expr).args[1], :outer, 1)
        var, itr = (spec::Expr).args
        print(io, "outer ")
        spec = Expr(:(=), (var::Expr).args[1], itr)
    end
    if is_expr(spec, :(=), 2)
        show_list(io, (spec::Expr).args, " = ", indent, prec_comparison, quote_level, true)
    else
        show_unquoted(io, spec, indent, 0, quote_level)
    end
end

function valid_import_path(@nospecialize(ex), allow_as = true)
    if allow_as && is_expr(ex, :as) && length((ex::Expr).args) == 2
        ex = (ex::Expr).args[1]
    end
    return is_expr(ex, :(.)) && length((ex::Expr).args) > 0 && all(a->isa(a,Symbol), (ex::Expr).args)
end

function show_import_path(io::IO, ex, quote_level)
    if !isa(ex, Expr)
        show_unquoted(io, ex)
    elseif ex.head === :(:)
        show_import_path(io, ex.args[1], quote_level)
        print(io, ": ")
        for i = 2:length(ex.args)
            if i > 2
                print(io, ", ")
            end
            show_import_path(io, ex.args[i], quote_level)
        end
    elseif ex.head === :(.)
        for i = 1:length(ex.args)
            sym = ex.args[i]::Symbol
            if sym === :(.)
                print(io, '.')
            else
                if sym === :(..)
                    # special case for https://github.com/JuliaLang/julia/issues/49168
                    print(io, "(..)")
                else
                    show_sym(io, sym, allow_macroname=(i==length(ex.args)))
                end
                i < length(ex.args) && print(io, '.')
            end
        end
    else
        show_unquoted(io, ex, 0, 0, quote_level)
    end
end

# Wrap symbols for macro names to allow them to be printed literally
function allow_macroname(ex)
    if (ex isa Symbol && first(string(ex)) == '@') ||
       ex isa GlobalRef ||
       (is_expr(ex, :(.)) && length(ex.args) == 2 &&
        (is_expr(ex.args[2], :quote) || ex.args[2] isa QuoteNode))
       return Expr(:macroname, ex)
    else
        ex
    end
end

is_core_macro(arg::GlobalRef, macro_name::AbstractString) = is_core_macro(arg, Symbol(macro_name))
is_core_macro(arg::GlobalRef, macro_name::Symbol) = arg == GlobalRef(Core, macro_name)
is_core_macro(@nospecialize(arg), macro_name::AbstractString) = false
is_core_macro(@nospecialize(arg), macro_name::Symbol) = false

# symbol for IOContext flag signaling whether "begin" is treated
# as an ordinary symbol, which is true in indexing expressions.
const beginsym = gensym(:beginsym)

function show_unquoted_expr_fallback(io::IO, ex::Expr)
    print(io, "\$(Expr(")
    show(io, ex.head)
    for arg in ex.args
        print(io, ", ")
        is_quoted(ex) ? show_quoted_value(io, arg) : show_interpolated_arg(io, arg)
    end
    print(io, "))")
end

# Whether the quote `ex`, if shown as `:(...)` inside of the quote that `show` prints, would
# contain a fallback `$(Expr(...))`, which the inner quote keeps instead of evaluating it.
function nested_quote_has_fallback(io::IO, @nospecialize(ex))
    is_expr(ex, :quote) && get(io, :unquote_fallback, true)::Bool || return false
    value = unquoted(ex)
    # the `$` of `:($x)` ends the inner quote, so a fallback in `x` is evaluated
    isa(value, Union{Expr, QuoteNode}) && !is_expr(value, :$, 1) || return false
    return occursin('$', sprint(show_unquoted, value, 0, 0, 1; context=io))
end

# TODO: implement interpolated strings
function show_unquoted(io::IO, ex::Expr, indent::Int, prec::Int, quote_level::Int = 0)
    head, args, nargs = ex.head, ex.args, length(ex.args)
    unhandled = false
    # dot (i.e. "x.y"), but not compact broadcast exps
    if head === :(.) && (nargs != 2 || !is_expr(args[2], :tuple))
        # standalone .op
        if nargs == 1 && args[1] isa Symbol && isoperator(args[1]::Symbol)
            print(io, "(.", args[1], ")")
        elseif nargs == 2 && is_quoted(args[2]) && !nested_quote_has_fallback(io, args[2])
            item = args[1]
            # field
            field = unquoted(args[2])
            parens = (!is_quoted(item) && !(item isa Symbol && isidentifier(item)) && !is_expr(item, :(.))) ||
                ends_in_quoted_operator(item)
            parens && print(io, '(')
            show_unquoted(io, item, indent, 0, quote_level)
            parens && print(io, ')')
            # .
            print(io, '.')
            # item
            fallback = get(io, :unquote_fallback, true)::Bool
            if !is_expr(args[2], :quote) &&
                    (fallback ? isa(field, Union{Expr, QuoteNode}) : is_expr(field, :$, 1))
                # `a.:(x)` has a :quote, but `a.$x` has a QuoteNode: of `$x` as parsed, and
                # of the value of `x` once the quote around it is evaluated
                x = fallback ? field : (field::Expr).args[1]
                parens = fallback || !(isa(x, Symbol) && isidentifier(x))
                print(io, '$')
                parens && print(io, '(')
                if fallback
                    show_unquoted_quote_expr(io, x, indent, 0)
                else
                    show_unquoted(io, x, indent, 0, quote_level)
                end
                parens && print(io, ')')
            else
                if isa(field, Symbol)
                    parens = needs_quote_parens(field)
                    quoted = parens || isoperator(field)
                else
                    parens = quoted = true
                end
                quoted && print(io, ':')
                parens && print(io, '(')
                show_unquoted(io, field, indent, 0, quote_level+1)
                parens && print(io, ')')
            end
        else
            unhandled = true
        end

    # infix (i.e. "x <: y" or "x = y")
    elseif (head in expr_infix_any && nargs==2)
        func_prec = operator_precedence(head)
        head_ = head in expr_infix_wide || ends_in_quoted_operator(args[1]) ? " $head " : head
        if head == :-> && is_expr(args[1], :...)
            args = Any[Expr(:tuple, args[1]), args[2]]
        end
        parens = func_prec <= prec
        parens && print(io, '(')
        if head === :->
            # `->` binds tightly on the left and loosely on the right
            show_list(io, args[1:1], "", indent, prec_decl - 1, quote_level, true)
            print(io, head_)
            show_list(io, args[2:2], "", indent, func_prec, quote_level, true)
        else
            show_list(io, args, head_, indent, func_prec, quote_level, true)
        end
        parens && print(io, ')')

    elseif head === :tuple
        print(io, "(")
        if nargs > 0 && is_expr(args[1], :parameters)
            arg1 = args[1]::Expr
            show_list(io, args[2:end], ", ", indent, 0, quote_level)
            nargs == 2 && print(io, ',')
            print(io, ";")
            if !isempty(arg1.args)
                print(io, " ")
            end
            show_list(io, arg1.args, ", ", indent, 0, quote_level, false, true)
        else
            show_list(io, args, ", ", indent, 0, quote_level)
            nargs == 1 && print(io, ',')
        end
        print(io, ")")

    # list-like forms with a type, e.g. "T[1 2; 3 4]"
    elseif head === :typed_vcat || head === :typed_hcat || head === :typed_ncat
        # print the type and defer to the untyped case
        show_callee(io, head, args[1], indent, quote_level)
        untyped = head === :typed_vcat ? :vcat : head === :typed_hcat ? :hcat : :ncat
        show_unquoted(IOContext(io, beginsym=>true), Expr(untyped, args[2:end]...), indent, prec, quote_level)

    # list-like forms, e.g. "[1, 2, 3]"
    elseif haskey(expr_parens, head)                             # :vcat etc.
        op, cl = expr_parens[head]
        if head === :vcat || head === :bracescat
            sep = "; "
        elseif head === :hcat || head === :row
            sep = " "
        elseif head === :ncat || head === :nrow
            sep = ";"^args[1]::Int * " "
            args = args[2:end]
            nargs = nargs - 1
        else
            sep = ", "
        end
        head !== :row && head !== :nrow && print(io, op)
        if head === :hcat || head === :row
            show_spaced_list(io, args, indent, quote_level)
        else
            show_list(io, args, sep, indent, 0, quote_level)
        end
        if nargs <= 1 && (head === :vcat || head === :ncat)
            print(io, sep[1:end-1])
        end
        head !== :row && head !== :nrow && print(io, cl)

    # transpose
    elseif (head === Symbol("'") && nargs == 1) || (
        # ' with unicode suffix is a call expression
        head === :call && nargs == 2 && args[1] isa Symbol &&
        ispostfixoperator(args[1]::Symbol) && args[1]::Symbol !== Symbol("'")
    )
        op, arg1 = head === Symbol("'") ? (head, args[1]) : (args[1], args[2])
        if isa(arg1, Expr) || (isa(arg1, Symbol) && isoperator(arg1::Symbol)) || (isa(arg1, Real) && signbit(arg1)) ||
                ends_in_quoted_operator(arg1)
            show_enclosed_list(io, '(', Any[arg1], ", ", ')', indent, 0)
        else
            show_unquoted(io, arg1, indent, 0, quote_level)
        end
        print(io, op)

    # function call
    elseif head === :call && nargs >= 1
        func = args[1]
        fname = isa(func, GlobalRef) ? func.name : func
        func_prec = operator_precedence(fname)
        if func_prec > 0 || (isa(fname, Symbol) && fname in uni_ops)
            func = fname
        end
        func_args = args[2:end]

        # :kw exprs are only parsed inside parenthesized calls
        if any(a->is_expr(a, :kw), func_args) || (!isempty(func_args) && is_expr(func_args[1], :parameters))
            show_call(io, head, func, func_args, indent, quote_level, true)

        # scalar multiplication (i.e. "100x")
        elseif (func === :* &&
            length(func_args) == 2 && isa(func_args[1], Union{Int, Int64, Float32, Float64}) &&
            isa(func_args[2], Symbol) &&
            !in(string(func_args[2]::Symbol)[1], ('e', 'E', 'f', (func_args[1] == 0 && func_args[1] isa Integer ?
                                                                  # don't juxtapose 0 with b, o, x
                                                                  ('b', 'o', 'x') : ())...)))
            if func_prec <= prec
                show_enclosed_list(io, '(', func_args, "", ')', indent, func_prec, quote_level)
            else
                show_list(io, func_args, "", indent, func_prec, quote_level)
            end

        # unary operator (i.e. "!z")
        elseif isa(func,Symbol) && length(func_args) == 1 && func in uni_ops
            show_unquoted(io, func, indent, 0, quote_level)
            arg1 = func_args[1]
            if isa(arg1, Expr) || (isa(arg1, Symbol) && isoperator(arg1) && is_valid_identifier(arg1)) ||
                    (isa(arg1, Real) && signbit(arg1)) || (isa(arg1, Number) && func in (:+, :-))
                show_enclosed_list(io, '(', func_args, ", ", ')', indent, func_prec)
            else
                show_unquoted(io, arg1, indent, func_prec, quote_level)
            end

        # binary operator (i.e. "x + y")
        elseif func_prec > 0 # is a binary operator
            func = func::Symbol    # operator_precedence returns func_prec == 0 for non-Symbol
            na = length(func_args)
            if (na == 2 || (na > 2 && func in (:+, :++, :*)) || (na == 3 && func === :(:))) &&
                    all(a -> !isa(a, Expr) || a.head !== :..., func_args)
                if func === :(:)
                    # `:` and an operand printed with a leading `:` would lex as `::`,
                    # and an operator printed before the `:` could lex as one with it (`<:`)
                    parts = String[]
                    for a in func_args
                        push!(parts, sprint(show_list, Any[a], "", indent, func_prec, quote_level, true; context=io))
                    end
                    # (Without `@view`: `any` for a `SubArray` of unknown type makes it slower to load
                    # packages that add methods to `any`.)
                    spaced = any(i -> startswith(parts[i], ':'), 2:na) ||
                        any(i -> ends_in_quoted_operator(func_args[i]), 1:na-1)
                    sep = spaced ? " : " : ":"
                    func_prec <= prec && print(io, '(')
                    join(io, parts, sep)
                    func_prec <= prec && print(io, ')')
                elseif func_prec <= prec
                    show_enclosed_list(io, '(', func_args, " $func ", ')', indent, func_prec, quote_level, true)
                else
                    show_list(io, func_args, " $func ", indent, func_prec, quote_level, true)
                end
            elseif na == 1
                # 1-argument call to normally-binary operator
                op, cl = expr_calls[head]
                print(io, "(")
                show_unquoted(io, func, indent, 0, quote_level)
                print(io, ")")
                show_enclosed_list(io, op, func_args, ", ", cl, indent, 0, quote_level)
            else
                show_call(io, head, func, func_args, indent, quote_level, true)
            end

        # normal function (i.e. "f(x,y)")
        else
            show_call(io, head, func, func_args, indent, quote_level, true)
        end

    # new expr
    elseif head === :new || head === :splatnew
        show_enclosed_list(io, "%$head(", args, ", ", ")", indent, 0, quote_level)

    # other call-like expressions ("A[1,2]", "T{X,Y}", "f.(X,Y)")
    elseif haskey(expr_calls, head) && nargs >= 1  # :ref/:curly/:calldecl/:(.)
        funcargslike = head === :(.) ? (args[2]::Expr).args : args[2:end]
        show_call(head === :ref ? IOContext(io, beginsym=>true) : io, head, args[1], funcargslike, indent, quote_level, head !== :curly)

    # comprehensions
    elseif head === :typed_comprehension && nargs == 2
        show_callee(io, head, args[1], indent, quote_level)
        print(io, '[')
        show_generator(IOContext(io, beginsym=>true), args[2], indent, quote_level)
        print(io, ']')

    elseif head === :comprehension && nargs == 1
        print(io, '[')
        show_generator(io, args[1], indent, quote_level)
        print(io, ']')

    elseif (head === :generator && nargs >= 2) || (head === :flatten && nargs == 1)
        print(io, '(')
        show_generator(io, ex, indent, quote_level)
        print(io, ')')

    elseif head === :filter && nargs >= 2
        for i = 2:nargs
            i > 2 && print(io, ", ")
            show_iteration_spec(io, args[i], indent, quote_level)
        end
        print(io, " if ")
        show_unquoted(io, args[1], indent, prec_pair, quote_level)

    # comparison (i.e. "x < y < z")
    elseif head === :comparison && nargs >= 3 && (nargs&1==1)
        comp_prec = minimum(operator_precedence, args[2:2:end]; init=typemax(Int))
        if comp_prec <= prec
            show_enclosed_list(io, '(', args, " ", ')', indent, comp_prec, quote_level)
        else
            show_list(io, args, " ", indent, comp_prec, quote_level)
        end

    # function calls need to transform the function from :call to :calldecl
    # so that operators are printed correctly
    elseif head === :function && nargs==2 && is_expr(args[1], :call)
        show_block(IOContext(io, beginsym=>false), head, Expr(:calldecl, (args[1]::Expr).args...), args[2], indent, quote_level)
        print(io, "end")

    elseif (head === :function || head === :macro) && nargs == 1
        print(io, head, ' ')
        show_unquoted(IOContext(io, beginsym=>false), args[1])
        print(io, " end")

    elseif head === :do && nargs == 2
        iob = IOContext(io, beginsym=>false)
        show_unquoted(iob, args[1], indent, -1, quote_level)
        print(io, " do")
        do_args = (((args[2]::Expr).args[1])::Expr).args
        if !isempty(do_args)
            print(io, ' ')
            show_list(iob, do_args, ", ", 0, 0, quote_level)
        end
        for stmt in (((args[2]::Expr).args[2])::Expr).args
            print(io, '\n', " "^(indent + indent_width))
            show_unquoted(iob, stmt, indent + indent_width, -1, quote_level)
        end
        print(io, '\n', " "^indent)
        print(io, "end")

    # block with argument
    elseif head in (:for,:while,:function,:macro,:if,:elseif,:let) && nargs==2
        if head === :function && is_expr(args[1], :...)
            # fix printing of "function (x...) x end"
            block_args = Expr(:tuple, args[1])
        else
            block_args = args[1]
        end
        if is_expr(args[2], :block)
            show_block(IOContext(io, beginsym=>false), head, block_args, args[2], indent, quote_level)
        else
            show_block(IOContext(io, beginsym=>false), head, block_args, Expr(:block, args[2]), indent, quote_level)
        end
        print(io, "end")

    elseif (head === :if || head === :elseif) && nargs == 3
        iob = IOContext(io, beginsym=>false)
        show_block(iob, head, args[1], args[2], indent, quote_level)
        arg3 = args[3]
        if isa(arg3, Expr) && arg3.head === :elseif
            show_unquoted(iob, arg3::Expr, indent, prec, quote_level)
        else
            show_block(iob, "else", arg3, indent, quote_level)
            print(io, "end")
        end

    elseif head === :module && nargs==3 && isa(args[1],Bool)
        show_block(IOContext(io, beginsym=>false), args[1] ? :module : :baremodule, args[2], args[3], indent, quote_level)
        print(io, "end")

    # type declaration
    elseif head === :struct && nargs==3
        show_block(IOContext(io, beginsym=>false), args[1] ? Symbol("mutable struct") : Symbol("struct"), args[2], args[3], indent, quote_level)
        print(io, "end")

    elseif head === :primitive && nargs == 2
        print(io, "primitive type ")
        show_list(io, args, ' ', indent, 0, quote_level)
        print(io, " end")

    elseif head === :abstract && nargs == 1
        print(io, "abstract type ")
        show_list(IOContext(io, beginsym=>false), args, ' ', indent, 0, quote_level)
        print(io, " end")

    # empty return (i.e. "function f() return end")
    elseif head === :return && nargs == 1 && args[1] === nothing
        print(io, head)

    # type annotation (i.e. "::Int")
    elseif head in uni_syms && nargs == 1
        # `::T where S` is `::(T where S)`, and `<:T->x` is `<:(T->x)`
        parens = (head === :(::) ? prec_decl : prec_power) <= prec
        parens && print(io, '(')
        print(io, head)
        show_list(io, args, "", indent, prec_decl, quote_level)
        parens && print(io, ')')

    # var-arg declaration or expansion
    # (i.e. "function f(L...) end" or "f(B...)")
    elseif head === :(...) && nargs == 1
        dotsprec = operator_precedence(:(:)) - 1
        parens = dotsprec <= prec
        parens && print(io, "(")
        if ends_in_quoted_operator(args[1])
            show_enclosed_list(io, '(', args, "", ')', indent, 0, quote_level)
        else
            show_unquoted(io, args[1], indent, dotsprec, quote_level)
        end
        print(io, "...")
        parens && print(io, ")")

    elseif (nargs == 0 && head in (:break, :continue))
        print(io, head)

    elseif (nargs == 1 && head in (:return, :const)) ||
                          head in (:local,  :global)
        print(io, head, ' ')
        # like a statement, the `:` in `return (:)` needs parentheses
        show_list(io, args, ", ", indent, 0, quote_level, head === :return)

    elseif head in (:export, :public)
        print(io, head, ' ')
        show_list(io, mapany(allow_macroname, args), ", ", indent)

    elseif head === :macrocall && nargs >= 2
        # handle some special syntaxes
        # `a b c`
        if is_core_macro(args[1], :var"@cmd")
            print(io, "`")
            escape_raw_string(io, args[3], '`')
            print(io, "`")
        # 11111111111111111111, 0xfffffffffffffffff, 1111...many digits...
        elseif is_core_macro(args[1], :var"@int128_str") ||
               is_core_macro(args[1], :var"@uint128_str") ||
               is_core_macro(args[1], :var"@big_str")
            print(io, args[3])
        # x"y" and x"y"z
        elseif isa(args[1], Symbol) && nargs >= 3 && isa(args[3], String) &&
               startswith(string(args[1]::Symbol), "@") &&
               endswith(string(args[1]::Symbol), "_str")
            s = string(args[1]::Symbol)
            print(io, s[2:prevind(s,end,4)], "\"")
            escape_raw_string(io, args[3])
            print(io, "\"")
            if nargs == 4
                print(io, args[4])
            end
        # general case
        else
            # first show the line number argument as a comment
            if isa(args[2], LineNumberNode) || is_expr(args[2], :line)
                a2 = args[2]
                a2 isa LineNumberNode ? print(io, a2, ' ') : print(io, a2::Expr, ' ')
            end
            # Use the functional syntax unless specifically designated with
            # prec=-1 and hide the line number argument from the argument list
            mname = allow_macroname(args[1])
            if prec >= 0
                show_call(io, :call, mname, args[3:end], indent, quote_level, false)
            else
                show_unquoted(io, mname, indent, 0, quote_level)
                nargs > 2 && print(io, ' ')
                show_spaced_list(io, args[3:end], indent, quote_level)
            end
        end

    elseif head === :macroname && nargs == 1
        arg1 = args[1]
        if arg1 isa Symbol
            show_sym(io, arg1, allow_macroname=true)
        elseif arg1 isa GlobalRef
            show_globalref(io, arg1, allow_macroname=true)
        elseif is_expr(arg1, :(.)) && length((arg1::Expr).args) == 2
            arg1 = arg1::Expr
            m = arg1.args[1]
            if m isa Symbol || m isa GlobalRef || is_expr(m, :(.), 2)
                show_unquoted(io, m)
            else
                print(io, "(")
                show_unquoted(io, m)
                print(io, ")")
            end
            print(io, '.')
            if is_expr(arg1.args[2], :quote)
                mname = (arg1.args[2]::Expr).args[1]
            else
                mname = (arg1.args[2]::QuoteNode).value
            end
            if mname isa Symbol
                show_sym(io, mname, allow_macroname=true)
            else
                show_unquoted(io, mname)
            end
        else
            show_unquoted(io, arg1)
        end

    elseif head === :line && 1 <= nargs <= 2
        show_linenumber(io, args...)

    elseif head === :try && 3 <= nargs <= 5
        iob = IOContext(io, beginsym=>false)
        show_block(iob, "try", args[1], indent, quote_level)
        if is_expr(args[3], :block)
            show_block(iob, "catch", args[2] === false ? Any[] : args[2], args[3]::Expr, indent, quote_level)
        end
        if nargs >= 5 && is_expr(args[5], :block)
            show_block(iob, "else", Any[], args[5]::Expr, indent, quote_level)
        end
        if nargs >= 4 && is_expr(args[4], :block)
            show_block(iob, "finally", Any[], args[4]::Expr, indent, quote_level)
        end
        print(io, "end")

    elseif head === :block
        # print as (...; ...; ...;) inside indexing expression
        if get(io, beginsym, false)
            print(io, '(')
            ind = indent + indent_width
            # A `;` with only comments before it would parse as a NamedTuple,
            # and a block needs at least one semicolon: `(x;)` `(;;)`
            seen_expr = printed_semi = false
            for (i, arg) in enumerate(ex.args)
                if i > 1
                    seen_expr && (print(io, ';'); printed_semi = true)
                    print(io, "\n", ' '^ind)
                end
                show_unquoted(io, arg, ind, -1, quote_level)
                seen_expr |= !(arg isa LineNumberNode)
            end
            print(io, printed_semi ? ")" : seen_expr ? ";)" : ";;)")
        else
            show_block(io, "begin", ex, indent, quote_level)
            print(io, "end")
        end

    elseif head === :quote && nargs == 1 && isa(args[1], Symbol)
        show_unquoted_quote_expr(IOContext(io, beginsym=>false), args[1]::Symbol, indent, quote_level+1)
    elseif head === :quote && !(get(io, :unquote_fallback, true)::Bool)
        if nargs == 1 && is_expr(args[1], :block)
            show_block(IOContext(io, beginsym=>false), "quote", args[1], indent, quote_level+1)
            print(io, "end")
        elseif nargs == 1
            print(io, ":(")
            show_unquoted(IOContext(io, beginsym=>false), args[1], indent+2, 0, quote_level+1)
            print(io, ")")
        else
            show_block(IOContext(io, beginsym=>false), "quote", Expr(:block, args...), indent, quote_level+1)
            print(io, "end")
        end

    elseif head === :gotoifnot && nargs == 2 && isa(args[2], Int)
        print(io, "unless ")
        show_unquoted(io, args[1], indent, 0, quote_level)
        print(io, " goto %")
        print(io, args[2]::Int)

    elseif head === :string && nargs == 1 && isa(args[1], AbstractString)
        show(io, args[1])

    elseif head === :null
        print(io, "nothing")

    elseif head === :string
        print(io, '"')
        for x in args
            if !isa(x,AbstractString)
                print(io, "\$(")
                if isa(x,Symbol) && !(x in quoted_syms)
                    show_sym(io, x)
                else
                    show_unquoted(io, x, 0, 0, quote_level)
                end
                print(io, ")")
            else
                escape_string(io, String(x)::String, "\"\$")
            end
        end
        print(io, '"')

    elseif (head === :& || head === :$) && nargs == 1
        if head === :$
            quote_level -= 1
        end
        if head === :$ && quote_level < 0 && get(io, :unquote_fallback, true)
            unhandled = true
        else
            print(io, head)
            a1 = args[1]
            parens = (isa(a1,Expr) && !in(a1.head, (:tuple, :$, :vect, :braces))) ||
                     (isa(a1,Symbol) && isoperator(a1)) || (isa(a1,Real) && signbit(a1))
            parens && print(io, "(")
            show_unquoted(io, a1, 0, 0, quote_level)
            parens && print(io, ")")
        end

    # `where` syntax
    elseif head === :where && nargs > 1
        parens = 1 <= prec
        parens && print(io, "(")
        show_unquoted(io, args[1], indent, operator_precedence(:(::)), quote_level)
        print(io, " where ")
        if nargs == 2
            # without braces, this is parsed as a comparison
            show_unquoted(io, args[2], indent, prec_control_flow, quote_level)
        else
            print(io, "{")
            show_list(io, args[2:end], ", ", indent, 0, quote_level)
            print(io, "}")
        end
        parens && print(io, ")")

    elseif (head === :import || head === :using) &&
           ((nargs == 1 && (valid_import_path(args[1]) ||
                           (is_expr(args[1], :(:)) &&
                            length((args[1]::Expr).args) > 1 &&
                            all(valid_import_path, (args[1]::Expr).args)))) ||
             all(valid_import_path, args))
        print(io, head)
        print(io, ' ')
        first = true
        for a in args
            if !first
                print(io, ", ")
            end
            first = false
            show_import_path(io, a, quote_level)
        end
    elseif head === :as && nargs == 2 && valid_import_path(args[1], false)
        show_import_path(io, args[1], quote_level)
        print(io, " as ")
        show_unquoted(io, args[2], indent, 0, quote_level)
    elseif head === :meta && nargs >= 2 && args[1] === :push_loc
        print(io, "# meta: location ", join(args[2:end], " "))
    elseif head === :meta && nargs == 1 && args[1] === :pop_loc
        print(io, "# meta: pop location")
    elseif head === :meta && nargs == 2 && args[1] === :pop_loc
        print(io, "# meta: pop locations ($(args[2]::Int))")
    # print anything else as "Expr(head, args...)"
    elseif head === :toplevel
        # Reset SOURCE_SLOTNAMES. Raw SlotNumbers are not valid in Expr(:toplevel), but
        # we want to show bad ASTs reasonably to make errors understandable.
        lambda_io = IOContext(io, :SOURCE_SLOTNAMES => false)
        show_unquoted_expr_fallback(lambda_io, ex)
    else
        unhandled = true
    end
    if unhandled
        show_unquoted_expr_fallback(io, ex)
    end
    nothing
end

demangle_function_name(name::Symbol) = Symbol(demangle_function_name(string(name)))
function demangle_function_name(name::AbstractString)
    demangle = split(name, '#')
    # kw sorters and impl methods use the name scheme `f#...`
    if length(demangle) >= 2 && demangle[1] != ""
        return demangle[1]
    end
    return name
end

# Move the `where`s of a called type to the end of its signature: return
# `Tuple{Type{Foo{T}}, Any} where T` for the equal `Tuple{Type{Foo{T}} where T, Any}`, which is
# the signature of a default constructor, so that it is shown as `Foo{T}(::Any) where T`.
# Any other signature is returned as is. That includes one with `where`s of its own, whose
# names could be the same.
function move_constructor_wheres(@nospecialize(sig))
    if isa(sig, DataType) && !isempty(sig.parameters)
        ft = sig.parameters[1]
        uwft = unwrap_unionall(ft)
        if isa(ft, UnionAll) && isType(uwft) && !isa(type_parameter(uwft), TypeVar)
            return rewrap_unionall(Tuple{uwft, sig.parameters[2:end]...}, ft)
        end
    end
    return sig
end

# show the called object in a signature, given its type `ft`
# `io` should contain the UnionAll env of the signature
function show_signature_function(io::IO, @nospecialize(ft), demangle=false, fargname="", html=false, qualified=false)
    uw = unwrap_unionall(ft)
    if ft <: Function && isa(uw, DataType) && isempty(uw.parameters) && _isself(uw)
        uwmod = parentmodule(uw)
        if qualified && !isexported(uwmod, uw.name.singletonname) && uwmod !== Main
            print_within_stacktrace(io, uwmod, '.', bold=true)
        end
        s = sprint(show_sym, (demangle ? demangle_function_name : identity)(uw.name.singletonname), context=io)
        print_within_stacktrace(io, html ? htmlescape(s) : s, bold=true)
    elseif ft <: Function && isa(uw, DataType) && was_global_function(uw.name)
        s = sprint(show_global_name, uw.name, true, context=io)
        print_within_stacktrace(io, html ? htmlescape(s) : s, bold=true)
    elseif isType(ft) && (f = type_parameter(ft); !isa(f, TypeVar))
        uwf = unwrap_unionall(f)
        parens = isa(f, UnionAll) && !(isa(uwf, DataType) && f === uwf.name.wrapper)
        parens && print(io, "(")
        print_within_stacktrace(io, html ? htmlescape(sprint(print, f, context=io)) : f, bold=true)
        parens && print(io, ")")
    else
        if html
            print(io, "(", htmlescape(fargname), "::<b>", htmlescape(sprint(print, ft, context=io)), "</b>)")
        else
            print_within_stacktrace(io, "($fargname::", ft, ")", bold=true)
        end
    end
    nothing
end

function print_within_stacktrace(io, s...; color=:normal, bold=false)
    if get(io, :backtrace, false)::Bool
        printstyled(io, s...; color, bold)
    else
        print(io, s...)
    end
end

function show_tuple_as_call(out::IO, name::Symbol, sig::Type;
                            demangle=false, kwargs=nothing, argnames=nothing,
                            qualified=false, hasfirst=true)
    # print a method signature tuple for a lambda definition
    hasfirst && (sig = move_constructor_wheres(sig))
    if sig === Tuple
        print(out, demangle ? demangle_function_name(name) : name, "(...)")
        return
    end
    tv, sig = unwrap_wheres(sig)
    buf = IOBuffer()
    io = IOContext(buf, out)
    env_io = io
    for var in tv
        env_io = IOContext(env_io, :unionall_env => var)
    end
    n = 1
    sig = (sig::DataType).parameters
    if hasfirst
        show_signature_function(env_io, sig[1], demangle, "", false, qualified)
        n += 1
    end
    first = true
    print_within_stacktrace(io, "(", bold=true)
    show_argnames = argnames !== nothing && length(argnames) == length(sig)
    for i = n:length(sig)  # fixme (iter): `eachindex` with offset?
        first || print(io, ", ")
        first = false
        if show_argnames
            print_within_stacktrace(io, argnames[i]; color=:light_black)
        end
        print(io, "::")
        print_type_bicolor(env_io, sig[i]; use_color = get(io, :backtrace, false)::Bool)
    end
    if kwargs !== nothing
        print(io, "; ")
        first = true
        for (k, t) in kwargs
            first || print(io, ", ")
            first = false
            print_within_stacktrace(io, k; color=:light_black)
            if t == pairs(NamedTuple)
                # omit type annotation for splat keyword argument
                print(io, "...")
            else
                print(io, "::")
                print_type_bicolor(io, t; use_color = get(io, :backtrace, false)::Bool)
            end
        end
    end
    print_within_stacktrace(io, ")", bold=true)
    show_method_params(io, tv)
    str = takestring!(buf)
    str = type_limited_string_from_context(out, str)
    print(out, str)
    nothing
end

# If `:stacktrace_types_limited` is set in `out`, abbreviate the types in the signature `str` when
# it is longer than `:type_limit_size`, which is `(lines, characters)`, whichever is more
function type_limited_string_from_context(out::IO, str::String)
    typelimitflag = get(out, :stacktrace_types_limited, nothing)
    if typelimitflag isa RefValue{Bool}
        sz = get(out, :displaysize, Base.displaysize_(out))::Tuple{Int, Int}
        lines, chars = get(out, :type_limit_size, (1, 120))::Tuple{Int, Int}
        str_lim = type_depth_limit(str, max(lines * sz[2], chars))
        if sizeof(str_lim) < sizeof(str)
            typelimitflag[] = true
        end
        str = str_lim
    end
    return str
end

# limit nesting depth of `{ }` until string textwidth is less than `n`
function type_depth_limit(str::String, n::Int; maxdepth = nothing)
    depth = 0
    width_at = Int[]                       # total textwidth at each nesting depth
    depths = zeros(Int16, lastindex(str))  # depth at each character index
    levelcount = Int[]                     # number of nodes at each level
    strwid = 0
    st_0, st_backslash, st_squote, st_dquote = 0,1,2,4
    state = Ref(st_0)
    stateis(s) = (state[] & s) != 0
    quoted() = stateis(st_squote) || stateis(st_dquote)
    enter(s) = (state[] |= s)
    leave(s) = (state[] &= ~s)
    for (i, c) in ANSIIterator(str)
        if c isa ANSIDelimiter
            depths[i] = depth
            continue
        end

        if c == '\\' && quoted()
            enter(st_backslash)
        elseif c == '\''
            if stateis(st_backslash) || stateis(st_dquote)
            elseif stateis(st_squote)
                leave(st_squote)
            else
                enter(st_squote)
            end
        elseif c == '"'
            if stateis(st_backslash) || stateis(st_squote)
            elseif stateis(st_dquote)
                leave(st_dquote)
            else
                enter(st_dquote)
            end
        end
        if c == '}' && !quoted()
            depth -= 1
        end

        wid = textwidth(c)
        strwid += wid
        if depth > 0
            width_at[depth] += wid
        end
        depths[i] = depth

        if c == '{' && !quoted()
            depth += 1
            if depth > length(width_at)
                push!(width_at, 0)
                push!(levelcount, 0)
            end
            levelcount[depth] += 1
        end
        if c != '\\' && stateis(st_backslash)
            leave(st_backslash)
        end
    end
    if maxdepth === nothing
        limit_at = length(width_at) + 1
        while strwid > n
            limit_at -= 1
            limit_at <= 1 && break
            # add levelcount[] to include space taken by `…`
            strwid = strwid - width_at[limit_at] + levelcount[limit_at]
            if limit_at < length(width_at)
                # take away the `…` from the previous considered level
                strwid -= levelcount[limit_at+1]
            end
        end
    else
        limit_at = maxdepth
    end
    output = IOBuffer()
    prev = 0
    for (i, c) in ANSIIterator(str)
        di = depths[i]
        if di < limit_at
            if c isa ANSIDelimiter
                write(output, c.del)
            else
                write(output, c)
            end
        end
        if di > prev && di == limit_at
            write(output, "…")
        end
        prev = di
    end
    return unsafe_takestring!(output)
end

function print_type_bicolor(io, type; kwargs...)
    str = sprint(show, type, context=io)
    print_type_bicolor(io, str; kwargs...)
end

function print_type_bicolor(io, str::String; color=:normal, inner_color=:light_black, use_color::Bool=true)
    i = findfirst('{', str)
    if !use_color # fix #41928
        print(io, str)
    elseif i === nothing
        printstyled(io, str; color=color)
    else
        printstyled(io, str[1:prevind(str,i)]; color=color)
        if endswith(str, "...")
            printstyled(io, str[i:prevind(str,end,3)]; color=inner_color)
            printstyled(io, "..."; color=color)
        else
            printstyled(io, str[i:end]; color=inner_color)
        end
    end
end

# A type application deferred while a typegroup is defined. This can be a TypeVar
# bound, so it is printed without `show_default`, which would otherwise be inferred
# along with every `show` of a TypeVar's bounds.
function show(io::IO, x::Core.TypeApp)
    show(io, Core.TypeApp)
    print(io, "(")
    show(io, x.head)
    print(io, ", ")
    show(io, x.param)
    print(io, ")")
end

function show(io::IO, tv::TypeVar)
    # If we are in the `unionall_env`, the type-variable is bound
    # and the type constraints are already printed.
    # We don't need to print it again.
    # Otherwise, the lower bound should be printed if it is not `Bottom`
    # and the upper bound should be printed if it is not `Any`.
    in_env = (:unionall_env => tv) in io
    function show_bound(io::IO, @nospecialize(b)) # b::Union{Core.AnyType,TypeVar,Core.TypeApp}
        parens = isa(b,UnionAll) && !print_without_params(b)
        parens && print(io, "(")
        # a TypeApp bound is deferred while a typegroup is defined
        b isa Union{TypeVar,Core.TypeApp} ? show(io, b) : show(io, b::Core.AnyType)
        parens && print(io, ")")
        nothing
    end
    lb, ub = tv.lb, tv.ub
    if !in_env && lb !== Bottom
        if ub === Any
            show_unquoted(io, tv.name)
            print(io, ">:")
            show_bound(io, lb)
        else
            show_bound(io, lb)
            print(io, "<:")
            show_unquoted(io, tv.name)
        end
    else
        show_unquoted(io, tv.name)
    end
    if !in_env && ub !== Any
        print(io, "<:")
        show_bound(io, ub)
    end
    nothing
end

function show(io::IO, vm::Core.TypeofVararg)
    print(io, "Vararg")
    if isdefined(vm, :T)
        print(io, "{")
        show_typeparam(io, vm.T)
        if isdefined(vm, :N)
            print(io, ", ")
            show(io, vm.N)
        end
        print(io, "}")
    end
end

Compiler.load_irshow!()

function show(io::IO, src::CodeInfo; debuginfo::Symbol=:source)
    # Fix slot names and types in function body
    print(io, "CodeInfo(")
    lambda_io::IOContext = io
    if src.slotnames !== nothing
        lambda_io = IOContext(lambda_io, :SOURCE_SLOTNAMES => sourceinfo_slotnames(src))
    end
    println(io)
    # nearly every call in un-optimized code is dynamic, so labeling them would only be noise
    label_dynamic_calls = IRShow.is_optimized(src)
    # TODO: static parameter values?
    # only accepts :source or :none, we can't have a fallback for default since
    # that would break code_typed(, debuginfo=:source) iff IRShow.default_debuginfo[] = :none
    IRShow.show_ir(lambda_io, src, IRShow.IRShowConfig(IRShow.__debuginfo[debuginfo](src); label_dynamic_calls))
    print(io, ")")
end

show_unquoted(io::IO, val::Argument, indent::Int, prec::Int) = show_unquoted(io, Core.SlotNumber(val.n), indent, prec)

show_unquoted(io::IO, stmt::PhiNode, indent::Int, ::Int) = show_unquoted_phinode(io, stmt, indent, "%")
function show_unquoted_phinode(io::IO, stmt::PhiNode, indent::Int, prefix::String)
    args = String[let
        e = stmt.edges[i]
        v = !isassigned(stmt.values, i) ? "#undef" :
            sprint(; context=io) do io′
                show_unquoted(io′, stmt.values[i], indent)
            end
        "$prefix$e => $v"
        end for i in 1:length(stmt.edges)
    ]
    print(io, "φ ", '(')
    join(io, args, ", ")
    print(io, ')')
end

function show_unquoted(io::IO, stmt::PhiCNode, indent::Int, ::Int)
    print(io, "φᶜ (")
    first = true
    for v in stmt.values
        first ? (first = false) : print(io, ", ")
        show_unquoted(io, v, indent)
    end
    print(io, ")")
end

function show_unquoted(io::IO, stmt::PiNode, indent::Int, ::Int)
    print(io, "π (")
    show_unquoted(io, stmt.val, indent)
    print(io, ", ")
    printstyled(io, stmt.typ, color=:cyan)
    print(io, ")")
end

function show_unquoted(io::IO, stmt::UpsilonNode, indent::Int, ::Int)
    print(io, "ϒ (")
    isdefined(stmt, :val) ?
        show_unquoted(io, stmt.val, indent) :
        print(io, "#undef")
    print(io, ")")
end

function show_unquoted(io::IO, stmt::ReturnNode, indent::Int, ::Int)
    if !isdefined(stmt, :val)
        print(io, "unreachable")
    else
        print(io, "return ")
        show_unquoted(io, stmt.val, indent)
    end
end

show_unquoted(io::IO, stmt::GotoIfNot, indent::Int, ::Int) = show_unquoted_gotoifnot(io, stmt, indent, "%")
function show_unquoted_gotoifnot(io::IO, stmt::GotoIfNot, indent::Int, prefix::String)
    print(io, "goto ", prefix, stmt.dest, " if not ")
    show_unquoted(io, stmt.cond, indent)
end

function dump(io::IOContext, x::SimpleVector, n::Int, indent)
    if isempty(x)
        print(io, "empty SimpleVector")
        return
    end
    print(io, "SimpleVector")
    if n > 0
        for i in eachindex(x)
            println(io)
            print(io, indent, "  ", i, ": ")
            if isassigned(x,i)
                dump(io, x[i], n - 1, string(indent, "  "))
            else
                print(io, undef_ref_str)
            end
        end
    end
    nothing
end

function dump(io::IOContext, @nospecialize(x), n::Int, indent)
    if x === Union{}
        show(io, x)
        return
    end
    T = typeof(x)
    if isa(x, Function)
        print(io, x, " (function of type ", T, ")")
    else
        print(io, T)
    end
    nf = nfields(x)
    if nf > 0
        if n > 0 && !show_circular(io, x)
            recur_io = IOContext(io, Pair{Symbol,Any}(:SHOWN_SET, x))
            for field in 1:nf
                println(io)
                fname = string(fieldname(T, field))
                print(io, indent, "  ", fname, ": ")
                if isdefined(x,field)
                    dump(recur_io, getfield(x, field), n - 1, string(indent, "  "))
                else
                    print(io, undef_ref_str)
                end
            end
        end
    elseif !isa(x, Function)
        print(io, " ")
        show(io, x)
    end
    nothing
end

dump(io::IOContext, x::Module, n::Int, indent) = print(io, "Module ", x)
dump(io::IOContext, x::String, n::Int, indent) = (print(io, "String "); show(io, x))
dump(io::IOContext, x::Symbol, n::Int, indent) = print(io, typeof(x), " ", x)
dump(io::IOContext, x::Union,  n::Int, indent) = print(io, x)
dump(io::IOContext, x::Ptr,    n::Int, indent) = print(io, x)

function dump_elts(io::IOContext, x::Array, n::Int, indent, i0, i1)
    for i in i0:i1
        print(io, indent, "  ", i, ": ")
        if !isassigned(x,i)
            print(io, undef_ref_str)
        else
            dump(io, x[i], n - 1, string(indent, "  "))
        end
        i < i1 && println(io)
    end
end

function dump(io::IOContext, x::Array, n::Int, indent)
    print(io, "Array{", eltype(x), "}(", size(x), ")")
    if eltype(x) <: Number
        print(io, " ")
        show(io, x)
    else
        if n > 0 && !isempty(x) && !show_circular(io, x)
            println(io)
            recur_io = IOContext(io, :SHOWN_SET => x)
            lx = length(x)
            if get(io, :limit, false)::Bool
                dump_elts(recur_io, x, n, indent, 1, (lx <= 10 ? lx : 5))
                if lx > 10
                    println(io)
                    println(io, indent, "  ...")
                    dump_elts(recur_io, x, n, indent, lx - 4, lx)
                end
            else
                dump_elts(recur_io, x, n, indent, 1, lx)
            end
        end
    end
    nothing
end

# Types
function dump(io::IOContext, x::DataType, n::Int, indent)
    # For some reason, tuples are structs
    is_struct = isstructtype(x) && !(x <: Tuple)
    is_mut = is_struct && ismutabletype(x)
    is_mut && print(io, "mutable ")
    is_struct && print(io, "struct ")
    isprimitivetype(x) && print(io, "primitive type ")
    isabstracttype(x) && print(io, "abstract type ")
    print(io, x)
    if x !== Any
        print(io, " <: ", supertype(x))
    end
    if n > 0 && !(x <: Tuple) && !isabstracttype(x)
        tvar_io::IOContext = io
        for tparam in x.parameters
            # approximately recapture the list of tvar parameterization
            # that may be used by the internal fields
            if isa(tparam, TypeVar)
                tvar_io = IOContext(tvar_io, :unionall_env => tparam)
            end
        end
        if x.name === _NAMEDTUPLE_NAME && !(x.parameters[1] isa Tuple)
            # named tuple type with unknown field names
            return
        end
        fields = fieldnames(x)
        fieldtypes = datatype_fieldtypes(x)
        for idx in eachindex(fields)
            println(io)
            print(io, indent, "  ")
            is_mut && isconst(x, idx) && print(io, "const ")
            print(io, fields[idx])
            if isassigned(fieldtypes, idx)
                print(io, "::")
                print(tvar_io, fieldtypes[idx])
            end
        end
    end
    nothing
end

const DUMP_DEFAULT_MAXDEPTH = 8

function dump(io::IO, @nospecialize(x); maxdepth=DUMP_DEFAULT_MAXDEPTH)
    dump(IOContext(io), x, maxdepth, "")
    println(io)
end

"""
    dump(x; maxdepth=$DUMP_DEFAULT_MAXDEPTH)

Show every part of the representation of a value.
The depth of the output is truncated at `maxdepth`.

# Examples
```jldoctest
julia> struct MyStruct
           x
           y
       end

julia> x = MyStruct(1, (2,3));

julia> dump(x)
MyStruct
  x: Int64 1
  y: Tuple{Int64, Int64}
    1: Int64 2
    2: Int64 3

julia> dump(x; maxdepth = 1)
MyStruct
  x: Int64 1
  y: Tuple{Int64, Int64}
```
"""
function dump(arg; maxdepth=DUMP_DEFAULT_MAXDEPTH)
    # this is typically used interactively, so default to being in Main (or current active module)
    mod = get(stdout, :module, active_module())
    dump(IOContext(stdout::IO, :limit => true, :module => mod), arg; maxdepth=maxdepth)
end

nocolor(io::IO) = IOContext(io, :color => false)
alignment_from_show(io::IO, x::Any) = textwidth(alignment_text(io, x))

# The text to measure for the alignment of `x`: the output of 2-arg show, or in the display of a
# matrix (with the `io` of `_print_matrix`) what is printed for an element `x`.
function alignment_text(io::IO, @nospecialize(x))
    element = get(io, :matrix_element, nothing)::Union{Nothing,Pair{Any,String}}
    element !== nothing && element.first === x && return element.second
    io = nocolor(io)
    haskey(io, :multiline_elements) && return matrix_element_text(io, x)
    return sprint(show, x, context=io, sizehint=0)
end

"""
`alignment(io, X)` returns a tuple (left,right) showing how many characters are
needed on either side of an alignment feature such as a decimal point.

# Examples
```jldoctest
julia> Base.alignment(stdout, 42)
(2, 0)

julia> Base.alignment(stdout, 4.23)
(1, 3)

julia> Base.alignment(stdout, 1 + 10im)
(3, 5)
```
"""
alignment(io::IO, x::Any) = (0, alignment_from_show(io, x))
alignment(io::IO, x::Number) = (alignment_from_show(io, x), 0)
alignment(io::IO, x::Integer) = (alignment_from_show(io, x), 0)

function _alignment_at(s, right, width=textwidth)
    newline = findfirst('\n', s)
    if right === nothing || (newline !== nothing && newline != lastindex(s))
        return (width(s), 0)
    end
    stop = newline === nothing ? lastindex(s) : prevind(s, newline)
    return (width(SubString(s, 1, prevind(s, right))), width(SubString(s, right, stop)))
end

function alignment(io::IO, x::Real)
    s = alignment_text(io, x)
    for (idx, char) in pairs(s)
        if char in ('.', 'e', 'E') || (char in ('f', 'F') && idx > 1 &&
                Unicode.category_code(s[prevind(s, idx)]) == Unicode.UTF8PROC_CATEGORY_ND)
            return _alignment_at(s, idx)
        end
    end
    return (textwidth(s), 0)
end

function alignment(io::IO, x::Complex)
    s = alignment_text(io, x)
    for idx in Iterators.reverse(eachindex(s))
        if s[idx] in ('+', '-') && idx > 1 && s[prevind(s, idx)] ∉ ('e', 'f')
            return _alignment_at(s, idx + 1)
        end
    end
    return (textwidth(s), 0)
end

function alignment(io::IO, x::Rational)
    s = alignment_text(io, x)
    sep = findfirst("//", s)
    return _alignment_at(s, sep === nothing ? nothing : last(sep))
end

function alignment(io::IO, x::Pair)
    fullwidth = alignment_from_show(io, x)
    if !isdelimited(io, x) # i.e. use "=>" for display
        ctx = IOContext(io, :typeinfo => gettypeinfos(io, x)[1])
        s = sprint(show, x.first, context=nocolor(ctx), sizehint=0) # as in show(io, x)
        # The padding goes before the first line, so it can't align a "=>" on a later line
        if !occursin('\n', s)
            left = textwidth(s)
            left += 2 * !isdelimited(ctx, x.first) # for parens around p.first
            left += !(get(io, :compact, false)::Bool) # spaces are added around "=>"
            return (left+1, fullwidth-left-1) # +1 for the "=" part of "=>"
        end
    end
    return (0, fullwidth) # as for x::Any
end

const undef_ref_str = "#undef"

show(io::IO, ::UndefInitializer) = print(io, "UndefInitializer()")

"""
    summary(io::IO, x)
    str = summary(x)

Print to a stream `io`, or return a string `str`, giving a brief description of
a value. By default returns `string(typeof(x))`, e.g. [`Int64`](@ref).

For arrays, returns a string of size and type info,
e.g. `10-element Vector{Int64}` or `9×4×5 Array{Float64, 3}`.

# Examples
```jldoctest
julia> summary(1)
"Int64"

julia> summary(zeros(2))
"2-element Vector{Float64}"
```
"""
summary(io::IO, x) = print(io, typeof(x))
function summary(x)
    io = IOBuffer()
    summary(io, x)
    takestring!(io)
end

## `summary` for AbstractArrays
# sizes such as 0-dimensional, 4-dimensional, 2x3
dims2string(d) = isempty(d) ? "0-dimensional" :
                 length(d) == 1 ? "$(d[1])-element" :
                 join(map(string,d), '×')

inds2string(inds) = join(map(_indsstring,inds), '×')
_indsstring(i) = string(i)
_indsstring(i::Union{IdentityUnitRange, Slice}) = string(i.indices)

# anything array-like gets summarized e.g. 10-element Array{Int64,1}
summary(io::IO, a::AbstractArray) = array_summary(io, a, axes(a))
function array_summary(io::IO, a, inds::Tuple{Vararg{OneTo}})
    print(io, dims2string(length.(inds)), " ")
    showarg(io, a, true)
end
function array_summary(io::IO, a, inds)
    print(io, dims2string(length.(inds)), " ")
    showarg(io, a, true)
    print(io, " with indices ", inds2string(inds))
end

## `summary` for GenericMemoryRef
function summary(io::IO, mref::GenericMemoryRef)
    offset = Core.memoryrefoffset(mref)
    len_after_offset = length(mref.mem) - offset + 1
    print(io, len_after_offset, "-element ")
    showarg(io, mref, true)
end

## `summary` for Function
summary(io::IO, f::Function) = show(io, MIME"text/plain"(), f)

"""
    Base.showarg(io::IO, x, toplevel)

Show the quasi-type of `x` where quasi-type is the type of `x` or an expression (possibly
containing quasi-types) that would generate an object of the same type as `x`. The shorter
of these two options is typically used.

This function is used by `summary` to display type information in terms of sequences of
function calls on objects.

Show a leading `::` if `toplevel` is `false` and showing a type. `toplevel` is `true` if
this is the direct call from `summary` and `false` for nested (recursive) calls.

The fallback definition is to print `x` as "::\\\$(typeof(x))" or "\\\$(typeof(x))",
representing argument `x` in terms of its type. However, you can specialize
this function for specific types to customize printing. This customization is useful for
types that have simple, public constructors and verbose and/or internal types and type
parameters such as `reinterpret`ed arrays or `SubArray`s.

# Examples

A SubArray created as `view(a, :, 3, 2:5)`, where `a` is a
3-dimensional Float64 array, has type

    SubArray{Float64, 2, Array{Float64, 3}, Tuple{Colon, Int64, UnitRange{Int64}}, false}

The default `show` printing would display this full type.
However, the summary for SubArrays actually prints as

    2×4 view(::Array{Float64, 3}, :, 3, 2:5) with eltype Float64

because of a definition similar to

    function Base.showarg(io::IO, v::SubArray, toplevel)
        print(io, "view(")
        showarg(io, parent(v), false)
        print(io, ", ", join(v.indices, ", "))
        print(io, ')')
        toplevel && print(io, " with eltype ", eltype(v))
    end

Note that we're calling `showarg` recursively for the parent array
type, indicating that any recursed calls are not at the top level.
Printing the parent as `::Array{Float64,3}` is the fallback (non-toplevel)
behavior, because no specialized method for `Array` has been defined.
"""
function showarg(io::IO, @nospecialize(x), toplevel)
    toplevel || print(io, "::")
    print(io, typeof(x))
end
function showarg(io::IO, T::Type, toplevel)
    toplevel || print(io, "::")
    print(io, "Type{", T, "}")
end
# This method resolves an ambiguity for packages that specialize on eltype
function showarg(io::IO, a::Array{Union{}}, toplevel)
    toplevel || print(io, "::")
    print(io, typeof(a))
end

# Container specializations
function showarg(io::IO, v::SubArray, toplevel)
    print(io, "view(")
    showarg(io, parent(v), false)
    showindices(io, v.indices...)
    print(io, ')')
    toplevel && print(io, " with eltype ", eltype(v))
    return nothing
end
showindices(io, ::Slice, inds...) =
    (print(io, ", :"); showindices(io, inds...))
showindices(io, ind1, inds...) =
    (print(io, ", ", ind1); showindices(io, inds...))
showindices(io) = nothing

function showarg(io::IO, r::ReshapedArray, toplevel)
    print(io, "reshape(")
    showarg(io, parent(r), false)
    if !isempty(r.dims)
        print(io, ", ", join(r.dims, ", "))
    end
    print(io, ')')
    toplevel && print(io, " with eltype ", eltype(r))
    return nothing
end

function showarg(io::IO, r::NonReshapedReinterpretArray{T}, toplevel) where {T}
    print(io, "reinterpret(", T, ", ")
    showarg(io, parent(r), false)
    print(io, ')')
end

function showarg(io::IO, r::ReshapedReinterpretArray{T}, toplevel) where {T}
    print(io, "reinterpret(reshape, ", T, ", ")
    showarg(io, parent(r), false)
    print(io, ')')
    toplevel && print(io, " with eltype ", eltype(r))
    return nothing
end

# printing iterators from Base.Iterators

function show(io::IO, e::Iterators.Enumerate)
    print(io, "enumerate(")
    show(io, e.itr)
    print(io, ')')
end
show(io::IO, z::Iterators.Zip) = show_delim_array(io, z.is, "zip(", ',', ')', false)

# pretty printing for Iterators.Pairs
function Base.showarg(io::IO, r::Iterators.Pairs{<:Integer, <:Any, <:Any, T}, toplevel) where T<:AbstractArray
    print(io, "pairs(IndexLinear(), ::", T, ")")
end

function Base.showarg(io::IO, r::Iterators.Pairs{Symbol, <:Any, Nothing, T}, toplevel) where {T <: NamedTuple}
    print(io, "pairs(::NamedTuple)")
end

function Base.showarg(io::IO, r::Iterators.Pairs{<:Any, <:Any, I, D}, toplevel) where {D, I}
    print(io, "Iterators.Pairs(::", D, ", ::", I, ")")
end

# printing BitArrays

# (following functions not exported - mainly intended for debug)

function print_bit_chunk(io::IO, c::UInt64, l::Integer = 64)
    for s = 0:l-1
        d = (c >>> s) & 1
        print(io, "01"[d + 1])
        if (s + 1) & 7 == 0
            print(io, " ")
        end
    end
end

print_bit_chunk(c::UInt64, l::Integer) = print_bit_chunk(stdout, c, l)
print_bit_chunk(c::UInt64) = print_bit_chunk(stdout, c)

function bitshow(io::IO, B::BitArray)
    isempty(B) && return
    Bc = B.chunks
    for i = 1:length(Bc)-1
        print_bit_chunk(io, Bc[i])
        print(io, ": ")
    end
    l = _mod64(length(B)-1) + 1
    print_bit_chunk(io, Bc[end], l)
end

bitstring(B::BitArray) = sprint(bitshow, B)

# printing OpaqueClosure
function show(io::IO, oc::Core.OpaqueClosure)
    A, R = typeof(oc).parameters
    show_tuple_as_call(io, Symbol(""), A; hasfirst=false)
    print(io, "->◌")
    print(io, "::", R)
end

function show(io::IO, ::MIME"text/plain", oc::Core.OpaqueClosure{A, R}) where {A, R}
    show(io, oc)
end

# printing bindings and partitions
function print_partition(io::IO, partition::Core.BindingPartition)
    print(io, partition.min_world)
    print(io, ":")
    max_world = @atomic partition.max_world
    if max_world == typemax(UInt)
        print(io, '∞')
    else
        print(io, max_world)
    end
    if (partition.kind & PARTITION_MASK_FLAG) != 0
        flags = String[]
        (partition.kind & PARTITION_FLAG_EXPORTED)            != 0 && push!(flags, "exported")
        (partition.kind & PARTITION_FLAG_IMPLICITLY_EXPORTED) != 0 && push!(flags, "re-exported")
        (partition.kind & PARTITION_FLAG_DEPRECATED)          != 0 && push!(flags, "deprecated")
        (partition.kind & PARTITION_FLAG_DEPWARN)             != 0 && push!(flags, "depwarn")
        (partition.kind & PARTITION_FLAG_IMPLICITLY_DEPRECATED) != 0 && push!(flags, "implicitly-deprecated")
        print(io, " [", join(flags, ","), "]")
    end
    print(io, " - ")
    kind = binding_kind(partition)
    if kind == PARTITION_KIND_BACKDATED_CONST
        print(io, "backdated constant binding")
    elseif kind == PARTITION_KIND_CONST
        print(io, "constant binding")
    elseif kind == PARTITION_KIND_CONST_IMPORT
        print(io, "constant binding (declared with `import`)")
    elseif kind == PARTITION_KIND_UNDEF_CONST
        print(io, "undefined const binding")
    elseif kind == PARTITION_KIND_GUARD
        print(io, "undefined binding - guard entry")
    elseif kind == PARTITION_KIND_FAILED
        print(io, "ambiguous binding - guard entry")
    elseif is_some_cyclic_imported(kind)
        print(io, "undefined binding - explicit ", kind == PARTITION_KIND_CYCLIC_IMPORTED ? "`import`" : "`using`", " from ")
        print(io, partition_restriction(partition).globalref)
        print(io, ", which forms a cycle")
    elseif kind == PARTITION_KIND_DECLARED
        print(io, "weak global binding declared using `global` (implicit type Any)")
    elseif kind == PARTITION_KIND_IMPLICIT_GLOBAL
        print(io, "implicit `using` resolved to global ")
        print(io, partition_restriction(partition).globalref)
    elseif kind == PARTITION_KIND_IMPLICIT_CONST
        print(io, "implicit `using` resolved to constant")
    elseif kind == PARTITION_KIND_EXPLICIT
        print(io, "explicit `using` from ")
        print(io, partition_restriction(partition).globalref)
    elseif kind == PARTITION_KIND_IMPORTED
        print(io, "explicit `import` from ")
        print(io, partition_restriction(partition).globalref)
    else
        @assert kind == PARTITION_KIND_GLOBAL "unexpected partition kind"
        print(io, "global variable with type ")
        print(io, partition_restriction(partition))
    end
end

function show(io::IO, partition::Core.BindingPartition)
    print(io, "BindingPartition(for ", partition_owner(partition).globalref, ": ")
    print_partition(io, partition)
    print(io, ")")
end

function show(io::IO, ::MIME"text/plain", partition::Core.BindingPartition)
    print(io, "BindingPartition ")
    print(io, "for ", partition_owner(partition).globalref, "\n   ")
    print_partition(io, partition)
end

function show(io::IO, ::MIME"text/plain", bnd::Core.Binding)
    print(io, "Binding ")
    print(io, bnd.globalref)
    if !isdefined(bnd, :partitions)
        print(io, " - No partitions")
    else
        partition = @atomic bnd.partitions
        while true
            println(io)
            print(io, "   ")
            print_partition(io, partition)
            next = @atomic partition.next
            # The last partition's `next` is a backreference to the owning Binding.
            next isa Core.BindingPartition || break
            partition = next
        end
    end
end

# Special pretty printing for EvalInto/IncludeInto
function show(io::IO, ii::IncludeInto)
    if isdefinedglobal(ii.m, :include) && getglobal(ii.m, :include) === ii
        print(io, ii.m)
        print(io, ".include")
    else
        show_default(io, ii)
    end
end

function show(io::IO, ei::Core.EvalInto)
    if isdefinedglobal(ei.m, :eval) && getglobal(ei.m, :eval) === ei
        print(io, ei.m)
        print(io, ".eval")
    else
        show_default(io, ei)
    end
end
