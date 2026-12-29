# This file is a part of Julia. License is MIT: https://julialang.org/license

# methods related to array printing

# Printing a value requires to take into account the :typeinfo property
# from the IO context; this property encodes (as a type) the type information
# that is supposed to have already been displayed concerning this value,
# so that redundancy can be avoided. For example, when printing an array of
# `Float16` values, the header "Float16" will be printed, and the values
# can simply be printed with the decimal representations:
# show(Float16(1)) -> "Float16(1.0)"
# show([Float16(1)]) -> "Float16[1.0]" (instead of "Float16[Float16(1.0)]")
# Similarly:
# show([[Float16(1)]]) -> "Array{Float16}[[1.0]]" (instead of "Array{Float16}[Float16[1.0]]")
#
# The array printing methods here can be grouped into two categories (and are annotated as such):
# 1) "typeinfo aware" : these are "API boundaries" functions, which will read the typeinfo
#    property from the context, and pass down to their value an updated property
#    according to its eltype; at each layer of nesting, only one "typeinfo aware"
#    function must be called;
# 2) "typeinfo agnostic": these are helper functions used by the first category; hence
#    they don't manipulate the typeinfo property, and let the printing routines
#    for their elements read directly the property set by their callers
#
# Non-annotated functions are even lower level (e.g. print_matrix_row), so they fall
# by default into category 2.
#
# The basic organization of this file is
# 1) printing with `display`
# 2) printing with `show`
# 3) Logic for displaying type information


## printing with `display`

"""
Unexported convenience function used in body of `replace_in_print_matrix`
methods. By default returns a string of the same width as original with a
centered cdot, used in printing of structural zeros of structured matrices.
Accept keyword args `c` for alternate single character marker.
"""
function replace_with_centered_mark(s::AbstractString;c::AbstractChar = '⋅')
    N = textwidth(ANSIIterator(s))
    return N == 0 ? string(c) : join(setindex!([" " for i=1:N],string(c),ceil(Int,N/2)))
end

const undef_ref_alignment = (3,3)

# hide the type of `X`, to compile the printing code only once (JuliaC overrides this for `--trim`)
_matrix_param(X::AbstractVecOrMat) = AbstractVecOrMat
_matrix_ref(X) = RefValue{_matrix_param(X)}(X)

"""
`alignment(io, X, rows, cols, cols_if_complete, cols_otherwise, sep)` returns the
alignment for specified parts of array `X`, returning the (left,right) info.
It will look in X's `rows`, `cols` (both lists of indices)
and figure out what's needed to be fully aligned, for example looking all
the way down a column and finding out the maximum size of each element.
Parameter `sep::Integer` is number of spaces to put between elements.
`cols_if_complete` and `cols_otherwise` indicate screen width to use.
Alignment is reported as a vector of (left,right) tuples, one for each
column going across the screen.
"""
alignment(io::IO, X::AbstractVecOrMat, rows::AbstractVector, cols::AbstractVector,
        cols_if_complete::Integer, cols_otherwise::Integer, sep::Integer, ncols::Integer=size(X, 2)) =
    _alignment(io, _matrix_ref(X), rows, cols, cols_if_complete, cols_otherwise, sep, ncols)

@noinline function _alignment(io::IO, X::RefValue, rows::AbstractVector{T}, cols::AbstractVector{V},
        cols_if_complete::Integer, cols_otherwise::Integer, sep::Integer, ncols::Integer) where {T,V}
    a = Tuple{T, V}[]
    width = 0
    for j in cols # need to go down each column one at a time
        l = r = 0
        for i in rows # plumb down and see what largest element sizes are
            aij = _cell_alignment(io, X[], i, j)::Tuple{Int,Int}
            l = max(l, aij[1]) # left characters
            r = max(r, aij[2]) # right characters
        end
        push!(a, (l, r)) # one tuple per column of X, pruned to screen width
        width += l + r + sep
        if length(a) > 1 && width >= cols_if_complete
            width -= sum(pop!(a)) + sep # remove this latest tuple if we're already beyond screen width
            break
        end
    end
    if 1 < length(a) < ncols
        while width >= cols_otherwise
            width -= sum(pop!(a)) + sep
        end
    end
    return a
end

@noinline _cell_alignment(io::IO, X::AbstractVecOrMat, i, j) =
    isassigned(X, i, j) ? alignment(io, X[i, j])::Tuple{Int,Int} : undef_ref_alignment

"""
`print_matrix_row(io, X, A, i, cols, sep)` produces the aligned output for
a single matrix row X[i, cols] where the desired list of columns is given.
The corresponding alignment A is used, and the separation between elements
is specified as string sep.
`print_matrix_row` will also respect compact output for elements.
"""
function print_matrix_row(io::IO,
        X::AbstractVecOrMat, A::Vector,
        i::Integer, cols::AbstractVector, sep::AbstractString,
        idxlast::Integer=last(axes(X, 2)))
    _print_matrix_row(io, _matrix_ref(X), A, i, cols, sep, idxlast)
end

@noinline function _print_matrix_row(io::IO, X::RefValue, A::Vector,
        i::Integer, cols::AbstractVector, sep::AbstractString, idxlast::Integer)
    for (k, j) = enumerate(cols)
        k > length(A) && break
        a = _cell_alignment(io, X[], i, j)::Tuple{Int,Int}
        sx = _cell_string(io, X[], i, j)::AbstractString
        l = repeat(" ", A[k][1]-a[1]) # pad on left and right as needed
        r = j == idxlast ? "" : repeat(" ", A[k][2]-a[2])
        print(io, l, sx, r)
        if k < length(A); print(io, sep); end
    end
end

@noinline function _cell_string(io::IO, X::AbstractVecOrMat, i, j)
    str = isassigned(X, i, j) ? _cell_string(io, X[i, j]) : undef_ref_str
    return replace_in_print_matrix(X, i, j, str)
end

@noinline _cell_context(io::IO) = IOContext(IOBuffer(sizehint=0), io)
@noinline _take_cell!(ctx::IOContext{IOBuffer}) = takestring!(ctx.io)

function _cell_string(io::IO, x)
    # First try 3-arg show
    ctx = _cell_context(io)
    show(ctx, MIME"text/plain"(), x)
    str = _take_cell!(ctx)
    # If the output contains line breaks, try 2-arg show instead.
    if @noinline occursin('\n', str)
        show(ctx, x)
        str = _take_cell!(ctx)
    end
    return str
end


"""
`print_matrix_vdots` is used to show a series of vertical ellipsis instead
of a bunch of rows for long matrices. Not only is the string vdots shown
but it also repeated every M elements if desired.
"""
function print_matrix_vdots(io::IO, vdots::AbstractString,
                            A::Vector, sep::AbstractString, M::Integer, m::Integer,
                            pad_right::Bool = true)
    for k = 1:length(A)
        w = A[k][1] + A[k][2]
        if k % M == m
            l = repeat(" ", max(0, A[k][1]-length(vdots)))
            r = k == length(A) && !pad_right ?
                "" :
                repeat(" ", max(0, w-length(vdots)-length(l)))
            print(io, l, vdots, r)
        else
            (k != length(A) || pad_right) && print(io, repeat(" ", w))
        end
        if k < length(A); print(io, sep); end
    end
end

# typeinfo agnostic
"""
    print_matrix(io::IO, mat, pre, sep, post, hdots, vdots, ddots, hmod, vmod)

Prints a matrix with limited output size. If `io` sets `:limit` to true,
then only the corners of the matrix are printed, separated with vertical,
horizontal, and diagonal ellipses as appropriate.
Optional arguments are string pre (printed before the matrix, e.g. an opening bracket)
which will cause a corresponding same-size indent on following rows, and
string post (printed at the end of the last row of the matrix).
Also options to use different ellipsis characters hdots, vdots, ddots.
These are repeated every hmod or vmod elements.
"""
function print_matrix(io::IO, X::AbstractVecOrMat,
                      pre::AbstractString = " ",  # pre-matrix string
                      sep::AbstractString = "  ", # separator between elements
                      post::AbstractString = "",  # post-matrix string
                      hdots::AbstractString = "  \u2026  ",
                      vdots::AbstractString = "\u22ee",
                      ddots::AbstractString = "  \u22f1  ",
                      hmod::Integer = 5, vmod::Integer = 5)
    _print_matrix(io, X, pre, sep, post, hdots, vdots, ddots, hmod, vmod, unitrange(axes(X,1)), unitrange(axes(X,2)))
end

_print_matrix(io, X::AbstractVecOrMat, pre, sep, post, hdots, vdots, ddots, hmod, vmod, rowsA, colsA) =
    _print_matrix(io, _matrix_ref(X), pre, sep, post, hdots, vdots, ddots, hmod, vmod, rowsA, colsA)

# `@constprop :none` so that this is not re-inferred for each vector type
@constprop :none @noinline function _print_matrix(io, X::RefValue, pre, sep, post, hdots, vdots, ddots, hmod, vmod, rowsA, colsA)
    hmod, vmod = Int(hmod)::Int, Int(vmod)::Int
    ncols, idxlast = length(colsA), last(colsA)
    if !(get(io, :limit, false)::Bool)
        screenheight = screenwidth = typemax(Int)
    else
        sz = displaysize(io)::Tuple{Int,Int}
        screenheight, screenwidth = sz[1] - 4, sz[2]
    end
    screenwidth -= length(pre)::Int + length(post)::Int
    presp = repeat(" ", length(pre)::Int)  # indent each row to match pre string
    postsp = ""
    @assert textwidth(hdots) == textwidth(ddots) "hdots and ddots must have same textwidth"
    sepsize = length(sep)::Int
    m, n = length(rowsA), length(colsA)
    # To figure out alignments, only need to look at as many rows as could
    # fit down screen. If screen has at least as many rows as A, look at A.
    # If not, then we only need to look at the first and last chunks of A,
    # each half a screen height in size.
    halfheight = div(screenheight,2)
    if m > screenheight
        rowsA = [rowsA[(0:halfheight-1) .+ firstindex(rowsA)]; rowsA[(end-div(screenheight-1,2)+1):end]]
    else
        rowsA = [rowsA;]
    end
    # Similarly for columns, only necessary to get alignments for as many
    # columns as could conceivably fit across the screen
    maxpossiblecols = div(screenwidth, 1+sepsize)
    if n > maxpossiblecols
        colsA = [colsA[(0:maxpossiblecols-1) .+ firstindex(colsA)]; colsA[(end-maxpossiblecols+1):end]]
    else
        colsA = [colsA;]
    end
    A = _alignment(io, X, rowsA, colsA, screenwidth, screenwidth, sepsize, ncols)
    # Nine-slicing is accomplished using print_matrix_row repeatedly
    if m <= screenheight # rows fit vertically on screen
        if n <= length(A) # rows and cols fit so just print whole matrix in one piece
            for i in rowsA
                print(io, i == first(rowsA) ? pre : presp)
                print_matrix_row(io, X[],A,i,colsA,sep,idxlast)
                print(io, i == last(rowsA) ? post : postsp)
                if i != last(rowsA); println(io); end
            end
        else # rows fit down screen but cols don't, so need horizontal ellipsis
            c = div(screenwidth-length(hdots)::Int+1,2)+1  # what goes to right of ellipsis
            Ralign = reverse(_alignment(io, X, rowsA, reverse(colsA), c, c, sepsize, ncols)) # alignments for right
            c = screenwidth - sum(map(sum,Ralign)) - (length(Ralign)-1)*sepsize - length(hdots)::Int
            Lalign = _alignment(io, X, rowsA, colsA, c, c, sepsize, ncols) # alignments for left of ellipsis
            for i in rowsA
                print(io, i == first(rowsA) ? pre : presp)
                print_matrix_row(io, X[],Lalign,i,colsA[1:length(Lalign)],sep,idxlast)
                print(io, (i - first(rowsA)) % hmod == 0 ? hdots : repeat(" ", length(hdots)::Int))
                print_matrix_row(io, X[], Ralign, i, (n - length(Ralign)) .+ colsA, sep, idxlast)
                print(io, i == last(rowsA) ? post : postsp)
                if i != last(rowsA); println(io); end
            end
        end
    else # rows don't fit so will need vertical ellipsis
        if n <= length(A) # rows don't fit, cols do, so only vertical ellipsis
            for i in rowsA
                print(io, i == first(rowsA) ? pre : presp)
                print_matrix_row(io, X[],A,i,colsA,sep,idxlast)
                print(io, i == last(rowsA) ? post : postsp)
                if i != rowsA[end] || i == rowsA[halfheight]; println(io); end
                if i == rowsA[halfheight]
                    print(io, i == first(rowsA) ? pre : presp)
                    print_matrix_vdots(io, vdots, A, sep, vmod, 1, false)
                    print(io, i == last(rowsA) ? post : postsp * '\n')
                end
            end
        else # neither rows nor cols fit, so use all 3 kinds of dots
            c = div(screenwidth-length(hdots)::Int+1,2)+1
            Ralign = reverse(_alignment(io, X, rowsA, reverse(colsA), c, c, sepsize, ncols))
            c = screenwidth - sum(map(sum,Ralign)) - (length(Ralign)-1)*sepsize - length(hdots)::Int
            Lalign = _alignment(io, X, rowsA, colsA, c, c, sepsize, ncols)
            r = mod((length(Ralign)-n+1),vmod) # where to put dots on right half
            for i in rowsA
                print(io, i == first(rowsA) ? pre : presp)
                print_matrix_row(io, X[],Lalign,i,colsA[1:length(Lalign)],sep,idxlast)
                print(io, (i - first(rowsA)) % hmod == 0 ? hdots : repeat(" ", length(hdots)::Int))
                print_matrix_row(io, X[],Ralign,i,(n-length(Ralign)).+colsA,sep,idxlast)
                print(io, i == last(rowsA) ? post : postsp)
                if i != rowsA[end] || i == rowsA[halfheight]; println(io); end
                if i == rowsA[halfheight]
                    print(io, i == first(rowsA) ? pre : presp)
                    print_matrix_vdots(io, vdots, Lalign, sep, vmod, 1, true)
                    print(io, ddots)
                    print_matrix_vdots(io, vdots, Ralign, sep, vmod, r, false)
                    print(io, i == last(rowsA) ? post : postsp * '\n')
                end
            end
        end
        if isempty(rowsA)
            print(io, pre)
            print(io, vdots)
            length(colsA) > 1 && print(io, "    ", ddots)
            print(io, post)
        end
    end
end

# typeinfo agnostic
# n-dimensional arrays
show_nd(io::IO, a::AbstractArray, print_matrix::Function, show_full::Bool) =
    _show_nd(io, inferencebarrier(a), print_matrix, show_full, map(unitrange, axes(a)))

function _show_nd(io::IO, @nospecialize(a::AbstractArray), print_matrix::Function, show_full::Bool, axs::Tuple{Vararg{AbstractUnitRange}})
    limit = get(io, :limit, false)::Bool
    if isempty(a)
        return
    end
    tailinds = tail(tail(axs))
    nd = ndims(a)-2
    show_full || print(io, "[")
    Is = CartesianIndices(tailinds)
    lastidxs = first(Is).I
    reached_last_d = false
    for I in Is
        idxs = I.I
        @label entry begin
            if limit
                for i = 1:nd
                    ii = idxs[i]
                    ind = tailinds[i]
                    if length(ind) > 10
                        all_first = true
                        for d = 1:i-1
                            if idxs[d] != first(tailinds[d])
                                all_first = false
                                break
                            end
                        end
                        if ii == ind[firstindex(ind)+3] && all_first
                            for j=i+1:nd
                                szj = length(axs[j+2])
                                indj = tailinds[j]
                                if szj>10 && first(indj)+2 < idxs[j] <= last(indj)-3
                                    break entry
                                end
                            end
                            print(io, ";"^(i+2))
                            print(io, " \u2026 ")
                            show_full && print(io, "\n\n")
                            break entry
                        end
                        if ind[firstindex(ind)+2] < ii <= ind[end-3]
                            break entry
                        end
                    end
                end
            end
            if show_full
                _show_nd_label(io, a, idxs)
            end
            slice = view(a, axs[1], axs[2], idxs...)
            if show_full
                print_matrix(io, slice)
                print(io, idxs == map(last,tailinds) ? "" : "\n\n")
            else
                idxdiff = lastidxs .- idxs .< 0
                if any(idxdiff)
                    lastchangeindex = 2 + findlast(idxdiff)
                    print(io, ";"^lastchangeindex)
                    lastchangeindex == ndims(a) && (reached_last_d = true)
                    print(io, " ")
                end
                print_matrix(io, slice)
            end
        end
        lastidxs = idxs
    end
    if !show_full
        reached_last_d || print(io, ";"^(nd+2))
        print(io, "]")
    end
end

function _show_nd_label(io::IO, a::AbstractArray, idxs)
    print(io, "[:, :, ")
    for i = 1:length(idxs)-1
        print(io, idxs[i], ", ")
    end
    println(io, idxs[end], "] =")
end

# print_array: main helper functions for show(io, text/plain, array)
# typeinfo agnostic
# Note that this is for showing the content inside the array, and for `MIME"text/plain".
# There are `show(::IO, ::A) where A<:AbstractArray` methods that don't use this
# e.g. show_vector, show_zero_dim
print_array(io::IO, X::AbstractArray{<:Any, 0}) =
    isassigned(X) ? show(io, X[]) : print(io, undef_ref_str)
print_array(io::IO, X::AbstractVecOrMat) = print_matrix(io, X)
print_array(io::IO, X::AbstractArray) = invokelatest(show_nd, io, X, print_matrix, true)

# typeinfo aware
# implements: show(io::IO, ::MIME"text/plain", X::AbstractArray)
function show(io::IO, ::MIME"text/plain", X::AbstractArray)
    if isempty(X) && (get(io, :compact, false)::Bool || X isa AbstractVector)
        return invokelatest(show, io, X) # avoid compiling this until needed
    end
    # 1) show summary before setting :compact
    summary(io, X)
    isempty(X) && return
    recur_io, oneline = _text_array_context(io, X, eltype(X), size(X))
    recur_io === nothing && return
    oneline && return invokelatest(_show_oneline_truncated, recur_io, X)
    # 4) show actual content
    print_array(recur_io, X)
end

# returns the context for the content (`nothing` if circular) and whether to show it on one line
@noinline @nospecializeinfer function _text_array_context(io::IO, @nospecialize(X), @nospecialize(T::Type), sz::Tuple{Vararg{Integer}})
    print(io, ":")
    show_circular(io, X) && return nothing, false

    # 2) compute new IOContext
    io = IOContext(io)
    if !haskey(io, :compact) && length(sz) > 1 && sz[2] > 1
        io = IOContext(io, :compact => true)
    end
    limit = get(io, :limit, false)::Bool
    if limit && T === Method
        # override usual show method for Vector{Method}: don't abbreviate long lists
        io = IOContext(io, :limit => false)
        limit = false
    end

    if limit
        # when there is no vertical room to show even one row of entries
        # plus a vertical ellipsis, show as many entries as fit on a single
        # line, truncated to the terminal width (#58323)
        screenheight = displaysize(io)[1] - 4
        if screenheight <= 0 || (screenheight == 1 && (length(sz) > 2 || (length(sz) > 0 && sz[1] > 1)))
            print(io, ' ')
            return io, true
        end
    end
    println(io)

    # 3) update typeinfo
    #
    # it must come after printing the summary, which can exploit :typeinfo itself
    # (e.g. views)
    # we assume this function is always called from top-level, i.e. that it's not nested
    # within another "show" method; hence we always print the summary, without
    # checking for current :typeinfo (this could be changed in the future)
    return IOContext(io, Pair{Symbol,Any}(:typeinfo, T), Pair{Symbol,Any}(:SHOWN_SET, X)), false
end

function _show_oneline_truncated(io::IO, X::AbstractArray)
    cols = displaysize(io)[2]
    used = textwidth(sprint(summary, X; context=io)) + 2
    width = max(cols - used, 8)
    ctx = IOContext(io, :typeinfo => typeof(X), :compact => true)
    str = sprint(show, X; context=ctx, sizehint=min(4width, 4096))
    print(io, _truncate_at_width_or_chars(get(io, :color, false)::Bool, str, width))
end

## printing with `show`

### non-Vector arrays

# _show_nonempty & _show_empty: main helper functions for show(io, X)
# typeinfo agnostic

"""
`_show_nonempty(io, X::AbstractMatrix, prefix)` prints matrix X with opening and closing square brackets,
preceded by `prefix`, supposed to encode the type of the elements.
"""
_show_nonempty(io::IO, X::AbstractMatrix, prefix::String) =
    _show_nonempty(io, X, prefix, false, axes(X))

_show_nonempty(io::IO, X::AbstractMatrix, prefix::String, drop_brackets::Bool, axs::Tuple{AbstractUnitRange,AbstractUnitRange}) =
    _show_matrix(io, _matrix_ref(X), prefix, drop_brackets, axs)

@noinline function _show_matrix(io::IO, X::RefValue, prefix::String, drop_brackets::Bool, axs::Tuple{AbstractUnitRange,AbstractUnitRange})
    @assert !isempty(X[]) "X should be non-empty"
    limit = get(io, :limit, false)::Bool
    indr, indc = axs
    nr, nc = length(indr), length(indc)
    rdots, cdots = false, false
    rr1, rr2 = unitrange(indr), 1:0
    cr1 = unitrange(indc)
    cr2 = first(cr1) .+ (0:-1)
    if limit
        if nr > 4
            rr1, rr2 = rr1[1:2], rr1[nr-1:nr]
            rdots = true
        end
        if nc > 4
            cr1, cr2 = cr1[1:2], cr1[nc-1:nc]
            cdots = true
        end
    end
    drop_brackets || print(io, prefix, "[")
    for rr in (rr1, rr2)
        for i in rr
            for cr in (cr1, cr2)
                for j in cr
                    j > first(cr) && print(io, " ")
                    _show_cell(io, X[], i, j)
                end
                if last(cr) == last(indc)
                    i < last(indr) && print(io, "; ")
                elseif cdots
                    print(io, " \u2026 ")
                end
            end
        end
        last(rr) != last(indr) && rdots && print(io, "\u2026 ; ")
    end
    if !drop_brackets
        nc > 1 || print(io, ";;")
        print(io, "]")
    end
    return nothing
end

@noinline function _show_cell(io::IO, X::AbstractVecOrMat, i, j)
    isassigned(X, i, j) ? show(io, X[i, j]) : print(io, undef_ref_str)
    return nothing
end

function _show_nonempty(io::IO, X::AbstractArray, prefix::String)
    print(io, prefix)
    show_nd(io, X, (io, slice) -> _show_nonempty(io, inferencebarrier(slice), prefix, true, axes(slice)), false)
end

# a specific call path is used to show vectors (show_vector)
_show_nonempty(::IO, ::AbstractVector, ::String) =
    error("_show_nonempty(::IO, ::AbstractVector, ::String) is not implemented")

_show_nonempty(io::IO, X::AbstractArray{T,0} where T, prefix::String) = print_array(io, X)

# NOTE: it's not clear how this method could use the :typeinfo attribute
function _show_empty(io::IO, X::Array)
    show(io, typeof(X))
    print(io, "(undef, ", join(size(X),", "), ')')
end
_show_empty(io, X::AbstractArray) = summary(io, X)

# typeinfo aware (necessarily)
function show(io::IO, X::AbstractArray)
    X isa AbstractVector && return show_vector(io, X)
    ndims(X) == 0 && return show_zero_dim(io, X)
    prefix, io = _typeinfo_context(io, X, eltype(X), !isempty(X) && _typeinfo_implicit(eltype(X)))
    # avoid compiling the uncommon cases until needed
    isempty(X) && return invokelatest(_show_empty, io, X)
    recur_io = _enter_shown(io, X)
    recur_io === nothing && return
    X isa AbstractMatrix && return _show_nonempty(recur_io, X, prefix)
    return invokelatest(_show_nonempty, recur_io, X, prefix)
end

### 0-dimensional arrays (#31481)
show_zero_dim(io::IO, X::BitArray{0}) = print(io, "BitArray(", Int(X[]), ")")
function show_zero_dim(io::IO, X::AbstractArray{T, 0}) where T
    if isassigned(X)
        print(io, "fill(")
        show(io, X[])
    else
        print(io, "Array{", T, ", 0}(")
        show(io, undef)
    end
    print(io, ")")
end

### Vector arrays

# typeinfo aware
# NOTE: v is not constrained to be a vector, as this function can work with iterables
# in general (it's used e.g. by show(::IO, ::Set))
function show_vector(io::IO, v, opn='[', cls=']')
    prefix, io = _typeinfo_context(io, v, eltype(v), !isempty(v) && _typeinfo_implicit(eltype(v)))
    isempty(prefix) || @noinline print(io, prefix)
    limited = get(io, :limit, false)::Bool

    if limited && length(v) > 20
        axs1 = axes1(v)
        f, l = first(axs1), last(axs1)
        show_delim_array(io, v, opn, ",", "", false, f, f+9)
        print(io, "  …  ")
        show_delim_array(io, v, "", ",", cls, false, l-9, l)
    else
        show_delim_array(io, v, opn, ",", cls, false)
    end
end


## Logic for displaying type information

# given type `typeinfo` extracted from context, assuming a collection
# is being displayed, deduce the elements type; in spirit this is
# similar to `eltype` (except that we don't want a default fall-back
# returning Any, as this would cause incorrect printing in e.g. `Vector[Any[1]]`,
# because eltype(Vector) == Any so `Any` wouldn't be printed in `Any[1]`)
typeinfo_eltype(typeinfo) = nothing # element type not precisely known
typeinfo_eltype(typeinfo::Type{Union{}}) = nothing
typeinfo_eltype(::Type{Union{}}, slurp...) = throw(MethodError(typeinfo_eltype, (Union{}, slurp...)))
typeinfo_eltype(typeinfo::Type{<:AbstractArray{T}}) where {T} = eltype(typeinfo)
typeinfo_eltype(typeinfo::Type{<:AbstractDict{K,V}}) where {K,V} = eltype(typeinfo)
typeinfo_eltype(typeinfo::Type{<:AbstractSet{T}}) where {T} = eltype(typeinfo)

# This is a fancy way to make de-specialize a call to `typeinfo_implicit(T)`
# which is unfortunately invalidated by Dates
#  (https://github.com/JuliaLang/julia/issues/56080)
#
# This makes the call less efficient, but avoids being invalidated by Dates.
_typeinfo_implicit(@nospecialize(T)) = invokelatest(typeinfo_implicit, T)::Bool

# types that can be parsed back accurately from their un-decorated representations
function typeinfo_implicit(@nospecialize(T))
    if T === Float64 || T === Int || T === Char || T === String || T === Symbol ||
        issingletontype(T)
        return true
    end
    return isconcretetype(T) &&
        ((T <: Array && _typeinfo_implicit(eltype(T))) ||
         ((T <: Tuple || T <: NamedTuple || T <: Pair) && all(_typeinfo_implicit, fieldtypes(T))) ||
         (T <: AbstractDict && _typeinfo_implicit(keytype(T)) && _typeinfo_implicit(valtype(T))))
end

typeinfo_has_eltype(@nospecialize(typeinfo::Type), @nospecialize(T::Type)) =
    typeinfo !== Any && (typeinfo <: AbstractArray{T} || typeinfo <: AbstractSet{T})

# X not constrained, can be any iterable (cf. show_vector)
function typeinfo_prefix(io::IO, X)
    eltype_X = eltype(X)
    if !(X isa AbstractDict)
        return _typeinfo_prefix(io, X, eltype_X, !isempty(X) && _typeinfo_implicit(eltype_X))
    end

    typeinfo = get(io, :typeinfo, Any)::Type
    if !(X isa typeinfo)
        typeinfo = Any
    end

    # what the context already knows about the eltype of X:
    eltype_ctx = typeinfo_eltype(typeinfo)

    if eltype_X == eltype_ctx
        sprint(show_type_name, typeof(X).name; context=io), false
    elseif !isempty(X) && _typeinfo_implicit(keytype(X)) && _typeinfo_implicit(valtype(X))
        sprint(show_type_name, typeof(X).name; context=io), true
    else
        sprint(print, typeof(X); context=io), false
    end
end

# `typeinfo_prefix` for non-dictionaries, where `T` is the eltype of `X`
@nospecializeinfer function _typeinfo_prefix(io::IO, @nospecialize(X), @nospecialize(T::Type), implicit::Bool)
    # Types hard-coded here are those which are created by default for a given syntax
    typeinfo = get(io, :typeinfo, Any)::Type
    if X isa typeinfo && typeinfo_has_eltype(typeinfo, T)
        return "", false
    elseif implicit
        return "", true
    end
    s = IOBuffer(sizehint=0)
    ctx = IOContext(s, io)
    if print_without_params(T)
        show_type_name(ctx, (unwrap_unionall(T)::DataType).name) # Print "Array" rather than "Array{T,N}"
    else
        print(ctx, T)
    end
    return takestring!(s), false
end

@noinline @nospecializeinfer function _typeinfo_context(io::IO, @nospecialize(X), @nospecialize(T::Type), implicit::Bool)
    prefix, implicit = _typeinfo_prefix(io, X, T, implicit)
    # directly or indirectly, the context now knows about eltype(X)
    return prefix, implicit ? IOContext(io) : IOContext(io, Pair{Symbol,Any}(:typeinfo, T))
end
