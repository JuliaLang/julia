# This file is a part of Julia. License is MIT: https://julialang.org/license

"""
    replace_ref_begin_end!(ex)

Recursively replace occurrences of the symbols `:begin` and `:end` in a "ref" expression
(i.e. `A[...]`) `ex` with the appropriate function calls (`firstindex` or `lastindex`).
Replacement uses the closest enclosing ref, so

    A[B[end]]

should transform to

    A[B[lastindex(B)]]

"""
replace_ref_begin_end!(__module__::Module, @nospecialize ex) =
    replace_ref_begin_end_!(__module__, macroexpand!(__module__, ex), nothing, 0)[1]
# How many scopes further out than an indexing expression the temporary variables for its `begin` and
# `end` have to be. Names can only be escaped outwards, so this is the outermost scope on the way to
# any of them in the index `ex`. It is not 0 if another macro made the indexing expression from its
# own escaped arguments. `escs` is how many scopes further out the parent of `ex` is, `outermost` the
# largest such number so far.
function begin_end_escapes(@nospecialize(ex), escs::Int, outermost::Int)
    isa(ex, Expr) || return (ex === :begin || ex === :end) ? outermost : 0
    ex.head in (:meta, :inert, :quote) && return 0
    escs += (ex.head === :escape) - (ex.head === :var"hygienic-scope")
    outermost = max(escs, outermost)
    found = 0
    # `begin` and `end` in the index of an inner indexing expression belong to that one
    for arg in (ex.head === :ref ? ex.args[1:1] : ex.args)
        found = max(found, begin_end_escapes(arg, escs, outermost))
    end
    return found
end
# replace_ref_begin_end_!(...) returns (new ex, whether withex was used)
# `escs` is the number of escapes that lead from `ex` to the scope of the variables in `withex`. It is
# negative if `ex` is further out, where nothing has to be replaced.
function replace_ref_begin_end_!(__module__::Module, ex, withex, escs::Int)
    @nospecialize
    used_withex = false
    function escapes(@nospecialize(ex), escs::Int)
        for _ = 1:escs
            ex = esc(ex)
        end
        return ex
    end
    # like lowering, look for indexing expressions and splats in any scope
    function unwrap_scopes(@nospecialize(ex))
        while isexpr(ex, :var"hygienic-scope") || isexpr(ex, :escape)
            ex = (ex::Expr).args[1]
        end
        return ex
    end
    # Get the statements for `local var = val`, with `var` in the scope that is `escs` scopes further
    # out. This can't be `local $(esc(var)) = val`: if that scope belongs to another macro, flisp
    # lowering makes `var` a global variable.
    function assign_temp(var::Symbol, @nospecialize(val), escs::Int)
        inner, n = val, escs
        while n > 0 && isexpr(inner, :escape)
            inner = (inner::Expr).args[1]
            n -= 1
        end
        n == 0 && return Any[escapes(:(local $var = $inner), escs)]
        # `val` is not in the scope of `var`. An escaped `local $var` without a value would crash flisp
        # lowering in the value of a `let` that is the whole result of a macro.
        return Any[escapes(:(local $var = $nothing), escs), :($(escapes(var, escs)) = $val)]
    end
    function handle_refexpr!(__module__::Module, ref_ex::Expr, main_ex::Expr, withex, escs::Int)
        local used_withex
        ref_ex.args[1], used_withex = replace_ref_begin_end_!(__module__, ref_ex.args[1], withex, escs)
        S = gensym(:S) # temp var to cache ex.args[1] if needed. if S is a global or expression, then it has side effects to use
        assignments = []
        used_S = false # whether we actually need S
        # new :ref, so redefine withex and escs
        nargs = length(ref_ex.args) - 1
        escs = 0
        for j = 2:nargs+1
            escs = max(escs, begin_end_escapes(ref_ex.args[j], 0, 0))
        end
        need_temps = false # whether any arg needs temporaries

        # First pass: determine if any argument will needs temporaries
        for j = 2:nargs+1
            exj = unwrap_scopes(ref_ex.args[j])
            if isexpr(exj, :...)
                arg = Meta.reescape(exj.args[1], ref_ex.args[j])
                if isexpr(unwrap_scopes(arg), :...)
                    # collect the indices of `(x...)...`, so that they can be counted
                    # and stored in a temporary
                    arg = Expr(:call, tuple, Expr(:..., arg))
                end
                ref_ex.args[j] = Expr(:..., arg)
                need_temps = true
            end
        end
        if nargs == 0
            return main_ex, used_withex
        elseif nargs == 1
            # replace with lastindex(S)
            ref_ex.args[2], used_S = replace_ref_begin_end_!(__module__, ref_ex.args[2], (:($firstindex($S)),:($lastindex($S))), escs)
        else
            ni = 1
            nx = 0
            J = nargs + 1

            # Second pass: if any need temps, create temps for all args
            temp_vars = Tuple{Int,Symbol}[]
            for j = 2:J
                n = nx === 0 ? ni : :($(+)($nx, $ni))
                exj, used_arg = replace_ref_begin_end_!(__module__, ref_ex.args[j], (:($firstindex($S,$n)),:($lastindex($S,$n))), escs)
                used_S |= used_arg
                ref_ex.args[j] = exj
                ni += 1
                if need_temps
                    isva = isexpr(exj, :...) # implied need_temps
                    if isva
                        exj = exj.args[1]
                    end
                    if isa_ast_node(exj) # create temp to preserve evaluation order and count in case `used` gets set later
                        exj = gensym(:arg)
                        push!(temp_vars, (j, exj))
                    end
                    if isva
                        ni -= 1
                        nx = nx === 0 ? :($length($exj)) : :($(+)($nx, $length($exj)))
                    end
                end
            end

            # Third pass: if `used`, need to actually make those temp assignments now
            if used_S
                for (j, temp_var) in temp_vars
                    exj = ref_ex.args[j]
                    isva = isexpr(exj, :...) # implied need_temps
                    if isva
                        exj = exj.args[1]
                    end
                    # in the same scope as S, since `withex` may refer to it
                    append!(assignments, assign_temp(temp_var, exj, escs))
                    temp_ex = escapes(temp_var, escs)
                    ref_ex.args[j] = isva ? Expr(:..., temp_ex) : temp_ex
                end
            end
        end

        if used_S
            prepend!(assignments, assign_temp(S, ref_ex.args[1], escs))
            ref_ex.args[1] = escapes(S, escs)
            main_ex = :($(assignments...); $main_ex)
        end
        return main_ex, used_withex
    end
    if isa(ex,Symbol)
        # If there is no `withex`, then it can only belong to an indexing expression around the
        # macro call. Lowering will replace it.
        if ex === :begin && withex !== nothing
            return escapes((withex::NTuple{2,Expr})[1], escs), true
        elseif ex === :end && withex !== nothing
            return escapes((withex::NTuple{2,Expr})[2], escs), true
        end
    elseif isa(ex,Expr)
        if ex.head === :ref # n.b. macroexpand.scm design is incapable of tracking :begin and :end scope, so emulate that here too and ignore escs
            return handle_refexpr!(__module__, ex, ex, withex, escs)
        elseif ex.head === :var"hygienic-scope"
            # no longer our expression
            escs += 1
        elseif ex.head === :escape
            # one scope further out
            escs -= 1
        elseif ex.head === :meta || ex.head === :inert || ex.head === :quote
            # not executable (`macroexpand!` leaves a `quote` only inside `module` or `toplevel`)
            return ex, used_withex
        elseif last(string(ex.head)) == '=' &&
               Meta.isexpr(unwrap_scopes(ex.args[1]), :ref)
            lhs = ex.args[1]
            ref_ex = ex.args[1] = unwrap_scopes(lhs)::Expr
            ref_ex.args = Any[Meta.reescape(a, lhs) for a in ref_ex.args]
            for i = eachindex(ex.args)
                if i == 1
                    # we'll deal with the ref expression later
                    continue
                end
                ex.args[i], used = replace_ref_begin_end_!(__module__, ex.args[i], withex, escs)
                used_withex |= used
            end
            ex, used = handle_refexpr!(__module__, ref_ex, ex, withex, escs)
            used_withex |= used
            return ex, used_withex
        end
        # recursive search
        for i = eachindex(ex.args)
            ex.args[i], used = replace_ref_begin_end_!(__module__, ex.args[i], withex, escs)
            used_withex |= used
        end
    end
    return ex, used_withex
end

# For a macro that has to expand the macros in its argument `ex` first: the result of
# `f(__source__, __module__, ex)` with the expanded `ex`. If the call of the macro is in the result of
# another macro, `macroexpand(__module__, ex)` would look for them in the wrong module: their names belong
# to the module of that macro, or in escaped parts of `ex` to one further out, but `__module__` is always
# the outermost one. Only the macro expander knows them all. So let it expand `ex`, and then call `f` as a
# macro in place of this one.
function with_expanded_arg(f, __source__::LineNumberNode, __module__::Module, @nospecialize(ex))
    contains_macrocall(ex) || return f(__source__, __module__, ex)
    return esc(Expr(:macrocall, f, __source__, Expr(:macroexpanded, ex)))
end
contains_macrocall(@nospecialize ex) =
    isa(ex, Expr) && (ex.head === :macrocall || any(contains_macrocall, ex.args))

"""
    @view A[inds...]

Transform the indexing expression `A[inds...]` into the equivalent [`view`](@ref) call.

This can only be applied directly to a single indexing expression and is particularly
helpful for expressions that include the special `begin` or `end` indexing syntaxes
like `A[begin, 2:end-1]` (as those are not supported by the normal [`view`](@ref)
function).

Note that `@view` cannot be used as the target of a regular assignment (e.g.,
`@view(A[1, 2:end]) = ...`), nor would the un-decorated
[indexed assignment](@ref man-indexed-assignment) (`A[1, 2:end] = ...`)
or broadcasted indexed assignment (`A[1, 2:end] .= ...`) make a copy.  It can be useful,
however, for _updating_ broadcasted assignments like `@view(A[1, 2:end]) .+= 1`
because this is a simple syntax for `@view(A[1, 2:end]) .= @view(A[1, 2:end]) + 1`,
and the indexing expression on the right-hand side would otherwise make a
copy without the `@view`.

See also [`@views`](@ref) to switch an entire block of code to use views for non-scalar indexing.

!!! compat "Julia 1.5"
    Using `begin` in an indexing expression to refer to the first index requires at least
    Julia 1.5.

# Examples
```jldoctest
julia> A = [1 2; 3 4]
2×2 Matrix{Int64}:
 1  2
 3  4

julia> b = @view A[:, 1]
2-element view(::Matrix{Int64}, :, 1) with eltype Int64:
 1
 3

julia> fill!(b, 0)
2-element view(::Matrix{Int64}, :, 1) with eltype Int64:
 0
 0

julia> A
2×2 Matrix{Int64}:
 0  2
 0  4
```
"""
macro view(ex)
    Meta.isexpr(ex, :ref) || throw(ArgumentError(
        "Invalid use of @view macro: argument must be a reference expression A[...]."))
    return with_expanded_arg(view_macro, __source__, __module__, ex)
end
function view_macro(::LineNumberNode, __module__::Module, @nospecialize(ex))
    ex = replace_ref_begin_end!(__module__, ex)
    # NOTE We embed `view` as a function object itself directly into the AST.
    #      By doing this, we prevent the creation of function definitions like
    #      `view(A, idx) = xxx` in cases such as `@view(A[idx]) = xxx.`
    if Meta.isexpr(ex, :ref)
        ex = Expr(:call, view, ex.args...)
    elseif Meta.isexpr(ex, :block)
        arg2 = ex.args[end]
        Meta.isexpr(arg2, :ref) || error("unsupported replace_ref_begin_end result")
        # ex replaced by let ...; foo[...]; end
        ex.args[end] = Expr(:call, view, arg2.args...)
    else
        error("unsupported replace_ref_begin_end result")
    end
    return esc(ex)
end

############################################################################
# @views macro code:

# maybeview is like getindex, but returns a view for slicing operations
# (while remaining equivalent to getindex for scalar indices and non-array types)
@propagate_inbounds maybeview(A, args...) = getindex(A, args...)
@propagate_inbounds maybeview(A::AbstractArray, args...) = view(A, args...)
@propagate_inbounds maybeview(A::AbstractArray, args::Union{Number,AbstractCartesianIndex}...) = getindex(A, args...)
@propagate_inbounds maybeview(A) = getindex(A)
@propagate_inbounds maybeview(A::AbstractArray) = getindex(A)

# _views implements the transformation for the @views macro.
# @views calls esc(_views(...)) to work around #20241,
# so any function calls we insert (to maybeview, or to
# firstindex and lastindex in replace_ref_begin_end!) must be interpolated
# as values rather than as symbols to ensure that they are called
# from Base rather than from the caller's scope.
_views(x) = x
function _views(ex::Expr)
    if ex.head in (:(=), :(.=))
        # don't use view for ref on the lhs of an assignment,
        # but still use views for the args of the ref:
        arg1 = ex.args[1]
        Expr(ex.head, Meta.isexpr(arg1, :ref) ?
                        Expr(:ref, mapany(_views, (arg1::Expr).args)...) : _views(arg1),
                _views(ex.args[2]))
    elseif ex.head === :ref
        Expr(:call, maybeview, mapany(_views, ex.args)...)::Expr
    else
        h = string(ex.head)
        # don't use view on the lhs of an op-assignment a[i...] += ...
        if last(h) == '=' && Meta.isexpr(ex.args[1], :ref)
            lhs = ex.args[1]::Expr

            # temp vars to avoid recomputing a and i,
            # which will be assigned in a let block:
            i = Symbol[Symbol(:i, k) for k = 1:length(lhs.args)-1]

            # for splatted indices like a[i, j...], we need to
            # splat the corresponding temp var.
            I = similar(i, Any)
            for k = 1:length(i)
                argk1 = lhs.args[k+1]
                if Meta.isexpr(argk1, :...)
                    I[k] = Expr(:..., i[k])
                    lhs.args[k+1] = (argk1::Expr).args[1] # unsplat
                else
                    I[k] = i[k]
                end
            end

            Expr(:var"hygienic-scope", # assign a and i to the macro's scope
                 Expr(:let,
                      Expr(:block,
                           :(a = $(esc(_views(lhs.args[1])))),
                           Any[:($(i[k]) = $(esc(_views(lhs.args[k+1])))) for k=1:length(i)]...),
                      Expr(first(h) == '.' ? :(.=) : :(=), :(a[$(I...)]),
                           Expr(:call, esc(Symbol(h[1:end-1])),
                                :($maybeview(a, $(I...))),
                                mapany(e -> esc(_views(e)), ex.args[2:end])...))), Base)
        else
            exprarray(ex.head, mapany(_views, ex.args))
        end
    end
end

"""
    @views expression

Convert every array-slicing operation in the given expression
(which may be a `begin`/`end` block, loop, function, etc.)
to return a view. Scalar indices, non-array types, and
explicit [`getindex`](@ref) calls (as opposed to `array[...]`) are
unaffected.

Similarly, `@views` converts string slices into [`SubString`](@ref) views.

!!! note
    The `@views` macro only affects `array[...]` expressions
    that appear explicitly in the given `expression`, not array slicing that
    occurs in functions called by that code.

!!! compat "Julia 1.5"
    Using `begin` in an indexing expression to refer to the first index was implemented
    in Julia 1.4, but was only supported by `@views` starting in Julia 1.5.

# Examples
```jldoctest
julia> A = zeros(3, 3);

julia> @views for row in 1:3
           b = A[row, :] # b is a view, not a copy
           b .= row      # assign every element to the row index
       end

julia> A
3×3 Matrix{Float64}:
 1.0  1.0  1.0
 2.0  2.0  2.0
 3.0  3.0  3.0
```
"""
macro views(x)
    return with_expanded_arg(views_macro, __source__, __module__, x)
end
views_macro(::LineNumberNode, __module__::Module, @nospecialize(x)) =
    esc(_views(replace_ref_begin_end!(__module__, x)))
