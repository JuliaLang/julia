# This file is a part of Julia. License is MIT: https://julialang.org/license

"""
    @opaque (args...) -> body
    @opaque argtypes->rettype (args...) -> body

Marks a given closure as "opaque". Opaque closures capture the
world age of their creation (as opposed to their invocation).
This allows for more aggressive optimization of the capture
list, but trades off against the ability to inline opaque
closures at the call site, if their creation is not statically
visible.

The argument types and the return type may optionally be specified in
front of the closure, as `argtypes->rettype`. Here, `argtypes` is a tuple
type that is used instead of type annotations in `args`. This allows
specifying the argument types in a more flexible way. In particular, they
may be fixed length even if the function is variadic. Either part may be
replaced by `_` to determine it as in the first form: the argument types
from the annotations in `args`, and the return type by inference.

!!! compat "Julia 1.12"
    The form with `argtypes->rettype` requires Julia 1.12.

!!! warning
    This interface is experimental and subject to change or removal without notice.

# Examples
```jldoctest
julia> using Base.Experimental: @opaque

julia> @opaque (x::Int) -> 2x
(::Int64)->◌::Int64

julia> @opaque Tuple{Int}->Real x -> 2x
(::Int64)->◌::Real

julia> @opaque _->Real (x::Int) -> 2x
(::Int64)->◌::Real

julia> @opaque Tuple{Int,Int}->_ (xs...) -> sum(xs)
(::Int64, ::Int64)->◌::Int64
```
"""
macro opaque(ex)
    esc(Expr(:opaque_closure, nothing, nothing, nothing, #= allow_partial =# true, ex))
end

macro opaque(ty, ex)
    if Base.isexpr(ty, :->)
        (AT, body) = ty.args
        filter!((n)->!isa(n, LineNumberNode), body.args)
        if !Base.isexpr(body, :block) || length(body.args) != 1
            error("Opaque closure type must be specified in the form Tuple{T,U...}->RT")
        end
        RT = only(body.args)
    else
        error("Opaque closure type must be specified in the form Tuple{T,U...}->RT")
    end
    AT = (AT !== :_) ? AT : nothing
    RT = (RT !== :_) ? RT : nothing
    return esc(Expr(:opaque_closure, AT, RT, RT, #= allow_partial =# true, ex))
end

# OpaqueClosure construction from pre-inferred CodeInfo/IRCode
using Core: CodeInfo, SSAValue

function Core.OpaqueClosure(src::CodeInfo, @nospecialize env...; rettype, sig, nargs, isva=false, kwargs...)
    return generate_opaque_closure(sig, Union{}, rettype, src, nargs, isva, env...; kwargs...)
end

function generate_opaque_closure(@nospecialize(sig), @nospecialize(rt_lb), @nospecialize(rt_ub),
                                 src::CodeInfo, nargs::Int, isva::Bool, @nospecialize env...;
                                 mod::Module=@__MODULE__,
                                 lineno::Int=0,
                                 file::Union{Nothing,Symbol}=nothing,
                                 do_compile::Bool=true,
                                 isinferred::Bool=true)
    return ccall(:jl_new_opaque_closure_from_code_info, Any, (Any, Any, Any, Any, Any, Cint, Any, Cint, Cint, Any, Cint, Cint),
        sig, rt_lb, rt_ub, mod, src, lineno, file, nargs, isva, env, do_compile, isinferred)
end
