# This file is a part of Julia. License is MIT: https://julialang.org/license

# The methods that packages are expected to add to functions of Base and the Compiler.
#
# Adding any of these must not invalidate the compiler, see `invalidation_surface.jl`. When a
# package extends something that is missing here, and should be able to without this cost, add it.
# Do not remove entries to make a test pass.

module ExtensionSurface

using ..Compiler

# Stand-ins for the types that packages define: one for each supertype that has interfaces of
# its own. A signature is open to extension if it intersects one of these.
struct DownstreamStruct end
abstract type DownstreamReal <: Real end
abstract type DownstreamNumber <: Number end
abstract type DownstreamArray{T,N} <: AbstractArray{T,N} end
abstract type DownstreamDict{K,V} <: AbstractDict{K,V} end
abstract type DownstreamSet{T} <: AbstractSet{T} end
abstract type DownstreamString <: AbstractString end
abstract type DownstreamIO <: IO end
abstract type DownstreamFunction <: Function end
const Downstream = Union{DownstreamStruct, DownstreamReal, DownstreamNumber, DownstreamArray,
    DownstreamDict, DownstreamSet, DownstreamString, DownstreamIO, DownstreamFunction}
# This is not `Type{<:Downstream}`, since that includes `Type{Union{}}`.
const DownstreamType = Union{Type{DownstreamStruct}, Type{DownstreamReal}, Type{DownstreamNumber},
    Type{DownstreamArray{T,N}} where {T,N}, Type{DownstreamDict{K,V}} where {K,V},
    Type{DownstreamSet{T}} where {T}, Type{DownstreamString}, Type{DownstreamIO},
    Type{DownstreamFunction}}

const SIGNATURES = Any[]
"""
    @extensible f(::T, ::S...)

Declare that packages are known or expected to define `f` for signatures within
`(::T, ::S...)`, so that this must not invalidate the compiler. This does not mean that such
methods are supported API.
"""
macro extensible(call)
    argtype(arg) = Meta.isexpr(arg, :...) ? :(Vararg{$(argtype(arg.args[1]))}) : arg.args[end]
    sig = :(Tuple{Core.Typeof($(call.args[1])), $(map(argtype, call.args[2:end])...)})
    return esc(:(push!(SIGNATURES, $sig)))
end

## Base

# comparison and hashing
for op in (==, !=, <, <=, >, >=, isless, isequal, isapprox)
    @extensible op(::Downstream, ::Any)
    @extensible op(::Any, ::Downstream)
end
@extensible hash(::Downstream, ::Any...)

# arithmetic and ranges
for op in (+, -, *, /, \, ^, div, rem, mod, &, |, xor, :)
    @extensible op(::Downstream, ::Any...)
    @extensible op(::Any, ::Downstream)
end
for f in (!, ~, zero, one, iszero, isone, abs)
    @extensible f(::Downstream)
end
@extensible zero(::DownstreamType)
@extensible one(::DownstreamType)

# conversion and promotion
@extensible convert(::DownstreamType, ::Any)
@extensible convert(::Type{<:Union{Number,AbstractArray,AbstractDict,AbstractString}}, ::Downstream)
@extensible promote_rule(::DownstreamType, ::Type)
@extensible promote_rule(::Type, ::DownstreamType)
@extensible Base.cconvert(::Type, ::Downstream)
@extensible Base.unsafe_convert(::Type, ::Downstream)
@extensible Base.unsafe_convert(::Type, ::Base.RefValue{<:Downstream})

# iteration, indexing and collections
@extensible iterate(::Downstream, ::Any...)
@extensible Base.IteratorSize(::DownstreamType)
@extensible Base.IteratorEltype(::DownstreamType)
@extensible eltype(::DownstreamType)
@extensible getindex(::Downstream, ::Any...)
@extensible getindex(::DownstreamType, ::Any...)
@extensible setindex!(::Downstream, ::Any...)
@extensible get(::Downstream, ::Any, ::Any)
@extensible in(::Any, ::Downstream)
@extensible similar(::Downstream, ::Any...)
@extensible copyto!(::Downstream, ::Any...)
@extensible Base.IndexStyle(::DownstreamType)
@extensible Base.BroadcastStyle(::DownstreamType)
for f in (length, size, axes, isempty, firstindex, lastindex, copy, isready, haskey, isassigned,
          push!, pop!, append!, empty!, delete!, resize!, strides, pointer)
    @extensible f(::Downstream, ::Any...)
end

# properties and types
@extensible getproperty(::Downstream, ::Any)
@extensible setproperty!(::Downstream, ::Any, ::Any)
@extensible propertynames(::Downstream, ::Any...)
@extensible sizeof(::Downstream)
@extensible sizeof(::DownstreamType)

# output
for f in (show, print, summary, write)
    @extensible f(::IO, ::Downstream)
    # Whether packages may change how their types are printed is up to `show(::IO, ::Type)`,
    # even though they own the types. This is discouraged, but several packages do it.
    @extensible f(::IO, ::DownstreamType)
end
@extensible show(::IO, ::MIME, ::Downstream)
@extensible string(::Downstream)

## Compiler

struct DownstreamInterpreter <: Compiler.AbstractInterpreter end
struct DownstreamMethodTable <: Compiler.MethodTableView end
struct DownstreamCallInfo <: Compiler.CallInfo end
struct DownstreamCodeCache end

# The hooks that an external `AbstractInterpreter` may define for itself. These are the
# documented API, and the hooks that several packages rely on. They do not include every
# function that some package overrides: many of those are implementation details.
const INTERPRETER_HOOKS = Any[
    # required
    Compiler.InferenceParams, Compiler.OptimizationParams, Compiler.get_inference_world,
    Compiler.get_inference_cache, Compiler.cache_owner,
    # method lookup and code cache
    Compiler.method_table, Compiler.code_cache, Compiler.codegen_cache,
    # policy
    Compiler.may_optimize, Compiler.may_compress, Compiler.may_discard_trees,
    Compiler.bail_out_toplevel_call, Compiler.bail_out_call, Compiler.bail_out_apply,
    Compiler.infer_compilation_signature, Compiler.src_inlining_policy,
    Compiler.concrete_eval_eligible,
    # lattice
    Compiler.typeinf_lattice, Compiler.ipo_lattice, Compiler.optimizer_lattice,
    # extension of the analysis
    Compiler.add_remark!, Compiler.abstract_call_known, Compiler.abstract_call_gf_by_type,
    Compiler.finishinfer!, Compiler.finish!,
]
for hook in INTERPRETER_HOOKS
    push!(SIGNATURES, Tuple{Core.Typeof(hook), DownstreamInterpreter})
    for m in methods(hook)
        # the same signature, for the interpreter of a package
        argtypes = Any[Base.unwrap_unionall(m.sig).parameters...]
        i = findfirst(==(Compiler.AbstractInterpreter), argtypes)
        i === nothing && continue
        argtypes[i] = DownstreamInterpreter
        push!(SIGNATURES, Base.rewrap_unionall(Tuple{argtypes...}, m.sig))
    end
end

@extensible Compiler.findall(::Type, ::DownstreamMethodTable)
@extensible Compiler.findsup(::Type, ::DownstreamMethodTable)
@extensible Compiler.isoverlayed(::DownstreamMethodTable)

@extensible Compiler.add_edges_impl(::Vector{Any}, ::DownstreamCallInfo)
@extensible Compiler.nsplit_impl(::DownstreamCallInfo)
@extensible Compiler.getsplit_impl(::DownstreamCallInfo, ::Int)
@extensible Compiler.getresult_impl(::DownstreamCallInfo, ::Int)
@extensible Compiler.getedge_impl(::DownstreamCallInfo, ::Int)

# what `code_cache` returns
@extensible haskey(::DownstreamCodeCache, ::Core.MethodInstance)
@extensible get(::DownstreamCodeCache, ::Core.MethodInstance, ::Any)
@extensible getindex(::DownstreamCodeCache, ::Core.MethodInstance)
@extensible setindex!(::DownstreamCodeCache, ::Core.CodeInstance, ::Core.MethodInstance)

end # module
