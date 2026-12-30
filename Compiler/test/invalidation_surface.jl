# This file is a part of Julia. License is MIT: https://julialang.org/license

# Check that the methods that packages are expected to add (`extension_surface.jl`) cannot
# invalidate the compiler.
#
# Defining some methods and looking for invalidations only covers those methods, and only the
# copy of the compiler that happens to be in the cache. Sessions infer other copies: when
# something did invalidate the compiler, and for each external `AbstractInterpreter`. So infer
# the compiler from scratch, with a cache owner of its own, and look at which method lookups
# the result depends on. None of them may intersect the surface.
#
# `invalidation.jl` runs this in a new process: when a function already has methods from
# several packages, inference gives up on calls that match all of them, which hides the lookup.

include("setup_Compiler.jl")
include("extension_surface.jl")

using Test
using .ExtensionSurface: SIGNATURES, INTERPRETER_HOOKS

const Host = Base.Compiler

struct SurfaceOwner end
struct SurfaceInterp <: Host.AbstractInterpreter
    world::UInt
    inf_cache::Host.InferenceCache
end
Host.InferenceParams(::SurfaceInterp) = Host.InferenceParams()
Host.OptimizationParams(::SurfaceInterp) = Host.OptimizationParams()
Host.get_inference_world(interp::SurfaceInterp) = interp.world
Host.get_inference_cache(interp::SurfaceInterp) = interp.inf_cache
Host.cache_owner(::SurfaceInterp) = SurfaceOwner()

# An external interpreter that defines all hooks, such that inference does not know anything
# about what they return. It has a parameter, since then the compiler also cannot rely on the
# interpreter type being concrete.
struct ExternalInterpreter{T} <: Compiler.AbstractInterpreter
    result::Any
end
for hook in INTERPRETER_HOOKS, m in methods(hook)
    argtypes = Any[Base.unwrap_unionall(m.sig).parameters[2:end]...]
    local i = findfirst(==(Compiler.AbstractInterpreter), argtypes)
    (i === nothing || m.sig isa UnionAll) && continue
    argtypes[i] = ExternalInterpreter
    args = [Symbol(:arg, j) for j in eachindex(argtypes)]
    @eval (::$(Core.Typeof(hook)))($((:($a::$t) for (a, t) in zip(args, argtypes))...)) = $(args[i]).result
end
for hook in (Compiler.InferenceParams, Compiler.OptimizationParams, Compiler.get_inference_world,
             Compiler.get_inference_cache, Compiler.cache_owner)
    @eval (::$(Core.Typeof(hook)))(interp::ExternalInterpreter) = interp.result
end
struct ExternalMethodTable <: Compiler.MethodTableView
    result::Any
end
Compiler.method_table(interp::ExternalInterpreter) = ExternalMethodTable(interp.result)
Compiler.findall(@nospecialize(sig::Type), table::ExternalMethodTable; limit::Int=-1, include_ambiguous::Bool=false) = table.result
Compiler.findsup(@nospecialize(sig::Type), table::ExternalMethodTable) = table.result
Compiler.isoverlayed(table::ExternalMethodTable) = table.result
struct ExternalCodeCache
    result::Any
end
Compiler.code_cache(interp::ExternalInterpreter) = ExternalCodeCache(interp.result)
Compiler.code_cache(interp::ExternalInterpreter, ::Compiler.WorldRange) = ExternalCodeCache(interp.result)
Base.haskey(cache::ExternalCodeCache, ::Core.MethodInstance) = cache.result
Base.get(cache::ExternalCodeCache, ::Core.MethodInstance, @nospecialize(default)) = cache.result
Base.getindex(cache::ExternalCodeCache, ::Core.MethodInstance) = cache.result
Base.setindex!(cache::ExternalCodeCache, ::Core.CodeInstance, ::Core.MethodInstance) = cache.result

in_compiler(mod::Module) =
    mod === Compiler || (parentmodule(mod) !== mod && in_compiler(parentmodule(mod)))

# Printing calls methods for the type of the stream and of all values, so skip it.
is_printing(@nospecialize(sig)) = any(Base.unwrap_unionall(sig).parameters) do @nospecialize(param)
    return param isa Type && param !== Any && param !== Union{} && param <: IO
end
# Default constructors convert arguments of any type, but the compiler does not rely on that.
is_untyped_constructor(@nospecialize(sig)) =
    Base.unwrap_unionall(sig).parameters[1] <: Type && Any in Base.unwrap_unionall(sig).parameters

# The code of the compiler that is compiled in this process, which is what is in the system
# image. This covers the code that is not specific to an interpreter.
function compiled_specializations()
    compiled = Core.MethodInstance[]
    Base.visit(Core.methodtable) do m
        m isa Method && in_compiler(parentmodule(m)) && parentmodule(m) !== Compiler.IRShow || return true
        for mi in Base.specializations(m)
            codeinst = isdefined(mi, :cache) ? mi.cache : nothing
            while codeinst !== nothing
                if codeinst.owner === nothing && codeinst.invoke !== C_NULL
                    is_printing(mi.specTypes) || is_untyped_constructor(mi.specTypes) || push!(compiled, mi)
                    break
                end
                codeinst = isdefined(codeinst, :next) ? codeinst.next : nothing
            end
        end
        return true
    end
    return compiled
end
const COMPILED = compiled_specializations() # before anything else in this file is compiled

# Infer `m` even if a more specific method exists for `sig`: a package may define a hook and
# still call the default with `@invoke`.
function infer_method(m::Method, @nospecialize(sig))
    (sig, sparams) = ccall(:jl_type_intersection_with_env, Any, (Any, Any), sig, m.sig)::Core.SimpleVector
    sig === Union{} && return
    interp = SurfaceInterp(Base.get_world_counter(), Host.InferenceCache())
    mi = Host.specialize_method(m, sig, sparams)
    Host.typeinf_ext_toplevel(interp, mi, Host.SOURCE_MODE_NOT_REQUIRED)
    return
end

# Infer the methods of the compiler that take an interpreter, or some state that belongs to
# one, for an interpreter of type `I`. All of these arguments belong to the same interpreter.
const INTERPRETER_STATES = (Compiler.InferenceState, Compiler.IRInterpretationState,
                            Compiler.OptimizationState, Compiler.InliningState)
const AnyInterpreterState = Union{Compiler.AbstractInterpreter, INTERPRETER_STATES...,
                                  Vector{<:Compiler.AbsIntState}}
is_interpreter_state(@nospecialize(t)) = t !== Union{} && t <: AnyInterpreterState
function infer_compiler(I)
    I_state = isconcretetype(I) ?
        Union{I, (S{I} for S in INTERPRETER_STATES)..., Vector{Compiler.AbsIntState{I}}} :
        Union{I, (S{<:I} for S in INTERPRETER_STATES)..., Vector{Compiler.AbsIntState{J}} where J<:I}
    Base.visit(Core.methodtable) do m
        m isa Method && in_compiler(parentmodule(m)) || return true
        argtypes = Any[]
        for param in Base.unwrap_unionall(m.sig).parameters
            Base.isvarargtype(param) && (push!(argtypes, Vararg); break)
            argtype = Base.rewrap_unionall(param isa TypeVar ? param.ub : param, m.sig)
            argtype === IO && return true
            alternatives = Base.uniontypes(argtype)
            push!(argtypes, any(is_interpreter_state, alternatives) ?
                Union{I_state, filter(!is_interpreter_state, alternatives)...} : Any)
        end
        any(argtype -> argtype !== Any && argtype !== Vararg, argtypes) && infer_method(m, Tuple{argtypes...})
        return true
    end
end

# The signatures of the method lookups that `codeinst` depends on
function method_lookups(codeinst::Core.CodeInstance)
    lookups = Any[]
    edges = codeinst.edges
    i = 1
    while i <= length(edges)
        edge = edges[i]
        if edge isa Int                     # n, sig, targets...
            push!(lookups, edges[i+1])
            i += 2 + abs(edge)
        elseif edge isa Type                # sig, method table (missing method) or `invoke` target
            edges[i+1] isa Core.MethodTable && push!(lookups, edge)
            i += 2
        else
            edge isa Core.CodeInstance && (edge = edge.def)
            edge isa Core.MethodInstance && push!(lookups, edge.specTypes)
            i += 1
        end
    end
    return lookups
end

is_extensible(@nospecialize(sig)) = any(@nospecialize(ext) -> Base.hasintersect(sig, ext), SIGNATURES)

# All lookups in the inferred code that a package may affect, with the methods that do them
function exposed_lookups()
    callers = IdDict{Any,Set{Method}}()
    Base.visit(Core.methodtable) do m
        m isa Method || return true
        for mi in Base.specializations(m)
            codeinst = isdefined(mi, :cache) ? mi.cache : nothing
            while codeinst !== nothing
                if codeinst.owner === SurfaceOwner()
                    for sig in method_lookups(codeinst)
                        haskey(callers, sig) || (callers[sig] = Set{Method}())
                        push!(callers[sig], m)
                    end
                end
                codeinst = isdefined(codeinst, :next) ? codeinst.next : nothing
            end
        end
        return true
    end
    return filter!(lookup -> is_extensible(lookup.first), callers)
end

@testset "extension surface" begin
    infer_compiler(Compiler.NativeInterpreter)
    infer_compiler(ExternalInterpreter)
    for mi in COMPILED
        infer_method(mi.def, mi.specTypes)
    end
    for (sig, callers) in exposed_lookups()
        @error "Packages can invalidate the compiler by extending a function that it calls" call=sig callers
        @test false
    end
    # make sure that the check finds something if there is anything to find
    @test is_extensible(Tuple{typeof(!=), Any, Int})
    @test !is_extensible(Tuple{typeof(!=), Int, Int})
    @test is_extensible(Tuple{typeof(Compiler.cache_owner), Compiler.AbstractInterpreter})
    @test !is_extensible(Tuple{typeof(Compiler.cache_owner), Compiler.NativeInterpreter})
end
