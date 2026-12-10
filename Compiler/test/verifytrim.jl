# This file is a part of Julia. License is MIT: https://julialang.org/license

include("setup_Compiler.jl")

# revise: Core.include(Compiler.TrimVerifier, joinpath(@__DIR__, "../src/verifytrim.jl"))

using Test
using .Compiler: typeinf_ext_toplevel, TrimVerifier, TRIM_SAFE, TRIM_UNSAFE
using .TrimVerifier: get_verify_typeinf_trim, verify_print_error, CallMissing, CCallableMissing

function sprint(f, args...)
    return Base.sprint((io, f, args...) -> f(IOContext{IO}(io), args...), f, args...)
end

let infos = Any[]
    errors, parents = get_verify_typeinf_trim(infos)
    @test isempty(errors)
    @test isempty(parents)
end

struct ScopedTrimEnv
    value::Int
end

const scoped_trim_env = Base.ScopedValues.ScopedValue(ScopedTrimEnv(1))

function scoped_trim_read()
    return Base.ScopedValues.with(scoped_trim_env => ScopedTrimEnv(2)) do
        scoped_trim_env[].value
    end
end

let infos = typeinf_ext_toplevel(
    Any[Base.method_instance(scoped_trim_read, ())],
    [Base.get_world_counter()],
    TRIM_UNSAFE,
    false,
)[1]
    errors, _ = get_verify_typeinf_trim(infos)
    @test scoped_trim_read() == 2
    @test isempty(errors)
end

# `precompile` is reachable from `Base.__init__`, through `atexit`, so that every call
# in the rewriting of its hint has to be resolved
let infos = typeinf_ext_toplevel(
    Any[Base.method_instance(Base.hint_call_signature, (Type,))],
    [Base.get_world_counter()],
    TRIM_UNSAFE,
    false,
)[1]
    errors, _ = get_verify_typeinf_trim(infos)
    @test isempty(errors)
end

finalizer(@nospecialize(f), @nospecialize(o)) = Core.finalizer(f, o)

let infos = typeinf_ext_toplevel(Any[Core.svec(Nothing, Tuple{typeof(finalizer), typeof(identity), Any})], [Base.get_world_counter()], TRIM_UNSAFE, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    @test !isempty(errors) # unresolvable finalizer

    # the only error should be a CallMissing error for the Core.finalizer builtin
    (warn, desc) = only(errors)
    @test !warn
    @test desc isa CallMissing
    @test occursin("finalizer", desc.desc)
    repr = sprint(verify_print_error, desc, parents, warn)
    # New format uses multiline for unstable types
    @test occursin(r"^unresolved finalizer registered from statement (Core\.)?finalizer\("s, repr)
    @test occursin(r"f::Any"s, repr)
    @test occursin(r"o::Any"s, repr)
    @test occursin(r"::Nothing\n\nStacktrace:"s, repr)
    @test occursin(r"\[1\] finalizer\(f::Any, o::Any\)"s, repr)
end

# test that basic `cfunction` generation is allowed, when the dispatch target can be resolved
make_cfunction() = @cfunction(+, Float64, (Int64,Int64))
let infos = typeinf_ext_toplevel(Any[Core.svec(Ptr{Cvoid}, Tuple{typeof(make_cfunction)})], [Base.get_world_counter()], TRIM_UNSAFE, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    @test isempty(errors)
end

# use TRIM_UNSAFE to bypass verifier inside typeinf_ext_toplevel
make_cfunction_bad(@nospecialize(f::Any)) = @cfunction($f, Float64, (Int64,Int64))::Base.CFunction
let infos = typeinf_ext_toplevel(Any[Core.svec(Base.CFunction, Tuple{typeof(make_cfunction_bad), Any})], [Base.get_world_counter()], TRIM_UNSAFE, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    @test !isempty(errors) # missing cfunction

    (is_warning, desc) = only(errors)
    @test !is_warning
    @test desc isa CallMissing
    @test occursin("cfunction", desc.desc)
    repr = sprint(verify_print_error, desc, parents, is_warning)
    @test occursin(r"^unresolved cfunction from statement"s, repr)
    @test occursin(r"::Base.CFunction\n\nStacktrace:"s, repr)
    @test occursin(r"\[1\] make_cfunction_bad\(f::Any\)"s, repr)
    resize!(infos, 1)
    @test infos[1] isa Core.SimpleVector && infos[1][1] isa Type && infos[1][2] isa Type
    errors, parents = get_verify_typeinf_trim(infos)
    (warn, desc) = only(errors)
    @test !warn
    @test desc isa CCallableMissing
    @test desc.rt == Base.CFunction
    @test desc.sig == Tuple{typeof(make_cfunction_bad), Any}
    @test occursin("unresolved ccallable", desc.desc)
    repr = sprint(verify_print_error, desc, parents, warn)
    @test repr == "unresolved ccallable for Tuple{$(typeof(make_cfunction_bad)), Any} => Base.CFunction\n\n"
end

let infos = typeinf_ext_toplevel(Any[Core.svec(Base.SecretBuffer, Tuple{Type{Base.SecretBuffer}})], [Base.get_world_counter()], TRIM_UNSAFE, false)[1]
    @test length(infos) > 4
    errors, parents = get_verify_typeinf_trim(infos)
    @test isempty(errors)

    resize!(infos, 1)
    @test infos[1] isa Core.SimpleVector && infos[1][1] isa Type && infos[1][2] isa Type
    errors, parents = get_verify_typeinf_trim(infos)
    (warn, desc) = only(errors)
    @test !warn
    @test desc isa CCallableMissing
    @test desc.rt == Base.SecretBuffer
    @test desc.sig == Tuple{Type{Base.SecretBuffer}}
    @test occursin("unresolved ccallable", desc.desc)
    repr = sprint(verify_print_error, desc, parents, warn)
    @test repr == "unresolved ccallable for Tuple{Type{Base.SecretBuffer}} => Base.SecretBuffer\n\n"
end

let infos = typeinf_ext_toplevel(Any[Core.svec(Float64, Tuple{typeof(+), Int32, Int64})], [Base.get_world_counter()], TRIM_UNSAFE, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    (warn, desc) = only(errors)
    @test !warn
    @test desc isa CCallableMissing
    @test desc.rt == Int64
    @test desc.sig == Tuple{typeof(+), Int32, Int64}
    @test occursin("ccallable declared return type", desc.desc)
    repr = sprint(verify_print_error, desc, parents, warn)
    @test repr == "ccallable declared return type does not match inference for Tuple{typeof(+), Int32, Int64} => Int64\n\n"
end

let infos = typeinf_ext_toplevel(Any[Core.svec(Int64, Tuple{typeof(ifelse), Bool, Int64, UInt64})], [Base.get_world_counter()], TRIM_UNSAFE, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    (warn, desc) = only(errors)
    @test warn  # this is a warning since Union{Int64, UInt64} <: Int64 is false but not an error
    @test desc isa CCallableMissing
    @test occursin("ccallable declared return type", desc.desc)
    repr = sprint(verify_print_error, desc, parents, warn)
    @test repr == "ccallable declared return type does not match inference for Tuple{typeof(ifelse), Bool, Int64, UInt64} => Union{Int64, UInt64}\n\n"
end

let infos = typeinf_ext_toplevel(Any[Core.svec(Union{Int64,UInt64}, Tuple{typeof(ifelse), Bool, Int64, UInt64})], [Base.get_world_counter()], TRIM_SAFE, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    @test isempty(errors)
    infos = typeinf_ext_toplevel(Any[Core.svec(Real, Tuple{typeof(ifelse), Bool, Int64, UInt64})], [Base.get_world_counter()], TRIM_SAFE, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    @test isempty(errors)
end


mi = Base.method_instance(sum, (Vector{Union{Int64,Float64, Float32,UInt32}},))
let infos = typeinf_ext_toplevel(Any[mi], [Base.get_world_counter()], TRIM_UNSAFE, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    @test !isempty(errors)
end

# The argument types here are abstract, so method lookup by type would hit an assertion.
abstract_mi(f, argtypes) = Base.specialize_method(only(methods(f)), Tuple{typeof(f), argtypes...}, Core.svec())

# calls to builtins that the verifier cannot check yet are errors
for (f, argtypes, name) in Any[
    ((f, x) -> Core.invoke(f, Tuple{Any}, x), (Any, Any), "Core.invoke"),
    (f -> Core.invokelatest(f), (Any,), "Core.invokelatest"),
    ((w, f) -> Core.invoke_in_world(w, f), (UInt, Any), "Core.invoke_in_world"),
    ((w, f) -> Core._call_in_world_total(w, f), (UInt, Any), "Core._call_in_world_total"),
    ((x, f) -> Core.modifyfield!(x, :x, f, 1, :sequentially_consistent), (Any, Any), "Core.modifyfield!"),
    ((m, f) -> Core.modifyglobal!(m, :x, f, 1, :sequentially_consistent), (Any, Any), "Core.modifyglobal!"),
    ((r, f) -> Core.memoryrefmodify!(r, f, 1, :not_atomic, false), (Any, Any), "Core.memoryrefmodify!"),
]
    infos = typeinf_ext_toplevel(Any[abstract_mi(f, argtypes)], [Base.get_world_counter()], TRIM_UNSAFE, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    (warn, desc) = only(errors)
    @test !warn
    @test desc.desc == "trim verification not yet implemented for builtin `$name`"
end

# the summary after the messages, and whether only warnings were found
let infos = typeinf_ext_toplevel(Any[abstract_mi(f -> Core.invokelatest(f), (Any,))], [Base.get_world_counter()], TRIM_UNSAFE, false)[1]
    @test endswith(sprint(TrimVerifier.verify_typeinf_trim, infos, true),
                   "Trim verify finished with 1 error, 0 warnings.\n")
    @test_throws Core.TrimFailure TrimVerifier.verify_typeinf_trim(devnull, infos, false)
    infos = typeinf_ext_toplevel(Any[Core.svec(Int64, Tuple{typeof(ifelse), Bool, Int64, UInt64})], [Base.get_world_counter()], TRIM_UNSAFE, false)[1]
    @test endswith(sprint(TrimVerifier.verify_typeinf_trim, infos, false),
                   "Trim verify finished with 0 errors, 1 warning.\n")
    @test sprint(TrimVerifier.verify_typeinf_trim, Any[], false) == ""
end

# TrimVerifier (and also `collectinvokes!`) should check the implicit `Libdl.dlopen`
# call for foreign library types on first use of a `ccall` / `cglobal`
struct StaticTrimLib end
const static_trim_lib = StaticTrimLib()
const static_trim_libname = "libjulia-internal"
Base.Libc.Libdl.dlopen(::StaticTrimLib) =
    ccall(:jl_load_dynamic_library, Ptr{Cvoid}, (Ptr{UInt8}, UInt32, Cint),
          static_trim_libname, Base.Libc.Libdl.RTLD_LAZY, Cint(0))
trim_ccall_static_lib() = ccall((:jl_getpid, static_trim_lib), Int32, ())

let infos = typeinf_ext_toplevel(Any[Core.svec(Int32, Tuple{typeof(trim_ccall_static_lib)})],
                                 [Base.get_world_counter()], TRIM_UNSAFE, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    @test isempty(errors)
    # the `dlopen(::StaticTrimLib)` call the runtime makes was enqueued and compiled
    @test any(infos) do item
        item isa Core.CodeInstance || return false
        mi = item.def
        mi isa Core.MethodInstance &&
            mi.specTypes === Tuple{typeof(Base.Libc.Libdl.dlopen), StaticTrimLib}
    end
end

# verification should fail if an imprecise library type blocks dispatch resolution
global loose_trim_lib = static_trim_lib
trim_ccall_loose_lib() = ccall((:jl_getpid, loose_trim_lib), Int32, ())

let infos = typeinf_ext_toplevel(Any[Core.svec(Int32, Tuple{typeof(trim_ccall_loose_lib)})],
                                 [Base.get_world_counter()], TRIM_UNSAFE, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    (warn, desc) = only(errors)
    @test !warn
    @test desc isa CallMissing
    @test desc.desc == "unresolved dlopen for ccall / cglobal"
    repr = sprint(verify_print_error, desc, parents, warn)
    @test occursin("unresolved dlopen for ccall / cglobal", repr)
end

# `LazyLibrary` on-load callbacks are called dynamically, but `--trim` compiles every
# `LazyLibraryCallback` method, so a call through that abstract type is covered as long as
# each method has a single compileable specialization.
using .Compiler: _compileable_methods, InternalMethodTable
const LazyLibraryCallback = Base.Libc.Libdl.LazyLibraryCallback
struct TrimOnLoad <: LazyLibraryCallback end
(::TrimOnLoad)() = nothing
# keep the invocation a dynamic call regardless of how many callbacks are defined in this
# session (otherwise inference may union-split it), as for the open-ended set in real code
module TrimOnLoadCaller
    Base.Experimental.@max_methods 1
    global trim_on_load::Core.LazyLibraryCallback
    trim_invoke_on_load() = ((trim_on_load::Core.LazyLibraryCallback)(); nothing)
end
TrimOnLoadCaller.trim_on_load = TrimOnLoad()
const trim_invoke_on_load = TrimOnLoadCaller.trim_invoke_on_load

# the roots that `--trim` adds for all `LazyLibraryCallback`s
function trim_on_load_roots()
    world = Base.get_world_counter()
    matches = _compileable_methods(InternalMethodTable(world), LazyLibraryCallback)
    roots = Any[mi for (_, mi) in matches if mi !== nothing]
    push!(roots, Core.svec(Nothing, Tuple{typeof(trim_invoke_on_load)}))
    return roots
end

# errors at the callback invocation in `trim_invoke_on_load` (other roots, such as stdlib
# callbacks loading their libraries, rely on overrides that `--trim` builds add)
function trim_on_load_errors(roots)
    infos = typeinf_ext_toplevel(roots, [Base.get_world_counter()], TRIM_UNSAFE, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    return filter(errors) do (warn, desc)
        desc isa CallMissing && Compiler.get_ci_mi(desc.codeinst).def.name === :trim_invoke_on_load
    end
end

let roots = trim_on_load_roots()
    @test any(mi -> mi isa Core.MethodInstance && mi.specTypes === Tuple{TrimOnLoad}, roots)
    @test isempty(trim_on_load_errors(roots))
end

# dispatch specializes a callback on its type, even with `@nospecialize`, so a callback
# method for a non-concrete type has no single specialization to compile
struct ParametricTrimOnLoad{T} <: LazyLibraryCallback end
(@nospecialize(cb::ParametricTrimOnLoad))() = nothing

let roots = trim_on_load_roots()
    @test !any(mi -> mi isa Core.MethodInstance && mi.def.sig === Tuple{ParametricTrimOnLoad}, roots)
    (warn, desc) = only(trim_on_load_errors(roots))
    @test !warn
    @test startswith(desc.desc, "unresolved LazyLibrary on-load callback")
    # names the callback method that has no single specialization
    @test occursin("ParametricTrimOnLoad", desc.desc)
    @test !occursin("(::TrimOnLoad)", desc.desc)
end
