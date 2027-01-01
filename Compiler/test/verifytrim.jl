# This file is a part of Julia. License is MIT: https://julialang.org/license

include("setup_Compiler.jl")

# revise: Core.include(Compiler.TrimVerifier, joinpath(@__DIR__, "../src/verifytrim.jl"))

using Test
using .Compiler: typeinf_ext_toplevel, TrimVerifier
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
    true,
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
    true,
    false,
)[1]
    errors, _ = get_verify_typeinf_trim(infos)
    @test isempty(errors)
end

finalizer(@nospecialize(f), @nospecialize(o)) = Core.finalizer(f, o)

let infos = typeinf_ext_toplevel(Any[Core.svec(Nothing, Tuple{typeof(finalizer), typeof(identity), Any})], [Base.get_world_counter()], true, false)[1]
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

# global accesses are printed as they appear in the source, not as the `Core.BindingPartition`s
# and `Core.*_partition` builtins that the optimizer replaces them with
module TrimGlobals
module Other
    global counter::Any = 1
end
using .Other: counter
global x::Any = 1
global n::Int = 1
const ref = Ref{Any}(1)
read_local() = x + 1
read_qualified() = Other.counter + 1
read_imported() = counter + 1
read_undefined() = undefined_global + 1
read_const() = ref[] + 1
call_global() = x(1)
modify() = modifyglobal!(TrimGlobals, :x, +, 1, :monotonic)
read_acquire() = getglobal(TrimGlobals, :x, :acquire)
isdef() = isdefinedglobal(Other, :counter)
set(@nospecialize v) = setglobal!(TrimGlobals, :x, v, :monotonic)
swap(@nospecialize v) = swapglobal!(TrimGlobals, :x, v)
replace(@nospecialize v) = replaceglobal!(TrimGlobals, :x, 1, v)
setonce(@nospecialize v) = setglobalonce!(TrimGlobals, :x, v)
@noinline combine(a, b) = a + b
modify_invoke() = modifyglobal!(TrimGlobals, :n, combine, 1) # an `:invoke_modify`
end

function trim_infos(f)
    sig = Tuple{typeof(f), fieldtypes(only(methods(f)).sig)[2:end]...}
    return typeinf_ext_toplevel(Any[Core.svec(Any, sig)], [Base.get_world_counter()], true, false)[1]
end

let M = string(TrimGlobals)
    for (f, expected) in (
            (TrimGlobals.read_local, "unresolved call from statement +(\n  $M.x::Any,\n  1::$Int\n)::Any\n"),
            (TrimGlobals.read_qualified, "+(\n  $M.Other.counter::Any,"),
            (TrimGlobals.read_imported, ".counter::Any,"),
            (TrimGlobals.read_undefined, "+(\n  $M.undefined_global::Any,"),
            (TrimGlobals.read_const, "($M.ref::Base.RefValue{Any}).x::Any"),
            (TrimGlobals.call_global, "($M.x::Any)(1::$Int)::Any"),
            (TrimGlobals.modify, "`Core.modifyglobal!` from statement modifyglobal!($M::Module, :x::Symbol, +::typeof(+), 1::$Int, :monotonic::Symbol)"))
        errors, parents = get_verify_typeinf_trim(trim_infos(f))
        reprs = String[sprint(verify_print_error, desc, parents, warn) for (warn, desc) in errors if desc isa CallMissing]
        @test any(contains(expected), reprs)
        @test !any(contains(r"BindingPartition|_partition|QuoteNode"), reprs)
    end

    # accesses that do not cause an error themselves, but may be printed as an argument
    for (f, expected) in (
            (TrimGlobals.read_acquire, "getglobal($M::Module, :x::Symbol, :acquire::Symbol)::Any"),
            (TrimGlobals.isdef, "isdefinedglobal($M.Other::Module, :counter::Symbol)::Bool"),
            (TrimGlobals.set, "setglobal!("),
            (TrimGlobals.swap, "swapglobal!("),
            (TrimGlobals.replace, "replaceglobal!("),
            (TrimGlobals.setonce, "setglobalonce!("),
            (TrimGlobals.modify_invoke, "modifyglobal!($M::Module, :n::Symbol, $M.combine::"))
        ci, src = only((infos[i], infos[i+1]) for infos in (trim_infos(f),) for i in eachindex(infos)
                       if infos[i] isa Core.CodeInstance && Compiler.get_ci_mi(infos[i]).def.name === nameof(f))
        sptypes = Compiler.sptypes_from_meth_instance(Compiler.get_ci_mi(ci))
        reprs = String[sprint(TrimVerifier.verify_print_stmt, src, sptypes, i) for i in eachindex(src.code)
                       if Meta.isexpr(src.code[i], (:call, :invoke_modify))]
        @test any(contains(expected), reprs)
        @test !any(contains(r"BindingPartition|_partition|QuoteNode"), reprs)
    end
end

# statements are printed as the source that they were lowered from
module TrimSource
struct Loose; a; end
mutable struct Mut; f::Function; end
# enough methods that a call with an unknown argument is not resolved
for T in (Int, String, Symbol, Char, Float64)
    @eval kwf(x::$T; scale::Int=1) = x
end
splatted(xs...) = xs
global lib::Any = "lib"
field(l::Loose) = l.a + 1
field_atomic(m::Mut, l::Loose) = getfield(l, :a, :not_atomic) + 1
callee(m::Mut) = m.f(1)
callee_call(l::Loose) = typeof(l.a)(1)
index(v::Vector{Any}, i::Int) = @inbounds v[i] + 1
index_field(r::Base.RefValue{Vector{Any}}) = @inbounds r[][1] + 1
kwcall(l::Loose) = kwf(l.a; scale=2)
kwcall_dynamic(l::Loose) = kwf(l.a; scale=l.a)
kwcall_splat(l::Loose) = kwf(1; l.a...)
namedtuple(l::Loose) = merge((; x=l.a), (; y=1))
splat(l::Loose, v::Vector{Any}) = splatted(l.a, v...)
type_params(T::Type, n::Int) = Vector{T}(undef, n)
loop(l::Loose) = (x = 0; for i in 1:3; x += l.a; end; x)
exception(l::Loose) = try; error(l.a); catch e; e == 1; end
captured(l::Loose) = (() -> l.a + 1)()
boxed() = (n = 0; f = () -> (n += 1); f(); n)
cfunc(m::Mut) = @cfunction($(m.f), Int, (Int, Ptr{Cvoid}))
ccall_lib() = ccall((:foo, lib), Int, ())
ccall_disallowed() = ccall(:jl_apply, Any, (Any,), 1)
end

let M = string(TrimSource)
    for (f, expected) in (
            (TrimSource.field, "+(\n  l.a::Any,\n  1::$Int\n)::Any\n"),
            (TrimSource.field_atomic, "getfield(l::$M.Loose, :a::Symbol, :not_atomic::Symbol)::Any"),
            (TrimSource.callee, "from statement (m.f::Function)(1::$Int)::Any\n"),
            (TrimSource.callee_call, "(typeof(\n  l.a::Any\n)::DataType)(1::$Int)::Any"),
            (TrimSource.index, "\n  v[i]::Any,"),
            (TrimSource.index_field, "\n  (r.x::Vector{Any})[1]::Any,"),
            (TrimSource.kwcall, "$M.kwf(\n  l.a::Any;\n  scale = 2::$Int\n)::Any"),
            (TrimSource.kwcall_dynamic, "$M.kwf(\n  l.a::Any;\n  scale = l.a::Any\n)::Any"),
            (TrimSource.kwcall_splat, "$M.kwf(\n  1::$Int;\n  merge(\n    NamedTuple()::@NamedTuple{},\n    l.a::Any\n  )::Any...\n)::$Int"),
            (TrimSource.namedtuple, "merge(\n  (;\n    x = l.a::Any\n  )::NamedTuple{(:x,)"),
            (TrimSource.splat, "$M.splatted(\n  l.a::Any,\n  v::Vector{Any}...\n)::"),
            (TrimSource.type_params, "(Vector{T}::Type{Vector{T}} where T)($M.undef::UndefInitializer, n::$Int)"),
            (TrimSource.loop, "+(\n  (unknown intermediate)::Any,\n  l.a::Any\n)::Any"),
            (TrimSource.exception, "(caught exception)::Any"),
            (TrimSource.captured, "l.a::Any" => "(l::$M.Loose).a::Any"),
            (TrimSource.boxed, "(n::Core.Box).contents::Any"),
            (TrimSource.cfunc, "from statement @cfunction(m.f::Function, $Int, ($Int, Ptr{Nothing},))::Base.CFunction\n"),
            (TrimSource.ccall_lib, "from statement ccall((:foo, $M.lib::Any), …)::$Int\n"),
            (TrimSource.ccall_disallowed, "from statement ccall(:jl_apply, …)::Any\n"))
        errors, parents = get_verify_typeinf_trim(trim_infos(f))
        reprs = String[first(split(sprint(verify_print_error, desc, parents, warn), "\nStacktrace:"))
                       for (warn, desc) in errors if desc isa CallMissing]
        @testset "$f" begin
            @test any(repr -> any(s -> occursin(s, repr), expected isa Pair ? expected : (expected,)), reprs)
            @test !any(contains(r"φ|Expr\(|%\d|_\d+\b|kwcall|_apply_iterate|memoryref|boundscheck|#self#"), reprs)
        end
    end
end

# test that basic `cfunction` generation is allowed, when the dispatch target can be resolved
make_cfunction() = @cfunction(+, Float64, (Int64,Int64))
let infos = typeinf_ext_toplevel(Any[Core.svec(Ptr{Cvoid}, Tuple{typeof(make_cfunction)})], [Base.get_world_counter()], true, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    @test isempty(errors)
end

make_cfunction_bad(@nospecialize(f::Any)) = @cfunction($f, Float64, (Int64,Int64))::Base.CFunction
let infos = typeinf_ext_toplevel(Any[Core.svec(Base.CFunction, Tuple{typeof(make_cfunction_bad), Any})], [Base.get_world_counter()], true, false)[1]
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

let infos = typeinf_ext_toplevel(Any[Core.svec(Base.SecretBuffer, Tuple{Type{Base.SecretBuffer}})], [Base.get_world_counter()], true, false)[1]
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

let infos = typeinf_ext_toplevel(Any[Core.svec(Float64, Tuple{typeof(+), Int32, Int64})], [Base.get_world_counter()], true, false)[1]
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

let infos = typeinf_ext_toplevel(Any[Core.svec(Int64, Tuple{typeof(ifelse), Bool, Int64, UInt64})], [Base.get_world_counter()], true, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    (warn, desc) = only(errors)
    @test warn  # this is a warning since Union{Int64, UInt64} <: Int64 is false but not an error
    @test desc isa CCallableMissing
    @test occursin("ccallable declared return type", desc.desc)
    repr = sprint(verify_print_error, desc, parents, warn)
    @test repr == "ccallable declared return type does not match inference for Tuple{typeof(ifelse), Bool, Int64, UInt64} => Union{Int64, UInt64}\n\n"
end

let infos = typeinf_ext_toplevel(Any[Core.svec(Union{Int64,UInt64}, Tuple{typeof(ifelse), Bool, Int64, UInt64})], [Base.get_world_counter()], true, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    @test isempty(errors)
    infos = typeinf_ext_toplevel(Any[Core.svec(Real, Tuple{typeof(ifelse), Bool, Int64, UInt64})], [Base.get_world_counter()], true, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    @test isempty(errors)
end


mi = Base.method_instance(sum, (Vector{Union{Int64,Float64, Float32,UInt32}},))
let infos = typeinf_ext_toplevel(Any[mi], [Base.get_world_counter()], true, false)[1]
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
    infos = typeinf_ext_toplevel(Any[abstract_mi(f, argtypes)], [Base.get_world_counter()], true, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    (warn, desc) = only(errors)
    @test !warn
    @test desc.desc == "trim verification not yet implemented for builtin `$name`"
end

# the summary after the messages, and whether only warnings were found
let infos = typeinf_ext_toplevel(Any[abstract_mi(f -> Core.invokelatest(f), (Any,))], [Base.get_world_counter()], true, false)[1]
    @test endswith(sprint(TrimVerifier.verify_typeinf_trim, infos, true),
                   "Trim verify finished with 1 error, 0 warnings.\n")
    @test_throws Core.TrimFailure TrimVerifier.verify_typeinf_trim(devnull, infos, false)
    infos = typeinf_ext_toplevel(Any[Core.svec(Int64, Tuple{typeof(ifelse), Bool, Int64, UInt64})], [Base.get_world_counter()], true, false)[1]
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
                                 [Base.get_world_counter()], true, false)[1]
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
trim_cglobal_loose_lib() = cglobal((:jl_n_threads, loose_trim_lib))

for (f, rt, head) in ((trim_ccall_loose_lib, Int32, "ccall"), (trim_cglobal_loose_lib, Ptr{Cvoid}, "cglobal"))
    infos = typeinf_ext_toplevel(Any[Core.svec(rt, Tuple{typeof(f)})],
                                 [Base.get_world_counter()], true, false)[1]
    errors, parents = get_verify_typeinf_trim(infos)
    (warn, desc) = only(errors)
    @test !warn
    @test desc isa CallMissing
    @test desc.desc == "unresolved dlopen for ccall / cglobal"
    repr = sprint(verify_print_error, desc, parents, warn)
    @test occursin("unresolved dlopen for ccall / cglobal", repr)
    @test occursin(head * "(", repr)
end

# a non-constant library is fine if its type resolves the `dlopen`, as is a non-constant name
global typed_trim_lib::StaticTrimLib = static_trim_lib
trim_ccall_typed_lib() = ccall((:jl_getpid, typed_trim_lib), Int32, ())
global trim_libname::String = static_trim_libname
trim_ccall_named_lib() = ccall((:jl_getpid, trim_libname), Int32, ())
global trim_symname::Symbol = :jl_getpid
trim_ccall_loose_name() = ccall((trim_symname, static_trim_libname), Int32, ())

for f in (trim_ccall_typed_lib, trim_ccall_named_lib, trim_ccall_loose_name)
    infos = typeinf_ext_toplevel(Any[Core.svec(Int32, Tuple{typeof(f)})],
                                 [Base.get_world_counter()], true, false)[1]
    errors, _ = get_verify_typeinf_trim(infos)
    @test isempty(errors)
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
    infos = typeinf_ext_toplevel(roots, [Base.get_world_counter()], true, false)[1]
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

# the foreign symbol references of the code of an image
const record_bundled_lib = Base.Libc.Libdl.LazyLibrary(
    Base.Libc.Libdl.BundledLazyLibraryPath("libtrimrecord.so"))
record_bundled() = ccall((:trim_record_f, record_bundled_lib), Cint, ()) +
                   ccall((:trim_record_f, record_bundled_lib), Cint, ())
record_named() = ccall((:trim_record_g, :libtrimrecord), Cint, ())
record_unnamed() = ccall(:trim_record_n, Cint, ())
record_cglobal() = cglobal((:trim_record_v, record_bundled_lib))
global record_libname::String = "libtrimrecord"
record_typed_name() = ccall((:trim_record_h, record_libname), Cint, ())
global record_lazy_lib::Base.Libc.Libdl.LazyLibrary = record_bundled_lib
record_typed_lib() = ccall((:trim_record_t, record_lazy_lib), Cint, ())
module RecordLibs
global imported_lib::String = "libtrimrecord"
end
using .RecordLibs: imported_lib
record_imported_lib() = ccall((:trim_record_u, imported_lib), Cint, ())
record_runtime() = ccall(:jl_get_current_task, Any, ())
record_public() = cglobal(:jl_n_threads)
record_executable() = cglobal(:jl_get_pgcstack_static)
record_default() = ccall((trim_symname,), Cint, ())
record_llvmcall(x::Int64) = ccall("llvm.ctpop.i64", llvmcall, Int64, (Int64,), x)
record_extern() = ccall("extern trim_record_e", llvmcall, Cint, ())
record_pointer(p::Ptr{Cvoid}) = ccall(p, Cint, ())
@inline record_inlined() = ccall((:trim_record_i, :libtrimrecord), Cint, ())
record_inlined_twice() = record_inlined() + record_inlined()
record_inlined_once() = record_inlined()

let infos = typeinf_ext_toplevel(Any[Core.svec(Cint, Tuple{typeof(record_bundled)}),
                                     Core.svec(Cint, Tuple{typeof(record_named)}),
                                     Core.svec(Cint, Tuple{typeof(record_unnamed)}),
                                     Core.svec(Ptr{Cvoid}, Tuple{typeof(record_cglobal)}),
                                     Core.svec(Cint, Tuple{typeof(record_typed_name)}),
                                     Core.svec(Cint, Tuple{typeof(record_typed_lib)}),
                                     Core.svec(Cint, Tuple{typeof(record_imported_lib)}),
                                     Core.svec(Int32, Tuple{typeof(trim_ccall_loose_name)}),
                                     Core.svec(Any, Tuple{typeof(record_runtime)}),
                                     Core.svec(Ptr{Cvoid}, Tuple{typeof(record_public)}),
                                     Core.svec(Ptr{Cvoid}, Tuple{typeof(record_executable)}),
                                     Core.svec(Cint, Tuple{typeof(record_default)}),
                                     Core.svec(Int64, Tuple{typeof(record_llvmcall), Int64}),
                                     Core.svec(Cint, Tuple{typeof(record_extern)}),
                                     Core.svec(Cint, Tuple{typeof(record_pointer), Ptr{Cvoid}}),
                                     Core.svec(Cint, Tuple{typeof(record_inlined_twice)}),
                                     Core.svec(Cint, Tuple{typeof(record_inlined_once)})],
                                 [Base.get_world_counter()], true, false)[1]
    code = Compiler.ImageCode(infos, Any[], Any[], false)
    calls = Compiler.foreign_calls(code)
    ids = collect(keys(calls))
    ids_in(f) = filter(id -> id.owner.sig <: Tuple{typeof(f), Vararg}, ids)
    ids_of(symbol) = [id for (id, sym) in calls if sym.symbol === symbol]
    info_of(id) = calls[id]
    sym_of(symbol) = info_of(only(ids_of(symbol)))
    # each `ccall` of a method has its own ID
    f = ids_of(:trim_record_f)
    @test length(f) == 2 && f[1].owner === f[2].owner && f[1].k != f[2].k
    for (id, sym) in calls
        stmts = [x for src in infos if src isa Core.CodeInfo for x in src.code if Compiler.foreign_call_id(x) === id]
        @test !isempty(stmts)
        @test all(x -> Meta.isexpr(x, sym.kind === :cglobal ? :foreignglobal : :foreigncall), stmts)
    end
    # the statements with the ID of an inlined `ccall` are one `ccall`
    @test only(ids_in(record_inlined)) === Compiler.ForeignCallID(only(methods(record_inlined)), 1)
    @test isempty(ids_in(record_inlined_twice)) && isempty(ids_in(record_inlined_once))
    @test sym_of(:trim_record_v).kind === :cglobal
    @test sym_of(:trim_record_v).library === Core.Const(record_bundled_lib)
    # a library name is a `String`
    @test sym_of(:trim_record_g).library === Core.Const("libtrimrecord")
    # Keep the known parts of a reference even when it cannot be fully resolved.
    info(f) = info_of(only(ids_in(f)))
    # a library read from a global is that global, defined where it is imported from
    @test info(record_typed_name) ===
          Compiler.ForeignCallInfo(:ccall, false, :trim_record_h, GlobalRef(@__MODULE__, :record_libname))
    @test info(record_typed_lib).library === GlobalRef(@__MODULE__, :record_lazy_lib)
    @test info(record_imported_lib).library === GlobalRef(RecordLibs, :imported_lib)
    @test info(trim_ccall_loose_name) === Compiler.ForeignCallInfo(:ccall, false, nothing, Core.Const(static_trim_libname))
    # Unqualified references use Julia's lookup, even when the name is unknown.
    RuntimeLibrary = Compiler.JuliaRuntimeLibrary
    @test sym_of(:trim_record_n).library === RuntimeLibrary(:default)
    @test info(record_default) === Compiler.ForeignCallInfo(:ccall, false, nothing, RuntimeLibrary(:default))
    @test info(record_runtime).symbol === :jl_get_current_task
    @test info(record_runtime).library === RuntimeLibrary(:libjulia_internal)
    @test info(record_public).library === RuntimeLibrary(:libjulia)
    if !Sys.iswindows() && !Sys.isapple() # JULIA_DEFINE_FAST_TLS
        @test info(record_executable).library === RuntimeLibrary(:executable)
    end
    # an llvmcall is listed with the name LLVM links, and no library
    @test info(record_llvmcall) === Compiler.ForeignCallInfo(:llvmcall, false, Symbol("llvm.ctpop.i64"), nothing)
    @test info(record_extern) === Compiler.ForeignCallInfo(:llvmcall, false, :trim_record_e, nothing)
    # a call through a pointer is listed, with no symbol or library
    @test info(record_pointer) === Compiler.ForeignCallInfo(:ccall, true, nothing, nothing)
    invalid = Compiler.ForeignCallID(f[1].owner, 10^6)

    # Check link policies before emitting any native code.
    LinkPolicy = Compiler.LinkPolicy
    validate(policy) = Compiler.validate_link_policy(Compiler.foreign_calls(code), policy)
    dynamic = LinkPolicy(:dynamic)
    v = only(ids_of(:trim_record_v))
    redirect = LinkPolicy(:static, :trim_record_f)
    runtime_name = only(ids_in(trim_ccall_loose_name))
    lazy = LinkPolicy(:lazy)
    @test validate([runtime_name => lazy]) === nothing
    for policy in (lazy, redirect, dynamic)
        @test_throws ArgumentError "not a foreign call" validate([invalid => policy])
    end
    @test_throws ArgumentError "same foreign call twice" validate([f[1] => dynamic, f[1] => LinkPolicy(:static)])
    for g in (record_llvmcall, record_extern), policy in (lazy, dynamic)
        @test_throws ArgumentError "linked by LLVM" validate([only(ids_in(g)) => policy])
    end
    for policy in (lazy, dynamic)
        @test_throws ArgumentError "through a pointer" validate([only(ids_in(record_pointer)) => policy])
    end
    @test_throws ArgumentError "both `:dynamic` and `:static`" validate([f[1] => dynamic, v => redirect])
    @test_throws ArgumentError "symbol is only known at runtime" validate([runtime_name => dynamic])
    @test_throws ArgumentError "link mode must be" LinkPolicy(:eager)
    @test_throws ArgumentError "cannot redirect" LinkPolicy(:lazy, :trim_record_g)
end

# the foreign calls of the code that only `LazyLibrary` on-load callbacks reach are marked
abstract type LibCallback <: Base.Libc.Libdl.LazyLibraryCallback end
struct LibInit <: LibCallback end
@noinline lib_setup() = ccall((:trim_lib_setup, record_bundled_lib), Cint, ())
@noinline lib_version() = ccall((:trim_lib_version, record_bundled_lib), Cint, ())
(::LibInit)() = lib_setup() + lib_version()
# as Libdl does when it opens a library: a call of some callback, which inference leaves alone
# even though only one method matches
@noinline open_lib(@nospecialize(cb)) = (cb isa LibCallback && cb(); nothing)
const lib_callback = Ref{Any}(LibInit())
use_lib() = (open_lib(lib_callback[]); lib_version())

let (infos, cis, callback_cis) = typeinf_ext_toplevel(
        Any[Core.svec(Cint, Tuple{typeof(use_lib)})], [Base.get_world_counter()], true, false;
        callbacks = Any[Base.method_instance(LibInit(), ())])
    # the callback is compiled
    @test any(ci -> Compiler.get_ci_mi(ci).specTypes === Tuple{LibInit}, callback_cis)
    calls = Compiler.foreign_calls(Compiler.ImageCode(infos, cis, Any[], false, callback_cis))
    sym_of(symbol) = only(info for (_, info) in calls if info.symbol === symbol)
    @test sym_of(:trim_lib_setup).in_callback
    @test !sym_of(:trim_lib_version).in_callback # also called by `use_lib`
end
