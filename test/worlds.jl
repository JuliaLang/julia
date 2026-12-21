# This file is a part of Julia. License is MIT: https://julialang.org/license

# tests for accurate updating of method tables

using Base: get_world_counter, tls_world_age
@test typemax(UInt) > get_world_counter() == tls_world_age() > 0

# issue #58013
@test_throws ArgumentError invokelatest()

# test simple method replacement
begin
    g265a() = f265a(0)
    f265a(x::Any) = 1
    @test g265a() == 1
    @test Base.return_types(g265a, ()) == Any[Int]
    @test Core.Compiler.return_type(g265a, Tuple{}) == Int

    f265a(x::Any) = 2.0
    @test g265a() == 2.0

    @test Base.return_types(g265a, ()) == Any[Float64]
    @test Core.Compiler.return_type(g265a, Tuple{}) == Float64
end

# test signature widening
begin
    f265b(x::Int) = 1
    let ty = Any[1, 2.0e0]
        global g265b(i::Int) = f265b(ty[i])
    end
    @test g265b(1) == 1
    @test Base.return_types(g265b, (Int,)) == Any[Int]
    @test Core.Compiler.return_type(g265b, Tuple{Int,}) == Int

    f265b(x::Any) = 2.0
    @test g265b(1) == 1
    @test g265b(2) == 2.0
    @test Base.return_types(g265b, (Int,)) == Any[Union{Int, Float64}]
    @test Core.Compiler.return_type(g265b, Tuple{Int,}) == Union{Int, Float64}
end

# test signature narrowing
begin
    g265c() = f265c(0)
    f265c(x::Any) = 1
    @test g265c() == 1
    @test Base.return_types(g265c, ()) == Any[Int]
    @test Core.Compiler.return_type(g265c, Tuple{}) == Int

    f265c(x::Int) = 2.0
    @test g265c() == 2.0

    @test Base.return_types(g265c, ()) == Any[Float64]
    @test Core.Compiler.return_type(g265c, Tuple{}) == Float64
end

# test constructor narrowing
mutable struct A265{T}
    field1::T
end
A265_() = A265(1)
@test (A265_()::A265{Int}).field1 === 1
A265(fld::Int) = A265(Float64(fld))
@test (A265_()::A265{Float64}).field1 === 1.0e0

# test constructor widening
mutable struct B265{T}
    field1::T
    # dummy arg is present to prevent (::Type{T}){T}(arg) from matching the test calls
    B265{T}(field1::Any, dummy::Nothing) where {T} = new(field1) # prevent generation of outer ctor
end
  # define some constructors
B265(x::Int, dummy::Nothing) = B265{Int}(x, dummy)
let ty = Any[1, 2.0e0, 3.0f0]
    global B265_(i::Int) = B265(ty[i], nothing)
end
  # test for correct answers
@test (B265_(1)::B265{Int}).field1 === 1
@test_throws MethodError B265_(2)
@test_throws MethodError B265_(3)
@test Base.return_types(B265_, (Int,)) == Any[B265{Int}]
@test Core.Compiler.return_type(B265_, Tuple{Int,}) == B265{Int}

  # add new constructors
B265(x::Float64, dummy::Nothing) = B265{Float64}(x, dummy)
B265(x::Any, dummy::Nothing) = B265{UInt8}(x, dummy)

  # make sure answers are updated
@test (B265_(1)::B265{Int}).field1 === 1
@test (B265_(2)::B265{Float64}).field1 === 2.0e0
@test (B265_(3)::B265{UInt8}).field1 === 0x03

@test B265{UInt8} <: only(Base.return_types(B265_, (Int,))) <: B265
@test B265{UInt8} <: Core.Compiler.return_type(B265_, Tuple{Int,}) <: B265


# test oldworld call / inference
function wfunc(c1,c2)
    while true
        (f, args) = take!(c1)
        put!(c2, f(args...))
    end
end
function put_n_take!(v...)
    put!(chnls[1], v)
    take!(chnls[2])
end

g265() = [f265(x) for x in 1:3.]
wc265 = get_world_counter()
wc265_41332a = Task(tls_world_age)
@test tls_world_age() == wc265 + 1
(function ()
    global wc265_41332b = Task(tls_world_age)
    @eval f265(::Any) = 1.0
    global wc265_41332c = Base.invokelatest(Task, tls_world_age)
    global wc265_41332d = Task(tls_world_age)
    nothing
end)()
@test wc265 + 11 == get_world_counter() == tls_world_age()
schedule(wc265_41332a)
schedule(wc265_41332b)
schedule(wc265_41332c)
schedule(wc265_41332d)
@test wc265 + 1 == fetch(wc265_41332a)
@test wc265 + 9 == fetch(wc265_41332b)
@test wc265 + 11 == fetch(wc265_41332c)
@test wc265 + 9 == fetch(wc265_41332d)
chnls, tasks = Base.channeled_tasks(2, wfunc)
t265 = tasks[1]

wc265 = get_world_counter()
@test put_n_take!(get_world_counter, ()) == wc265
@test put_n_take!(tls_world_age, ()) + 3 == wc265
f265(::Int) = 1
@test put_n_take!(get_world_counter, ()) == wc265 + 1 == get_world_counter() == tls_world_age()
@test put_n_take!(tls_world_age, ()) + 3 == wc265

@test g265() == Int[1, 1, 1]
@test Core.Compiler.return_type(f265, Tuple{Any,}) == Union{Float64, Int}
@test Core.Compiler.return_type(f265, Tuple{Int,}) == Int
@test Core.Compiler.return_type(f265, Tuple{Float64,}) == Float64

@test put_n_take!(g265, ()) == Float64[1.0, 1.0, 1.0]
@test put_n_take!(Core.Compiler.return_type, (f265, Tuple{Any,})) == Float64
@test put_n_take!(Core.Compiler.return_type, (f265, Tuple{Int,})) == Float64
@test put_n_take!(Core.Compiler.return_type, (f265, Tuple{Float64,})) == Float64
@test put_n_take!(Core.Compiler.return_type, (f265, Tuple{Float64,})) == Float64

# test that reflection ignores worlds
@test Base.return_types(f265, (Any,)) == Any[Int, Float64]
@test put_n_take!(Base.return_types, (f265, (Any,))) == Any[Int, Float64]

# test for method errors
h265() = true
file = @__FILE__
Base.stacktrace_contract_userdir() && (file = Base.contractuser(file))
loc_h265 = "@ $(@__MODULE__) $file:$(@__LINE__() - 3)"
@test h265()
@test_throws TaskFailedException(t265) put_n_take!(h265, ())
@test_throws TaskFailedException(t265) fetch(t265)
@test istaskdone(t265)
let ex = t265.exception
    @test ex isa MethodError
    @test ex.f == h265
    @test ex.args == ()
    @test ex.world == wc265-3
    str = sprint(showerror, ex)
    wc = get_world_counter()
    cmps = """
        MethodError: no method matching h265()
        The applicable method may be too new: running in world age $(wc265-3), while current world is $wc."""
    @test startswith(str, cmps)
    cmps = "\n  h265() (method too new to be called from this world context.)\n   $loc_h265"
    @test occursin(cmps, str)
end

# test for generated function correctness
# and min/max world computation validity of cache_method
f_gen265(x) = 1
@generated g_gen265(x) = f_gen265(x)
@generated h_gen265(x) = :(f_gen265(x))
f_gen265(x::Int) = 2
f_gen265(x::Type{Int}) = 3
@generated g_gen265b(x) = f_gen265(x)
@test h_gen265(0) == 2
@test g_gen265(0) == 1
@test f_gen265(Int) == 3
@test g_gen265b(0) == 3

# Test that old, invalidated specializations don't get revived for
# intermediate worlds by later additions to the method table that
# would have capped those specializations if they were still valid
f26506(@nospecialize(x)) = 1
g26506(x) = Base.inferencebarrier(f26506)(x[1])
z26506 = Any["ABC"]
f26506(x::Int) = 2
g26506(z26506) # Places an entry for f26506(::String) in MethodTable cache
w26506 = Base.get_world_counter()
cache26506 = ccall(:jl_mt_find_cache_entry, Any, (Any, Any, UInt), Core.methodtable.cache, Tuple{typeof(f26506),String}, w26506)::Core.TypeMapEntry
@test cache26506.max_world === typemax(UInt)
w26506 = Base.get_world_counter()
f26506(x::String) = 3
@test w26506+1 === Base.get_world_counter()
# The entry we created above should have been truncated
@test cache26506.max_world == w26506
# Captures the world age on creation
t26506 = @task g26506(z26506)
f26506(x::Float64) = 4
@test cache26506.max_world == w26506
f26506(x::String) = 5
# The entry we created above should not have been changed
@test cache26506.max_world == w26506
@test fetch(schedule(t26506)) === 3

# A lookup by type finds a cache entry with a kind slot for the egality key
# `TypeEgal{Int}`, but not for `Type{Int}`, which is not a subtype of `DataType`
fkindslot(::DataType, ::Int) = 1
Base.inferencebarrier(fkindslot)(Int, 1)
let find(tt) = ccall(:jl_mt_find_cache_entry, Ptr{Cvoid}, (Any, Any, UInt), Core.methodtable.cache, tt, Base.get_world_counter())
    @test find(Tuple{typeof(fkindslot), Core.TypeEgal{Int}, Int}) != C_NULL
    @test find(Tuple{typeof(fkindslot), Type{Int}, Int}) == C_NULL
end
@test g26506(z26506) === 5

# issue #38435
f38435(::Int, ::Any) = 1
f38435(::Any, ::Int) = 2
g38435(x) = f38435(x, x)
@test_throws MethodError(f38435, (1, 1), Base.get_world_counter()) g38435(1)
f38435(::Int, ::Int) = 3.0
@test g38435(1) === 3.0

# Invalidation
# ============

function method_instance(f, types=Base.default_tt(f))
    m = which(f, types)
    inst = nothing
    tt0 = Base.signature_type(f, types)
    # runtime-dispatch specializations key type-valued slots by egality
    # (see `jl_compilation_sig`); inference-only (`==`) ones keep `Type{X}`
    u = Base.unwrap_unionall(tt0)::DataType
    ps = Any[isa(p, Core.TypeEq) && !Base.has_free_typevars(Base.type_parameter(p)) ?
             Core.TypeEgal{Base.type_parameter(p)} : p for p in u.parameters]
    tt1 = Base.rewrap_unionall(Tuple{ps...}, tt0)
    for mi in Base.specializations(m)
        if (mi.specTypes <: tt1 && tt1 <: mi.specTypes) ||
           (mi.specTypes <: tt0 && tt0 <: mi.specTypes)
            inst = mi
            break
        end
    end
    if inst === nothing
        # create the (egality-keyed) dispatch specialization if nothing has needed it yet
        match = Base._which(tt1; raise=false)
        match === nothing || (inst = Base.specialize_method(match))
    end
    return inst
end

function worlds(mi::Core.MethodInstance)
    w = Tuple{UInt,UInt}[]
    if isdefined(mi, :cache)
        ci = mi.cache
        push!(w, (ci.min_world, ci.max_world))
        while isdefined(ci, :next)
            ci = ci.next
            push!(w, (ci.min_world, ci.max_world))
        end
    end
    return w
end

# avoid adding this to Base
function equal(ci1::Core.CodeInfo, ci2::Core.CodeInfo)
    return ci1.code == ci2.code &&
           ci1.debuginfo == ci2.debuginfo &&
           ci1.ssavaluetypes == ci2.ssavaluetypes &&
           ci1.ssaflags == ci2.ssaflags &&
           ci1.method_for_inference_limit_heuristics == ci2.method_for_inference_limit_heuristics &&
           ci1.slotnames == ci2.slotnames &&
           ci1.slotflags == ci2.slotflags &&
           ci1.slottypes == ci2.slottypes
end
equal(p1::Pair, p2::Pair) = p1.second == p2.second && equal(p1.first, p2.first)

## Union-splitting based on state-of-the-world: check that each invalidation corresponds to new code
applyf35855(c) = f35855(c[1])
f35855(::Int) = 1
f35855(::Float64) = 2
applyf35855([1])
applyf35855([1.0])
applyf35855(Any[1])
wint   = worlds(method_instance(applyf35855, (Vector{Int},)))
wfloat = worlds(method_instance(applyf35855, (Vector{Float64},)))
wany2  = worlds(method_instance(applyf35855, (Vector{Any},)))
src2 = code_typed(applyf35855, (Vector{Any},))[1]
f35855(::String) = 3
applyf35855(Any[1])
@test worlds(method_instance(applyf35855, (Vector{Int},))) == wint
@test worlds(method_instance(applyf35855, (Vector{Float64},))) == wfloat
wany3 = worlds(method_instance(applyf35855, (Vector{Any},)))
src3 = code_typed(applyf35855, (Vector{Any},))[1]
@test !(wany3 == wany2) || equal(src3, src2) # code doesn't change unless you invalidate
f35855(::AbstractVector) = 4
applyf35855(Any[1])
wany4 = worlds(method_instance(applyf35855, (Vector{Any},)))
src4 = code_typed(applyf35855, (Vector{Any},))[1]
@test !(wany4 == wany3) || equal(src4, src3) # code doesn't change unless you invalidate
f35855(::Dict) = 5
applyf35855(Any[1])
wany5 = worlds(method_instance(applyf35855, (Vector{Any},)))
src5 = code_typed(applyf35855, (Vector{Any},))[1]
@test (wany5 == wany4) == equal(src5, src4)
f35855(::Set) = 6    # with current settings, this shouldn't invalidate
applyf35855(Any[1])
wany6 = worlds(method_instance(applyf35855, (Vector{Any},)))
src6 = code_typed(applyf35855, (Vector{Any},))[1]
@test wany6 == wany5
@test equal(src6, src5)

applyf35855_2(c) = f35855_2(c[1])
f35855_2(::Int) = 1
f35855_2(::Float64) = 2
applyf35855_2(Any[1])
wany3 = worlds(method_instance(applyf35855_2, (Vector{Any},)))
src3 = code_typed(applyf35855_2, (Vector{Any},))[1]
f35855_2(::AbstractVector) = 4
applyf35855_2(Any[1])
wany4 = worlds(method_instance(applyf35855_2, (Vector{Any},)))
src4 = code_typed(applyf35855_2, (Vector{Any},))[1]
@test !(wany4 == wany3) || equal(src4, src3) # code doesn't change unless you invalidate

## ambiguities do not trigger invalidation
m = which(+, (Char, UInt8))
mi = Core.Compiler.specialize_method(m, Tuple{typeof(+), AbstractChar, UInt8}, Core.svec())
w = worlds(mi)

abstract type FixedPoint35855{T <: Integer} <: Real end
struct Normed35855 <: FixedPoint35855{UInt8}
    i::UInt8
    Normed35855(i::Integer, _) = new(i % UInt8)
end
(::Type{X})(x::Real) where {T, X<:FixedPoint35855{T}} = X(round(T, typemax(T)*x), 0)
@test worlds(mi) == w

mi = method_instance(convert, (Type{Nothing}, String))
w = worlds(mi)
abstract type Colorant35855 end
Base.convert(::Type{C}, c) where {C<:Colorant35855} = false
@test worlds(mi) == w

## NamedTuple and extensions of eltype
outer(anyc) = inner(anyc[])
inner(s::Union{Vector,Dict}; kw=false) = inneri(s, kwi=maximum(s), kwb=kw)
inneri(s, args...; kwargs...) = inneri(IOBuffer(), s, args...; kwargs...)
inneri(io::IO, s::Union{Vector,Dict}; kwi=0, kwb=false) = (print(io, first(s), " "^kwi, kwb); String(take!(io)))
@test outer(Ref{Any}([1,2,3])) == "1   false"
mi = method_instance(Core.kwcall, (NamedTuple{(:kwi,:kwb),TT} where TT<:Tuple{Any,Bool}, typeof(inneri), Vector{T} where T))
w = worlds(mi)
abstract type Container{T} end
Base.eltype(::Type{C}) where {T,C<:Container{T}} = T
@test worlds(mi) == w

## invoke call

_invoke46741(a::Int) = a > 0 ? :int : println(a)
_invoke46741(a::Integer) = a > 0 ? :integer : println(a)
invoke46741(a) = @invoke _invoke46741(a::Integer)
@test invoke46741(42) === :integer
invoke46741_world = worlds(method_instance(invoke46741, (Int,)))
_invoke46741(a::Int) = a > 0 ? :int2 : println(a)
@test invoke46741(42) === :integer
@test worlds(method_instance(invoke46741, (Int,))) == invoke46741_world
_invoke46741(a::UInt) = a > 0 ? :uint2 : println(a)
@test invoke46741(42) === :integer
@test worlds(method_instance(invoke46741, (Int,))) == invoke46741_world
_invoke46741(a::Integer) = a > 0 ? :integer2 : println(a)
@test invoke46741(42) === :integer2
@test worlds(method_instance(invoke46741, (Int,))) ≠ invoke46741_world

# const-prop'ed call
_invoke46741(a::Int) = a > 0 ? :int : println(a)
_invoke46741(a::Integer) = a > 0 ? :integer : println(a)
invoke46741() = @invoke _invoke46741(42::Integer)
@test invoke46741() === :integer
invoke46741_world = worlds(method_instance(invoke46741, ()))
_invoke46741(a::Int) = a > 0 ? :int2 : println(a)
@test invoke46741() === :integer
@test worlds(method_instance(invoke46741, ())) == invoke46741_world
_invoke46741(a::UInt) = a > 0 ? :uint2 : println(a)
@test invoke46741() === :integer
@test worlds(method_instance(invoke46741, ())) == invoke46741_world
_invoke46741(a::Integer) = a > 0 ? :integer2 : println(a)
@test invoke46741() === :integer2
@test worlds(method_instance(invoke46741, ())) ≠ invoke46741_world

# invoke_in_world
# ===============

f_inworld(x) = "world one; x=$x"
g_inworld(x; y) = "world one; x=$x, y=$y"
wc_aiw1 = get_world_counter()
# redefine f_inworld, g_inworld, and check that we can invoke both versions
f_inworld(x) = "world two; x=$x"
g_inworld(x; y) = "world two; x=$x, y=$y"
wc_aiw2 = get_world_counter()
@test Base.invoke_in_world(wc_aiw1, f_inworld, 2) == "world one; x=2"
@test Base.invoke_in_world(wc_aiw2, f_inworld, 2) == "world two; x=2"
@test Base.invoke_in_world(wc_aiw1, g_inworld, 2, y=3) == "world one; x=2, y=3"
@test Base.invoke_in_world(wc_aiw2, g_inworld, 2, y=3) == "world two; x=2, y=3"

# logging
mc48954(x, y) = false
mc48954(x::Int, y::Int) = x == y
mc48954(x::Symbol, y::Symbol) = x == y
function mcc48954(container, y)
    x = container[1]
    return mc48954(x, y)
end

mcc48954(Any[1], 1)
mc48954i = method_instance(mc48954, (Any, Int))
mcc48954i = method_instance(mcc48954, (Vector{Any}, Int))
list48954 = ccall(:jl_debug_method_invalidation, Any, (Cint,), 1)
mc48954(x::AbstractFloat, y::Int) = x == y
ccall(:jl_debug_method_invalidation, Any, (Cint,), 0)
@test list48954 == [
    mcc48954i,
    1,
    mc48954i,
    "jl_method_table_insert",
    which(mc48954, (AbstractFloat, Int)),
    "jl_method_table_insert"
]

# logging issue #58080
f58080(::Integer) = 1
callsf58080rts(x) = f58080(Base.inferencebarrier(x)::Signed)
invokesf58080s(x) = invoke(f58080, Tuple{Signed}, x)
# compilation
invokesf58080s(1)                        # invoked callee
callsf58080rts(1)                        # runtime-dispatched callee
# invalidation
logmeths = ccall(:jl_debug_method_invalidation, Any, (Cint,), 1);
f58080(::Int) = 2
f58080(::Signed) = 4
ccall(:jl_debug_method_invalidation, Any, (Cint,), 0);
@test logmeths[1].def.name === :callsf58080rts
m58080i = which(f58080, (Int,))
m58080s = which(f58080, (Signed,))
idxi = findfirst(==(m58080i), logmeths)
@test logmeths[idxi+1] == "jl_method_table_insert"
@test logmeths[idxi+2].def.name === :invokesf58080s
@test logmeths[end-1] == m58080s
@test logmeths[end] == "jl_method_table_insert"

# logging binding invalidations
struct LogBindingInvalidation
    x::Int
end
makelbi(x) = LogBindingInvalidation(x)
const glbi = makelbi(1)
oLBI, oglbi = LogBindingInvalidation, glbi
flbi() = @__MODULE__().glbi.x
flbi()
milbi1 = only(Base.specializations(only(methods(makelbi))))
milbi2 = only(Base.specializations(only(methods(flbi))))
logmeths = ccall(:jl_debug_method_invalidation, Any, (Cint,), 1)
struct LogBindingInvalidation
    x::Float64
end
const glbi = makelbi(2.0)
@test flbi() === 2.0
ccall(:jl_debug_method_invalidation, Any, (Cint,), 0)
@test milbi1.cache.def ∈ logmeths
@test milbi2.cache.next.def ∈ logmeths
i = findfirst(x -> isa(x, Core.BindingPartition), logmeths)
T = logmeths[i].restriction
@test T === oLBI
@test logmeths[i+1] == "jl_maybe_log_binding_invalidation"
T = logmeths[end-1].restriction
@test T === oglbi
@test logmeths[end] == "jl_maybe_log_binding_invalidation"

# issue #50091 -- missing invoke edge affecting nospecialized dispatch
module ExceptionUnwrapping
@nospecialize
unwrap_exception(@nospecialize(e)) = e
unwrap_exception(e::Base.TaskFailedException) = e.task.exception
@noinline function _summarize_task_exceptions(io::IO, exc, prefix = nothing)
    _summarize_exception((;prefix,), io, exc)
    nothing
end
@noinline function _summarize_exception(kws, io::IO, e::TaskFailedException)
    _summarize_task_exceptions(io, e.task, kws.prefix)
end
# This is the overload that prints the actual exception that occurred.
result = Bool[]
@noinline function _summarize_exception(kws, io::IO, @nospecialize(exc))
    global result
    push!(result, unwrap_exception(exc) === exc)
    if unwrap_exception(exc) !== exc # something uninferrable
        return _summarize_exception(kws, io, unwrap_exception(exc))
    end
end
struct X; x; end
end
let e = ExceptionUnwrapping.X(nothing)
    @test ExceptionUnwrapping.unwrap_exception(e) === e
    ExceptionUnwrapping._summarize_task_exceptions(devnull, e)
    @test ExceptionUnwrapping.result == [true]
    empty!(ExceptionUnwrapping.result)
end
ExceptionUnwrapping.unwrap_exception(e::ExceptionUnwrapping.X) = e.x
let e = ExceptionUnwrapping.X(nothing)
    @test !(ExceptionUnwrapping.unwrap_exception(e) === e)
    ExceptionUnwrapping._summarize_task_exceptions(devnull, e)
    @test ExceptionUnwrapping.result == [false, true]
    empty!(ExceptionUnwrapping.result)
end

fshadow() = 1
gshadow() = fshadow()
@test fshadow() === 1
@test gshadow() === 1
fshadow_m1 = which(fshadow, ())
fshadow() = 2
fshadow() = 3
@test fshadow() === 3
@test gshadow() === 3
fshadow_m3 = which(fshadow, ())
Base.delete_method(fshadow_m1)
@test fshadow() === 3
@test gshadow() === 3
Base.delete_method(fshadow_m3)
fshadow_m2 = which(fshadow, ())
@test fshadow() === 2
@test gshadow() === 2
Base.delete_method(fshadow_m2)
@test_throws MethodError(fshadow, (), Base.tls_world_age()) gshadow()
@test Base.morespecific(fshadow_m3, fshadow_m2)
@test Base.morespecific(fshadow_m2, fshadow_m1)
@test Base.morespecific(fshadow_m3, fshadow_m1)
@test !Base.morespecific(fshadow_m2, fshadow_m3)

@test_throws "Method of fshadow already disabled" Base.delete_method(fshadow_m2)

# A caller compiled with an ambiguous callee instead compiles a `throw(::MethodError)`.
# Deleting one of the ambiguous methods must invalidate the caller (#63224).
module AmbiguousDeletion
f(::Nothing, x) = :nothing_method
f(x, ::Int) = :int_method
g(a, b) = f(a, b)
end
@test_throws "is ambiguous" AmbiguousDeletion.g(nothing, 1)
wc_ambiguous = get_world_counter()
Base.delete_method(which(AmbiguousDeletion.f, (Any, Int)))
@test AmbiguousDeletion.f(nothing, 1) === :nothing_method
@test AmbiguousDeletion.g(nothing, 1) === :nothing_method
@test Base.invokelatest(AmbiguousDeletion.g, nothing, 1) === :nothing_method
# The deletion is not retroactive: earlier worlds retain the ambiguity.
# `showerror` looks up candidates in the latest world, so test the exception rather than its message.
@test_throws MethodError Base.invoke_in_world(wc_ambiguous, AmbiguousDeletion.f, nothing, 1)
@test_throws MethodError Base.invoke_in_world(wc_ambiguous, AmbiguousDeletion.g, nothing, 1)

# When a less specific method covers the rest of the caller's signature, the lookup drops
# both ambiguous methods and the caller's only edge is to that less specific method.
module AmbiguousDeletionFallback
abstract type X end; struct N <: X end
abstract type Y end; struct I <: Y end
f(x, y) = :fallback
f(::N, ::Union{I,String}) = 1
f(::Union{N,Symbol}, ::I) = 2
g(@nospecialize(a::X), @nospecialize(b::Y)) = f(a, b) isa Symbol
end
@test_throws "is ambiguous" AmbiguousDeletionFallback.g(AmbiguousDeletionFallback.N(), AmbiguousDeletionFallback.I())
Base.delete_method(which(AmbiguousDeletionFallback.f, (Symbol, AmbiguousDeletionFallback.I)))
@test AmbiguousDeletionFallback.g(AmbiguousDeletionFallback.N(), AmbiguousDeletionFallback.I()) === false

# Generated functions without edges must have min_world = 1.
# N.B.: If changing this, move this test to precompile and make sure
# that the specialization survives revalidation.
function generated_no_edges_gen(world, args...)
    src = ccall(:jl_new_code_info_uninit, Ref{Core.CodeInfo}, ())
    src.code = Any[Core.ReturnNode(nothing)]
    src.slotnames = Symbol[:self]
    src.slotflags = UInt8[0x00]
    src.ssaflags = UInt32[0x00]
    src.ssavaluetypes = 1
    src.nargs = 1
    src.min_world = first(Base._methods(generated_no_edges, Tuple{}, -1, world)).method.primary_world

    return src
end

@eval function generated_no_edges()
    $(Expr(:meta, :generated, generated_no_edges_gen))
    $(Expr(:meta, :generated_only))
end

@test_throws ErrorException("Generated function result with `edges == nothing` and `max_world == typemax(UInt)` must have `min_world == 1`") generated_no_edges()

# Test that backdating of constants is working for structs
before_backdate_age = Base.tls_world_age()
struct FooBackdated
    x::Vector{FooBackdated}

    FooBackdated() = new(FooBackdated[])
end
# For depwarn == 1, this throws a warning on access, for depwarn == 2, it throws an error.
# `isdefinedglobal` changes with that, but doesn't error.
if Base.JLOptions().depwarn <= 1
    @test Base.invoke_in_world(before_backdate_age, isdefinedglobal, @__MODULE__, :FooBackdated)
else
    @test !Base.invoke_in_world(before_backdate_age, isdefinedglobal, @__MODULE__, :FooBackdated)
end

# Showing a function from a world prior to its definition should use its backdated
# binding without warning or erroring
before_backdate_age = Base.tls_world_age()
function f_backdated end
@test Base.invoke_in_world(before_backdate_age, repr, MIME"text/plain"(), f_backdated) ==
    "f_backdated (generic function with 0 methods)"

# Test that ambiguous binding intersect the using'd binding's world ranges
module AmbigWorldTest
    using Test
    module M1; export x; end
    module M2; export x; end
    using .M1, .M2
    Core.eval(M1, :(x=1))
    Core.eval(M2, :(x=2))
    @test_throws UndefVarError x
    @test convert(Core.Binding, GlobalRef(@__MODULE__, :x)).partitions.min_world == max(
        convert(Core.Binding, GlobalRef(M1, :x)).partitions.min_world,
        convert(Core.Binding, GlobalRef(M2, :x)).partitions.min_world
    )
end

module X57316; module Y57316; end; end
module A57316; using ..X57316.Y57316, .Y57316.Y57316; end
module B57316; import ..X57316.Y57316, .Y57316.Y57316; end
module C57316; import ..X57316.Y57316 as Z, .Z.Y57316 as W; end
@test X57316.Y57316 === A57316.Y57316 === B57316.Y57316 === C57316.Z === C57316.W
@test !isdefined(A57316, :X57316)
@test !isdefined(B57316, :X57316)
@test !isdefined(C57316, :X57316)
@test !isdefined(C57316, :Y57316)

# jl_module_import should always manipulate the latest world
module M57965
function f()
    @eval Random = 1
    Core._eval_import(true, @__MODULE__, nothing, Expr(:., :Random))
end
end
@test_throws ErrorException("importing Random into M57965 conflicts with an existing global") M57965.f()

# ... including when importing a single binding, from a world that predates it (#64555)
let world = Base.get_world_counter()
    src = Module(:Src64555)
    Core.eval(src, :(global x = 1))
    dst = Module(:Dst64555)
    @test_nowarn Base.invoke_in_world(world, Core._import, dst, src, :x, :x, false)
    # re-importing with `import` upgrades the `using` import rather than conflicting with it
    @test_nowarn Base.invoke_in_world(world, Core._import, dst, src, :x, :x, true)
    bpart = Base.lookup_binding_partition(Base.get_world_counter(), GlobalRef(dst, :x))
    @test Base.binding_kind(bpart) == Base.PARTITION_KIND_IMPORTED
    @test Core.eval(dst, :x) == 1
end

# issue #59429 - world age semantics with toplevel in macros
module M59429
using Test
macro new_enum(T::Symbol, args...)
   esc(quote
      @enum $T $(args...)
      function Base.hash(x::$T, h::UInt)
        rand(UInt)
      end
    end)
end

@new_enum Foo59429 bar59429 baz59429

# Test that the hash function works without world age issues
@test hash(bar59429, UInt(0)) isa UInt
end

# jl_eval_thunk should update the world after resolving definition effects but
# before "actually running" the thunk as some such code - such as that
# computing the return type of a ccall - may have arbitrary side effects. (Note
# it's not clear there's any valid use for such side effects in clean code but
# the runtime should still handle it gracefully.)
rettype_with_side_effect() = eval(:(rettype_side_effect = "blah"; Cint))
let
    @test rettype_side_effect == "blah"
    ccall(:strlen, rettype_with_side_effect(), (Cstring,), "xx")
end

# issue #62022 - missing invalidation with CI equivalence swaps during expansive recursion
# When inference hits recursion limits and reuses cached CIs, the swapped CIs must have
# proper edges/backedges so that subsequent method additions correctly invalidate them.
struct W62022{T}; x::T; end
@noinline leaf62022() = true
# grow the type up to a fixed limit (inference's recursion limits will trigger first)
@noinline foo62022(w::W62022)::Bool = foo62022(W62022(w))
@noinline foo62022(::W62022{W62022{W62022{W62022{W62022{W62022{T}}}}}}) where {T} = leaf62022()
@test foo62022(W62022(1)) === true # trigger compilation
# add a new method that bottoms out the recursion earlier, but after the limit
@noinline foo62022(::W62022{W62022{W62022{W62022{Int}}}}) = false
@test foo62022(W62022(1)) === false # test for invalidation
@test foo62022(W62022(W62022(W62022(1)))) === false

# issue #61667 - rebinding a name in Main must not invalidate the show machinery, which
# concrete-evals binding queries against Main (via `isvisible`)
struct ShowInval61667; x::Int; end
fshow61667(v) = string(v)
@test fshow61667([ShowInval61667(1)]) isa String
let ci = method_instance(fshow61667, (Vector{ShowInval61667},)).cache
    @test ci.max_world == typemax(UInt)
    Core.eval(Main, :(struct ShowInval61667 end))
    @test ci.max_world == typemax(UInt)
end

# issue #61667 - new array types must not invalidate abstractly-typed array iteration
struct IterInval61667{T} <: AbstractVector{T}
    v::Vector{T}
end
Base.size(A::IterInval61667) = size(A.v)
Base.getindex(A::IterInval61667, i::Int) = A.v[i]
absvec61667() = Base.inferencebarrier(Module[])::AbstractVector{Module}
iter61667() = invoke(iterate, Tuple{AbstractArray}, absvec61667())
@test precompile(iter61667, ())
let ci = method_instance(iter61667, ()).cache
    @test ci.max_world == typemax(UInt)
    Base.eachindex(::IndexLinear, A::IterInval61667) = eachindex(A.v)
    Base.iterate(A::IterInval61667, y...) = iterate(A.v, y...)
    @test ci.max_world == typemax(UInt)
end

# The body of the scheduler task is inferred with `wait()`, which creates it, so it is reached
# from everything that can block; the body of an `errormonitor` task is inferred with
# `errormonitor`. An `IO` method in a package must not invalidate that code through their
# error reports. In a new process, so that the methods of the test suite do not interfere.
let script = """
    roots = ((lock, (ReentrantLock,)), (wait, ()), (errormonitor, (Task,)))
    cis = [Base.method_instance(f, tt).cache for (f, tt) in roots]
    valid() = join((ci.max_world == typemax(UInt) for ci in cis), " ")
    println(valid())
    struct MyIO <: IO end
    Base.write(::MyIO, ::AbstractVector{UInt8}) = 0
    println(valid())
    """
    @test readlines(`$(Base.julia_cmd()) --startup-file=no -e $script`) ==
        ["true true true", "true true true"]
end
# those error reports are called only through `invokelatest`, but are compiled into the image
let script = """
    hascode(f, tt) = (mi = only(Base.method_instances(f, tt, Base.get_world_counter())); isdefined(mi, :cache) && mi.cache.invoke != C_NULL)
    print(hascode(Base.wait_forever_handle_error, (Any,)), " ", hascode(Base.report_task_failure, (Task,)))
    """
    @test readchomp(`$(Base.julia_cmd()) --startup-file=no -e $script`) == "true true"
end

# a new method that is only ambiguous with the callee does not invalidate a
# possibly-ambiguous edge
function ambig_rt_find_mi(f, target::Type)
    for m in methods(f)
        for spec in Base.specializations(m)
            spec === nothing && continue
            spec.specTypes == target && return spec
        end
    end
    return nothing
end
function ambig_rt_edge_counts(ci::Core.CodeInstance, callee_mi::Core.MethodInstance)
    # the number of edges from `ci` to `callee_mi`, as
    # (possibly ambiguous, not possibly ambiguous)
    counts = [0, 0]
    isdefined(ci, :edges) || return (counts[1], counts[2])
    edges = ci.edges
    i = 1
    possibly_ambiguous = false
    while i <= length(edges)
        e = edges[i]
        if e isa Core.PossiblyAmbiguous
            possibly_ambiguous = true
            i += 1
            continue
        end
        targets = e isa Int ? edges[i+2:i+1+abs(e)] : (e,)
        for x in targets
            x isa Core.CodeInstance && (x = x.def)
            x === callee_mi && (counts[possibly_ambiguous ? 1 : 2] += 1)
        end
        i += e isa Int ? 2 + abs(e) : 1
        possibly_ambiguous = false
    end
    return (counts[1], counts[2])
end

# the ambiguity exists at inference time, so the edge is possibly ambiguous
ambig_rt_q(x::Integer, y) = 1
ambig_rt_q(x, y::AbstractString) = 2
ambig_rt_qcaller(x::Int8, @nospecialize(y)) = ambig_rt_q(x, y)
# a caller of the caller, to test that the invalidation propagates
ambig_rt_qouter(@nospecialize(y)) = ambig_rt_qcaller(Int8(1), y)
let
    @test precompile(ambig_rt_qcaller, (Int8, Any))
    @test precompile(ambig_rt_qouter, (Any,))
    qmi = ambig_rt_find_mi(ambig_rt_qcaller, Tuple{typeof(ambig_rt_qcaller), Int8, Any})
    calleemi = ambig_rt_find_mi(ambig_rt_q, Tuple{typeof(ambig_rt_q), Int8, Any})
    outermi = ambig_rt_find_mi(ambig_rt_qouter, Tuple{typeof(ambig_rt_qouter), Any})
    @test qmi !== nothing && calleemi !== nothing && outermi !== nothing
    qci = qmi.cache
    outerci = outermi.cache
    @test qci.max_world == typemax(UInt)
    @test outerci.max_world == typemax(UInt)
    @test ambig_rt_edge_counts(qci, calleemi) == (1, 0)
    # only ambiguous with the callee, so the edge stays valid
    @eval ambig_rt_q(x, y::AbstractChar) = 3
    @test qci.max_world == typemax(UInt)
    @test outerci.max_world == typemax(UInt)
    @test Base.inferencebarrier(ambig_rt_qcaller)(Int8(1), 2) === 1
    @test_throws MethodError Base.inferencebarrier(ambig_rt_qcaller)(Int8(1), "s")
    @test_throws MethodError Base.inferencebarrier(ambig_rt_qcaller)(Int8(1), 'c')
    # more specific than the callee for `(Int8, Integer)`, so it invalidates both callers
    @eval ambig_rt_q(x::Int8, y::Integer) = 4
    @test qci.max_world != typemax(UInt)
    @test outerci.max_world != typemax(UInt)
    @test Base.inferencebarrier(ambig_rt_qcaller)(Int8(1), 2) === 4
end

# without an ambiguity at inference time, the edge is not possibly ambiguous, so a new
# ambiguity invalidates it
ambig_rt_p(x::Integer, y) = 1
ambig_rt_pcaller(x::Int8, @nospecialize(y)) = ambig_rt_p(x, y)
let
    @test precompile(ambig_rt_pcaller, (Int8, Any))
    pmi = ambig_rt_find_mi(ambig_rt_pcaller, Tuple{typeof(ambig_rt_pcaller), Int8, Any})
    calleemi = ambig_rt_find_mi(ambig_rt_p, Tuple{typeof(ambig_rt_p), Int8, Any})
    @test pmi !== nothing && calleemi !== nothing
    pci = pmi.cache
    @test pci.max_world == typemax(UInt)
    @test ambig_rt_edge_counts(pci, calleemi) == (0, 1)
    @eval ambig_rt_p(x, y::AbstractString) = 2
    @test pci.max_world != typemax(UInt)
    @test_throws MethodError Base.inferencebarrier(ambig_rt_pcaller)(Int8(1), "s")
    @test Base.inferencebarrier(ambig_rt_pcaller)(Int8(1), 2) === 1
end

# a method that creates a specificity cycle also makes points within its own signature
# ambiguous that dispatched to other methods before, so it invalidates the caller
abstract type AmbigCycRTAbsC end
abstract type AmbigCycRTCplx <: AmbigCycRTAbsC end
struct AmbigCycRTCplxF64 <: AmbigCycRTCplx end
abstract type AmbigCycRTAbsF end
struct AmbigCycRTF <: AmbigCycRTAbsF end
struct AmbigCycRTOtherC <: AmbigCycRTAbsC end
Base.Experimental.@max_methods 5 function ambig_rt_cyc end
ambig_rt_cyc(::AmbigCycRTCplx) = 1
ambig_rt_cyc(::AmbigCycRTAbsC) = 2
ambig_rt_cyc(::Union{AmbigCycRTF, AmbigCycRTAbsC}) = 3
ambig_rt_cyc(::AmbigCycRTAbsF) = 4
ambig_rt_cyccaller(@nospecialize(x)) = ambig_rt_cyc(x)
let
    @test Base.inferencebarrier(ambig_rt_cyccaller)(AmbigCycRTF()) === 3
    @test precompile(ambig_rt_cyccaller, (Any,))
    cmi = ambig_rt_find_mi(ambig_rt_cyccaller, Tuple{typeof(ambig_rt_cyccaller), Any})
    @test cmi !== nothing
    cci = cmi.cache
    @test cci.max_world == typemax(UInt)
    @test !any(e -> e isa Core.PossiblyAmbiguous, cci.edges)
    # create the cycle
    @eval ambig_rt_cyc(::Union{AmbigCycRTCplxF64, AmbigCycRTAbsF}) = 5
    @test cci.max_world != typemax(UInt)
    @test_throws MethodError Base.inferencebarrier(ambig_rt_cyccaller)(AmbigCycRTF())
    @test_throws MethodError Base.inferencebarrier(ambig_rt_cyccaller)(AmbigCycRTCplxF64())
    @test Base.inferencebarrier(ambig_rt_cyccaller)(AmbigCycRTOtherC()) === 2
end

# a keyword method whose function argument is a Vararg still invalidates callers
# that were compiled against no matching keyword method
kwvararg_f(x) = 1
kwvararg_caller() = kwvararg_f(; x=1)
@test_throws MethodError kwvararg_caller()
Core.kwcall(::NamedTuple{(:x,)}, ::typeof(kwvararg_f)...) = 2
@test kwvararg_caller() === 2

# a method on a kind still invalidates callers that were compiled against no
# matching constructor
abstract type KindCalleeT end
struct KindCalleeArg end
kindcallee_caller() = KindCalleeT(KindCalleeArg(), KindCalleeArg())
@test_throws MethodError kindcallee_caller()
(::DataType)(::KindCalleeArg, ::KindCalleeArg) = 2
@test kindcallee_caller() === 2
# every type now has this constructor method, so remove it before later test files look at their methods
Base.delete_method(which(KindCalleeT, Tuple{KindCalleeArg, KindCalleeArg}))
@test_throws MethodError kindcallee_caller()

# a lookup that drops a pair of ambiguous methods is not valid in an older world
# that has only one of them
function ambigpair_f end
ambigpair_g(x) = ambigpair_f(x, 1)
ambigpair_f(::Int, ::Signed) = 1
const wc_ambigpair = get_world_counter()
ambigpair_f(::Integer, ::Int) = 2
@test_throws MethodError ambigpair_g(1)
@test Base.invoke_in_world(wc_ambigpair, ambigpair_g, 1) === 1
# the lookup made for `invoke` does not compute the ambiguity, but must still
# report the same range for its (empty) answer
let (match, worlds) = Core.Compiler._findsup(Tuple{typeof(ambigpair_f), Int, Int}, nothing, get_world_counter())
    @test match === nothing
    @test worlds.min_world > wc_ambigpair
end

# a new method invalidates callers that it overlaps through a nested `Union`
const NestedUnionRef = Ref{Union{Int,Tuple{T}}} where T
nestedunion_f(::NestedUnionRef) = 1
nestedunion_caller(xs) = nestedunion_f(xs[1]::NestedUnionRef)
const nestedunion_args = Any[Ref{Union{Int,Tuple{Int}}}(1)]
@test nestedunion_caller(nestedunion_args) === 1
nestedunion_f(::Ref{K}) where {K<:Union{Int,Tuple{Int}}} = 2
@test nestedunion_caller(nestedunion_args) === 2

# A new method takes the calls that its signature matches from code compiled before it, whatever
# its parameters are: its activation tells most specializations and missing edges that it does
# not concern by a quick test of a few parameters
module NewMethodFilter
using Test
abstract type A{T} end
struct B{T} <: A{T} end
struct C end
# (the new signature, calls that it takes, calls that it does not take)
const cases = Any[
    (:((::Int,)), [:((1,))], [:((1.0,)), :((Int,))]),
    (:((::A,)), [:((B{Int}(),))], [:((C(),)), :((B,))]),
    (:((::A{Int},)), [:((B{Int}(),))], [:((B{Any}(),)), :((C(),))]),
    (:((::(A{T} where T<:Real),)), [:((B{Int}(),))], [:((B{String}(),))]),
    (:((::Type,)), [:((Int,)), :((Union{Int,C},)), :((B,)), :((Union{},))], [:((1,)), :((C(),))]),
    (:((::DataType,)), [:((Int,))], [:((Union{Int,C},)), :((B,)), :((1,))]),
    (:((::Type{B{Int}},)), [:((B{Int},))], [:((B{Any},)), :((C,)), :((B{Int}(),))]),
    (:((::Type{B},)), [:((B,))], [:((B{Int},)), :((A,))]),
    (:((::Type{<:A},)), [:((B{Int},)), :((B,)), :((A,)), :((Union{A{Int},B{Any}},))],
     [:((C,)), :((Union{C,B{Int}},)), :((B{Int}(),))]),
    (:((::Type{<:Tuple},)), [:((Tuple{Int},)), :((NTuple{2,Any},))], [:((Int,))]),
    (:((::Union{Int,A,Type{<:Real}},)), [:((1,)), :((B{Int}(),)), :((Int,))], [:((1.0,)), :((C,)), :((C(),))]),
    (:((::Tuple{Int,Any},)), [:(((1, 2),))], [:(((1.0, 2),)), :(((1,),))]),
    (:((::Int, ::A)), [:((1, B{Int}()))], [:((1, C())), :((1,)), :((1, B{Int}(), 1))]),
    (:((::Int, ::A...)), [:((1,)), :((1, B{Int}())), :((1, B{Int}(), B{Any}()))], [:(()), :((1, C())), :((B{Int}(),))]),
    (:((::Function,)), [:((sin,))], [:((1,))]),
]
@testset "new method $sig" for (i, (sig, hits, misses)) in enumerate(cases)
    # `f` has a method for every call, `h` has none until the new one
    f, h = Symbol(:f, i), Symbol(:h, i)
    @eval $f(@nospecialize(args...)) = 1
    @eval function $h end
    calls = Any[]
    for (hit, args) in Iterators.flatten((((true, c) for c in hits), ((false, c) for c in misses)))
        fcall, hcall = gensym(:fcall), gensym(:hcall)
        # calls inferred with exact argument types, and one found at run time
        @eval $fcall() = $f($(args.args...))
        @eval $hcall() = $h($(args.args...))
        dyn = @eval (@noinline (args -> $f(args...)))
        push!(calls, (hit, args, fcall, hcall, dyn))
        @test @eval($fcall()) === 1
        @test @eval($dyn(Base.inferencebarrier($args))) === 1
        @test_throws MethodError @eval($hcall())
    end
    @eval $f($(sig.args...)) = 2
    @eval $h($(sig.args...)) = 2
    for (hit, args, fcall, hcall, dyn) in calls
        @test @eval($fcall()) === (hit ? 2 : 1)
        @test @eval($dyn(Base.inferencebarrier($args))) === (hit ? 2 : 1)
        if hit
            @test @eval($hcall()) === 2
        else
            @test_throws MethodError @eval($hcall())
        end
    end
end
end

# A new method on `Type{T}` with `T` bounded by an unrelated type meets a specialization on
# `Type{S}` (`S` bounded likewise) only at the calls that pass `Union{}`, which a method for
# those calls takes, and so changes none of its calls, unlike a method that takes some.
struct BottomCoverA end
struct BottomCoverB end
bottomcover_f(::Type{T}, x) where {T} = 1
bottomcover_f(::Type{Union{}}, @nospecialize(x)) = 0
bottomcover_g(v) = bottomcover_f(v[1], 1)
@test bottomcover_g(Type{<:BottomCoverB}[BottomCoverB]) === 1
bottomcover_f(::Type{T}, x::Int) where {T<:BottomCoverA} = 2
@test bottomcover_g(Type{<:BottomCoverB}[BottomCoverB]) === 1
@test bottomcover_g(Type{<:BottomCoverA}[BottomCoverA]) === 2
bottomcover_f(::Type{T}, x::Int) where {T<:BottomCoverB} = 3
@test bottomcover_g(Type{<:BottomCoverB}[BottomCoverB]) === 3
@test bottomcover_f(Union{}, 1) === 0

# Methods that intersect only at calls which pass `Union{}` interfere, in whichever order they
# are defined
module BottomInterference
using Test
abstract type A{T} end
struct B end
struct C{T} <: A{T} end
let sigf = :((::C, ::AbstractVector{<:B}, ::Type{V} where V<:Vector{String}, ::Vararg{A{Nothing}, N}) where {N}),
    sigg = :((::T, ::Union{A, Type{<:T}, AbstractVector{<:Integer}, T}, ::T, ::Vararg{A{T}}) where {T})
    method(f, sig, r) = Expr(:(=), Expr(:where, Expr(:call, f, sig.args[1].args...), sig.args[2]), r)
    @eval $(method(:f, sigf, 1))
    @eval $(method(:f, sigg, 2))
    @eval $(method(:g, sigg, 2))
    @eval $(method(:g, sigf, 1))
end
@test f(C{Union{}}(), Union{}[], Union{}) === 1
@test g(C{Union{}}(), Union{}[], Union{}) === 1
end
