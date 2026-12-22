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

## World age segments, see the overview above JL_WORLD_IDX_BITS in julia_internal.h
module WorldAgeSegments
using Test

const WORLD_IDX_BITS = Sys.WORD_SIZE == 64 ? 48 : 16
wseg(w::UInt) = w >> WORLD_IDX_BITS
widx(w::UInt) = w & ((UInt(1) << WORLD_IDX_BITS) - UInt(1))
seg_reaches(sa::UInt, sb::UInt) = ccall(:jl_world_seg_reaches, Cint, (Csize_t, Csize_t), sa, sb) != 0
# The same as the inline functions jl_world_reaches, jl_world_in_lifetime and jl_world_in_range
reaches(a::UInt, b::UInt) = wseg(a) == wseg(b) ? a <= b : seg_reaches(wseg(a), wseg(b))
in_lifetime(w::UInt, minw::UInt, maxw::UInt) =
    reaches(minw, w) && (maxw == typemax(UInt) || !reaches(maxw + UInt(1), w))
in_range(w::UInt, minw::UInt, maxw::UInt) = reaches(minw, w) && reaches(w, maxw)
world_join(a::UInt, b::UInt, obs::UInt) = ccall(:jl_world_join, Csize_t, (Csize_t, Csize_t, Csize_t), a, b, obs) % UInt
world_meet(a::UInt, b::UInt, obs::UInt) = ccall(:jl_world_meet, Csize_t, (Csize_t, Csize_t, Csize_t), a, b, obs) % UInt
cap_before(event::UInt, obs::UInt) = ccall(:jl_world_cap_before, Csize_t, (Csize_t, Csize_t), event, obs) % UInt
branch_end(w::UInt) = ccall(:jl_world_branch_end, Csize_t, (Csize_t,), w) % UInt
new_segment(parents::Vector{UInt}) =
    ccall(:jl_world_new_segment, Csize_t, (Ptr{Csize_t}, Csize_t), parents, length(parents)) % UInt
advance_into_segment(extra::Vector{UInt}) =
    ccall(:jl_world_advance_into_segment, Csize_t, (Ptr{Csize_t}, Csize_t), extra, length(extra)) % UInt
mt_entry(@nospecialize(ft), w::UInt) = ccall(:jl_gf_invoke_lookup, Any, (Any, Any, Csize_t), ft, nothing, w)

@testset "world segment reachability algebra" begin
    w0 = Base.get_world_counter()
    @test widx(w0) > UInt(16) # plenty of room below the current index
    a = new_segment([w0]) # branch A off the current spine segment
    b = new_segment([w0]) # branch B, sibling of A
    m = new_segment([a + UInt(9), b + UInt(9)]) # merge of A and B
    @test reaches(w0, a) && reaches(w0, b) && reaches(w0, m)
    @test !reaches(a, b) && !reaches(b, a) # siblings are unordered
    @test reaches(a, m) && reaches(b, m) # a merge sees both parents
    @test !reaches(m, a) && !reaches(m, b) && !reaches(m, w0)
    @test !reaches(a, w0) && !reaches(b, w0) # nothing reaches back in time
    # worlds in the same segment are ordered by index
    @test reaches(a + UInt(5), a + UInt(9)) && !reaches(a + UInt(9), a + UInt(5))
    @test reaches(a + UInt(5), a + UInt(5)) && reaches(w0, w0) # reflexivity
    @test reaches(a + UInt(5), m) # parent segments are ancestors at full extent
    # ancestors of ancestors
    c = new_segment([m])
    @test reaches(w0, c) && reaches(a, c) && reaches(b, c) && reaches(m, c)
    @test !reaches(c, m)
    # ~0 comes after every world
    @test reaches(w0, typemax(UInt)) && reaches(m, typemax(UInt))
    @test !reaches(typemax(UInt), m)
end

@testset "validity bounds across branches" begin
    w0 = Base.get_world_counter()
    x = new_segment([w0])
    y = new_segment([w0])
    # something created on X and never invalidated is visible on X and its
    # descendants, but not on the sibling branch Y
    xy = new_segment([x + UInt(3), y + UInt(3)])
    for valid in (in_lifetime, in_range)
        @test valid(x + UInt(2), x + UInt(1), typemax(UInt))
        @test !valid(y + UInt(2), x + UInt(1), typemax(UInt))
        @test valid(xy, x + UInt(1), typemax(UInt))
    end
    # something created before the fork and invalidated on X, by an event at x+5
    minw = w0 - UInt(5)
    capw = x + UInt(4)
    for valid in (in_lifetime, in_range)
        @test valid(w0, minw, capw)
        @test valid(x + UInt(2), minw, capw)
        @test !valid(x + UInt(6), minw, capw)
        @test !valid(xy, minw, capw) # sees the event through the merge
    end
    # the sibling branch never sees that event, so a definition still exists there,
    # but nothing is known about a result that was only checked along X
    @test in_lifetime(y + UInt(6), minw, capw)
    @test !in_range(y + UInt(6), minw, capw)
    for valid in (in_lifetime, in_range)
        # deleted (max_world = 0) and not yet activated (min=~0, max=1) objects
        # are not valid anywhere
        @test !valid(x + UInt(2), minw, UInt(0))
        @test !valid(x + UInt(2), typemax(UInt), UInt(1))
    end
end

@testset "combining validity bounds" begin
    w0 = Base.get_world_counter()
    x = new_segment([w0])
    y = new_segment([w0])
    z = new_segment([w0, x, y]) # merges X, then Y
    # comparable bounds: the later or the earlier one
    @test world_join(w0, x + UInt(1), z) == world_join(x + UInt(1), w0, z) == x + UInt(1)
    @test world_meet(w0, x + UInt(1), w0) == world_meet(x + UInt(1), w0, w0) == w0
    @test world_meet(x + UInt(3), typemax(UInt), x) == world_meet(typemax(UInt), x + UInt(3), x) == x + UInt(3)
    # nothing before the merge has both events in its history
    @test world_join(x + UInt(1), y + UInt(1), z + UInt(7)) == z
    # an event in the observer's own future
    @test cap_before(x + UInt(5), x + UInt(1)) == x + UInt(4)
    @test cap_before(x + UInt(5), w0) == x + UInt(4)
    @test cap_before(z, w0) == w0 # a merge is an event at the start of its segment
    # events on another branch: whatever merges them is not covered
    @test cap_before(y + UInt(5), x + UInt(1)) == branch_end(x + UInt(1))
    @test wseg(branch_end(x + UInt(1))) == wseg(x)
    @test !in_range(z, w0, cap_before(y + UInt(5), x + UInt(1)))
    # two futures of the observer: only its own segment is common to both
    capm = world_meet(x + UInt(4), y + UInt(4), w0)
    @test in_range(w0, w0, capm) && !in_range(x, w0, capm) && !in_range(y, w0, capm)
    # bounds that do not cover the observer
    @test world_meet(x + UInt(4), y + UInt(4), x + UInt(1)) == 0
end

# Continuing the spine in a new segment must not make a difference for running code
f_before_advance() = 1
fresh_branch_fn(x) = 2x # deliberately not called (or inferred) until the branch tests
g_frozen() = 1
@test f_before_advance() == 1
const w_preadvance = Base.get_world_counter()
const w_postadvance = advance_into_segment(UInt[])
@testset "spine advance is transparent" begin
    # declaring `w_postadvance` advanced the counter, so only compare the segments
    @test wseg(Base.get_world_counter()) == wseg(w_postadvance)
    @test reaches(w_postadvance, Base.get_world_counter())
    @test wseg(w_postadvance) != wseg(w_preadvance)
    @test widx(w_postadvance) == UInt(0)
    @test reaches(w_preadvance, w_postadvance)
    @test f_before_advance() == 1 # pre-advance code still dispatches
    @test Base.invoke_in_world(w_preadvance, f_before_advance) == 1
    @test invokelatest(f_before_advance) == 1
end
f_after_advance() = 2
g_redefined() = 1
g_frozen() = 2 # redefinition on the spine, invisible to branches forked before it
@test f_after_advance() == 2
@test g_redefined() == 1
const w_mid = Base.get_world_counter()
g_redefined() = 2
@testset "definitions and invalidations after the advance" begin
    @test g_redefined() == 2
    @test Base.invoke_in_world(w_mid, g_redefined) == 1
    @test mt_entry(Tuple{typeof(f_after_advance)}, Base.get_world_counter()) !== nothing
end
@testset "sibling branches of the spine" begin
    # On a branch from the spine before it advanced, everything defined before that is
    # visible, and nothing that was defined later
    sib = new_segment([w_preadvance]) + UInt(1)
    @test reaches(w_preadvance, sib) && !reaches(w_postadvance, sib) && !reaches(sib, w_postadvance)
    @test mt_entry(Tuple{typeof(f_before_advance)}, sib) !== nothing
    @test mt_entry(Tuple{typeof(f_after_advance)}, sib) === nothing
    # (method lookup at typemax(UInt) is not supported)
    @test mt_entry(Tuple{typeof(f_after_advance)}, Base.get_world_counter()) !== nothing
    # call code that is already compiled from the branch
    @test Base.invoke_in_world(sib, f_before_advance) == 1
    @test Base.invoke_in_world(sib, +, 1, 2) == 3
end
@testset "run rollover on index exhaustion" begin
    # When a segment runs out of indices, the spine continues in a new one. This happens in
    # practice on 32-bit platforms, where the index has 16 bits. Set the counter close to the
    # end, in a subprocess since that affects everything after it.
    code = """
        const IDXBITS = $(WORLD_IDX_BITS)
        IDXMASK = (UInt(1) << IDXBITS) - UInt(1)
        w0 = Base.get_world_counter()
        unsafe_store!(cglobal(:jl_world_counter, UInt), (w0 & ~IDXMASK) | (IDXMASK - UInt(8)))
        seg0 = Base.get_world_counter() >> IDXBITS
        for i in 1:8
            Core.eval(Main, :(\$(Symbol(:rollfn, i))() = \$i))
        end
        seg1 = Base.get_world_counter() >> IDXBITS
        @assert seg1 > seg0
        for i in 1:8
            @assert Base.invokelatest(getglobal(Main, Symbol(:rollfn, i))) == i
        end
        println("ROLLOVER OK")
        """
    out = read(`$(Base.julia_cmd()) --startup-file=no -e $code`, String)
    @test occursin("ROLLOVER OK", out)
end

@testset "three-point total order (asymmetric joins)" begin
    ordered(x, y, obs) = ccall(:jl_world_ordered_before, Cint, (Csize_t, Csize_t, Csize_t), x, y, obs) != 0
    w_pre = Base.get_world_counter()
    t1 = advance_into_segment(UInt[]) # close w_pre's run; the trunk continues
    a = new_segment([w_pre]) + UInt(1)          # side branch A forked at w_pre
    b = new_segment([w_pre]) + UInt(1)          # side branch B forked at w_pre
    t2 = advance_into_segment([a - UInt(1)])    # spine merges A
    t3 = advance_into_segment([b - UInt(1)])    # spine merges B
    obs = Base.get_world_counter()
    @test !reaches(a, b) && !reaches(b, a)
    # if one world sees the other, then it comes later
    @test ordered(w_pre, a, obs) && !ordered(a, w_pre, obs)
    @test ordered(a, t2, obs) && ordered(b, t3, obs)
    # otherwise, a side branch comes after everything on the trunk before the point where it was
    # merged, and before everything after that
    @test ordered(t1, a, obs) && !ordered(a, t1, obs)
    @test ordered(a, b, obs) && !ordered(b, a, obs) # A merged before B
    @test ordered(a, t3, obs) && !ordered(t3, a, obs)
    # worlds that were merged at the same point are ordered as they are on their side branch
    x1 = new_segment([w_pre]) + UInt(1)
    x2 = new_segment([w_pre]) + UInt(1)
    z = new_segment([x1, x2]) # z's trunk is x1's branch; x2 is its side branch
    advance_into_segment([z])
    obs2 = Base.get_world_counter()
    @test !reaches(x1, x2) && !reaches(x2, x1)
    @test ordered(x1, x2, obs2) && !ordered(x2, x1, obs2)
    @test ordered(x2, z, obs2) && !ordered(z, x1, obs2)
end

@testset "inference and compilation at branch worlds" begin
    sib2 = new_segment([w_preadvance]) + UInt(1)
    # calling a function on a branch for the first time also infers, compiles and caches it there
    @test Base.invoke_in_world(sib2, fresh_branch_fn, 21) == 42
    # the CodeInstance is valid at sib2
    mi = only(Base.specializations(only(methods(fresh_branch_fn))))
    found_ci = false
    ci = isdefined(mi, :cache) ? mi.cache : nothing
    while ci !== nothing
        if in_range(sib2, ci.min_world, ci.max_world)
            found_ci = true
        end
        ci = isdefined(ci, :next) ? ci.next : nothing
    end
    @test found_ci
    # the function still works on the spine
    @test fresh_branch_fn(21) == 42
    @test Base.infer_return_type(fresh_branch_fn, (Int,); world=sib2) == Int
    # replacing a method on the spine has no effect on the branch
    @test g_frozen() == 2
    @test Base.invoke_in_world(sib2, g_frozen) == 1
end

# World tokens, which can be used in place of a raw world age
wt_f() = 1
const wt_tok1 = Base.world_token()
wt_f() = 2
@testset "WorldToken (in-process)" begin
    @test wt_tok1 isa Core.WorldToken
    @test wt_f() == 2
    @test Base.invoke_in_world(wt_tok1, wt_f) == 1
    @test Base.invoke_in_world(wt_tok1.world, wt_f) == 1
    @test Base.invoke_in_world(wt_tok1, sort, [3, 1, 2]; rev=true) == [3, 2, 1] # kwargs path accepts tokens
end

include("precompile_utils.jl")
precompile_test_harness("WorldToken precompilation") do load_path
    write(joinpath(load_path, "WTokenPkg.jl"),
          """
          module WTokenPkg
          wfn() = 1
          sfn(::Any) = 1
          cfn(x) = sfn(x)
          const tok = Base.world_token()
          gfn() = 1
          sfn(::Int) = 2
          const tok2 = Base.world_token()
          precompile(cfn, (Int,))
          end
          """)
    @test !isa(Base.compilecache(Base.PkgId("WTokenPkg")), Base.PrecompilableError)
    @eval using WTokenPkg
    invokelatest() do
        @test WTokenPkg.tok isa Core.WorldToken
        # the worlds of the tokens were translated to segments of the image
        @test wseg(WTokenPkg.tok.world) != wseg(unsafe_load(cglobal(:jl_require_world, UInt)))
        @test wseg(WTokenPkg.tok.world) != wseg(Base.get_world_counter())
        # `gfn` was defined after tok, but before tok2
        @test Base.invoke_in_world(WTokenPkg.tok, WTokenPkg.wfn) == 1
        @test_throws MethodError Base.invoke_in_world(WTokenPkg.tok, WTokenPkg.gfn)
        @test Base.invoke_in_world(WTokenPkg.tok2, WTokenPkg.wfn) == 1
        @test Base.invoke_in_world(WTokenPkg.tok2, WTokenPkg.gfn) == 1
        # the precompiled code uses a method that was added after tok, so it does not apply
        # there and the caller gets inferred again
        @test invokelatest(WTokenPkg.cfn, 1) == 2
        @test Base.invoke_in_world(WTokenPkg.tok2, WTokenPkg.cfn, 1) == 2
        @test Base.invoke_in_world(WTokenPkg.tok, WTokenPkg.cfn, 1) == 1
        # tokens do not see methods that were replaced after loading
        @eval WTokenPkg wfn() = 42
        @test invokelatest(WTokenPkg.wfn) == 42
        @test Base.invoke_in_world(WTokenPkg.tok, WTokenPkg.wfn) == 1
        @test Base.invoke_in_world(WTokenPkg.tok2, WTokenPkg.wfn) == 1
    end
    # A package with a token that depends on another one. Its world history refers to the
    # segments of that package's image.
    write(joinpath(load_path, "WTokenNested.jl"),
          """
          module WTokenNested
          using WTokenPkg
          nfn() = WTokenPkg.wfn() + 100
          const ntok = Base.world_token()
          end
          """)
    @test !isa(Base.compilecache(Base.PkgId("WTokenNested")), Base.PrecompilableError)
    @eval using WTokenNested
    invokelatest() do
        @test WTokenNested.ntok isa Core.WorldToken
        # in the latest world, nfn sees the wfn that was redefined in this session, so its
        # precompiled code is invalid
        @test invokelatest(WTokenNested.nfn) == 142
        # at the token, nfn sees the original wfn
        @test Base.invoke_in_world(WTokenNested.ntok, WTokenNested.nfn) == 101
        # the code for that is valid at the token, but not in the latest world
        nmi = only(Base.specializations(only(methods(WTokenNested.nfn))))
        found_token_ci = false
        nci = isdefined(nmi, :cache) ? nmi.cache : nothing
        while nci !== nothing
            if in_range(WTokenNested.ntok.world, nci.min_world, nci.max_world) &&
               !in_range(Base.get_world_counter(), nci.min_world, nci.max_world)
                found_token_ci = true
            end
            nci = isdefined(nci, :next) ? nci.next : nothing
        end
        @test found_token_ci
        # the token of the dependency still works and does not see WTokenNested
        @test Base.invoke_in_world(WTokenPkg.tok, WTokenPkg.wfn) == 1
        @test_throws MethodError Base.invoke_in_world(WTokenPkg.tok2, WTokenNested.nfn)
    end
    # Bindings and `using`s of the package also keep the worlds at which they changed
    write(joinpath(load_path, "WTokenBind.jl"),
          """
          module WTokenBind
          module Sub
          export subname
          const subname = 7
          end
          const cv = 1
          const cw = 10
          const tokb = Base.world_token()
          Base.delete_binding(@__MODULE__, :cv) # replacing it directly is an error here
          const cv = 2
          using .Sub
          end
          """)
    @test !isa(Base.compilecache(Base.PkgId("WTokenBind")), Base.PrecompilableError)
    @eval using WTokenBind
    invokelatest() do
        # a constant that was replaced after the token was created
        @test invokelatest(getglobal, WTokenBind, :cv) == 2
        @test Base.invoke_in_world(WTokenBind.tokb, getglobal, WTokenBind, :cv) == 1
        # a name from a package that was only used after the token was created
        @test invokelatest(getglobal, WTokenBind, :subname) == 7
        @test_throws UndefVarError Base.invoke_in_world(WTokenBind.tokb, getglobal, WTokenBind, :subname)
        # a constant that was replaced after loading
        @eval WTokenBind const cw = 20
        @test invokelatest(getglobal, WTokenBind, :cw) == 20
        @test Base.invoke_in_world(WTokenBind.tokb, getglobal, WTokenBind, :cw) == 10
    end
    # Code that uses an imported name which was deleted before its package is loaded is only
    # valid at the token
    write(joinpath(load_path, "WTokenExport.jl"),
          """
          module WTokenExport
          export exported
          const exported = 1
          const other = 2
          end
          """)
    write(joinpath(load_path, "WTokenImport.jl"),
          """
          module WTokenImport
          using WTokenExport
          using WTokenExport: other
          get() = exported
          get_other() = other
          precompile(get, ())
          precompile(get_other, ())
          const tok = Base.world_token()
          end
          """)
    @test !isa(Base.compilecache(Base.PkgId("WTokenExport")), Base.PrecompilableError)
    @test !isa(Base.compilecache(Base.PkgId("WTokenImport")), Base.PrecompilableError)
    @eval using WTokenExport
    invokelatest() do
        Base.delete_binding(WTokenExport, :exported)
        Base.delete_binding(WTokenExport, :other)
    end
    @eval using WTokenImport
    invokelatest() do
        @test !isdefined(WTokenImport, :exported)
        for (f, val) in ((WTokenImport.get, 1), (WTokenImport.get_other, 2))
            @test_throws UndefVarError f()
            @test Base.invoke_in_world(WTokenImport.tok, f) == val
            @test_throws UndefVarError f()
        end
    end
end

# Packages that share a function which is defined in one of them, and tokens that
# must see the methods of their own dependencies, and only those
precompile_test_harness("WorldToken and other packages") do load_path
    function write_package(name, body)
        write(joinpath(load_path, "$name.jl"), "module $name\n$body\nend\n")
        @test !isa(Base.compilecache(Base.PkgId(name)), Base.PrecompilableError)
    end
    # the world tokens' view of `f(x)`, without and with a compiled caller
    at(tok, f, args...) = Base.invoke_in_world(tok, f, args...)

    write_package("WTBase", """
        f(::Any) = 0
        call(x) = f(x)
        g(::Any) = 0
        callg(x) = g(x)
        k(::Any) = 0
        callk(x) = k(x)
        const tok = Base.world_token()""")
    write_package("WTExt", """
        using WTBase
        WTBase.f(::Int) = 1
        WTBase.g(::Int) = 1
        precompile(WTBase.call, (Int,))
        const tok = Base.world_token()""")
    write_package("WTPlain", """
        using WTBase
        plain() = 17
        WTBase.g(::Integer) = 2""")
    write_package("WTPlainUser", """
        using WTPlain
        user() = WTPlain.plain() + 1
        precompile(user, ())
        const tok = Base.world_token()""")

    @eval using WTBase
    @eval session_call(x) = WTBase.f(x)
    invokelatest() do
        @test WTBase.f(1) == WTBase.call(1) == 0
        @eval WTBase.f(::Number) = 2 # not visible to any token
    end
    invokelatest() do
        @test WTBase.f(1) == WTBase.call(1) == session_call(1) == 2
    end
    @testset "loading a package with tokens updates existing code" begin
        @eval using WTExt
        invokelatest() do
            @test WTBase.f(1) == WTBase.call(1) == session_call(1) == 1
            @test WTBase.f(1.0) == WTBase.call(1.0) == session_call(1.0) == 2
            @test at(WTExt.tok, WTBase.f, 1) == at(WTExt.tok, WTBase.call, 1) == 1
            @test at(WTExt.tok, WTBase.f, 1.0) == at(WTExt.tok, WTBase.call, 1.0) == 0
            @test at(WTBase.tok, WTBase.f, 1) == at(WTBase.tok, WTBase.call, 1) == 0
        end
    end
    @testset "dependencies without tokens" begin
        @eval using WTPlainUser, WTPlain
        invokelatest() do
            @test WTPlainUser.user() == 18
            @test at(WTPlainUser.tok, WTPlain.plain) == 17
            @test at(WTPlainUser.tok, WTPlainUser.user) == 18
            @test at(WTPlainUser.tok, WTBase.callg, 1) == at(WTPlainUser.tok, WTBase.g, 1) == 2
            @test at(WTExt.tok, WTBase.callg, 1) == at(WTExt.tok, WTBase.g, 1) == 1
            @test WTBase.callg(1) == WTBase.g(1) == 1 # more specific
            @test_throws MethodError at(WTExt.tok, WTPlain.plain)
        end
    end
    @testset "loading an unrelated package does not affect tokens" begin
        write_package("WTFloat", """
            using WTBase
            WTBase.k(::AbstractFloat) = 10
            const tok = Base.world_token()""")
        write_package("WTFloat64", """
            using WTBase
            WTBase.k(::Float64) = 20
            const tok = Base.world_token()""")
        @eval using WTFloat
        invokelatest() do
            @test at(WTFloat.tok, WTBase.k, 1.0) == at(WTFloat.tok, WTBase.callk, 1.0) == 10
        end
        @eval using WTFloat64
        invokelatest() do
            @test at(WTFloat.tok, WTBase.k, 1.0) == at(WTFloat.tok, WTBase.callk, 1.0) == 10
            @test at(WTFloat64.tok, WTBase.k, 1.0) == at(WTFloat64.tok, WTBase.callk, 1.0) == 20
            @test at(WTFloat64.tok, WTBase.k, 1f0) == at(WTFloat64.tok, WTBase.callk, 1f0) == 0
            @test at(WTBase.tok, WTBase.k, 1.0) == at(WTBase.tok, WTBase.callk, 1.0) == 0
            @test WTBase.k(1.0) == WTBase.callk(1.0) == 20
            @test WTBase.k(1f0) == WTBase.callk(1f0) == 10
        end
    end
end

precompile_test_harness("WorldToken and load order") do load_path
    function write_package(name, body)
        write(joinpath(load_path, "$name.jl"), "module $name\n$body\nend\n")
        @test !isa(Base.compilecache(Base.PkgId(name)), Base.PrecompilableError)
    end
    at(tok, f, args...) = Base.invoke_in_world(tok, f, args...)

    # `f`: Two packages define the same method, and the later one to be loaded wins.
    # `g`: One package defines a method that is more specific than that of the other.
    write_package("WTOBase", """
        f(::Any) = 0
        call(x) = f(x)
        g(::Any) = 0
        callg(x) = g(x)""")
    write_package("WTOne", "using WTOBase\nWTOBase.f(::Int) = 1\nconst tok = Base.world_token()")
    write_package("WTTwo", "using WTOBase\nWTOBase.f(::Int) = 2\nconst tok = Base.world_token()")
    write_package("WTInt", "using WTOBase\nWTOBase.g(::Int) = 1")
    write_package("WTInteger", "using WTOBase\nWTOBase.g(::Integer) = 2")
    write_package("WTOUser", """
        using WTOBase, WTInteger, WTInt
        const tok = Base.world_token()""")
    @eval using WTOBase, WTTwo
    invokelatest() do
        @test WTOBase.f(1) == WTOBase.call(1) == 2
    end
    @eval using WTOne, WTInt, WTInteger
    invokelatest() do
        @test WTOBase.f(1) == WTOBase.call(1) == 1
        @test at(WTOne.tok, WTOBase.f, 1) == at(WTOne.tok, WTOBase.call, 1) == 1
        @test at(WTTwo.tok, WTOBase.f, 1) == at(WTTwo.tok, WTOBase.call, 1) == 2
        # deleted and shadowed methods still exist for tokens
        @eval WTOBase.g(::Signed) = 3
        Base.delete_method(which(WTOBase.g, (Int,)))
    end
    @eval using WTOUser
    invokelatest() do
        @test WTOBase.g(1) == WTOBase.callg(1) == 3
        @test at(WTOUser.tok, WTOBase.g, 1) == at(WTOUser.tok, WTOBase.callg, 1) == 1
        @test at(WTOUser.tok, WTOBase.g, 0x1) == at(WTOUser.tok, WTOBase.callg, 0x1) == 2
        @test at(WTOne.tok, WTOBase.g, 1) == at(WTOne.tok, WTOBase.callg, 1) == 0
        # deleting the method that won does not affect the token that saw it, either
        Base.delete_method(which(WTOBase.f, (Int,)))
    end
    invokelatest() do
        @test at(WTOne.tok, WTOBase.f, 1) == at(WTOne.tok, WTOBase.call, 1) == 1
        @test at(WTTwo.tok, WTOBase.f, 1) == at(WTTwo.tok, WTOBase.call, 1) == 2
    end
end

precompile_test_harness("WorldToken and bindings of other packages") do load_path
    function write_package(name, body)
        write(joinpath(load_path, "$name.jl"), "module $name\n$body\nend\n")
        @test !isa(Base.compilecache(Base.PkgId(name)), Base.PrecompilableError)
    end
    at(tok, f, args...) = Base.invoke_in_world(tok, f, args...)

    write_package("WTBNames", """
        export name1, name2, name3
        const name1 = 1
        const name2 = 2
        global name3::Int = 3""")
    write_package("WTBOther", "export name4\nconst name4 = 4")
    write_package("WTBUser", """
        using WTBNames
        using WTBNames: name2 as explicit2
        uses1() = name1
        uses2() = explicit2
        uses3() = name3
        uses4() = name4
        uses5() = explicit2 + name1
        precompile(uses5, ())
        const tok = Base.world_token()""")
    write_package("WTBDependent", """
        using WTBUser, WTBNames
        dependent() = WTBUser.uses1() + name2
        const tok = Base.world_token()""")
    @eval using WTBNames, WTBUser, WTBOther
    invokelatest() do
        Core.eval(WTBUser, :(const WTBOther = $WTBOther))
        Core.eval(WTBUser, :(using .WTBOther))
        @eval WTBNames const name1 = 100
        @eval WTBNames const name2 = 200
    end
    invokelatest() do
        @test (WTBUser.uses1(), WTBUser.uses2(), WTBUser.uses3(), WTBUser.uses4(), WTBUser.uses5()) == (100, 200, 3, 4, 300)
        @test at(WTBUser.tok, WTBUser.uses1) == 1
        @test at(WTBUser.tok, WTBUser.uses2) == 2
        @test at(WTBUser.tok, WTBUser.uses3) == 3
        @test at(WTBUser.tok, WTBUser.uses5) == 3
        # imports that were added to the package in this session
        @test_throws UndefVarError at(WTBUser.tok, WTBUser.uses4)
        @test !at(WTBUser.tok, isdefined, WTBUser, :name4)
        @test at(WTBUser.tok, getglobal, WTBUser, :name1) == 1
        @test at(WTBUser.tok, getglobal, WTBUser, :explicit2) == 2
    end
    # this package is loaded with its dependencies already changed
    @eval using WTBDependent
    invokelatest() do
        @test WTBDependent.dependent() == 300
        @test at(WTBDependent.tok, WTBDependent.dependent) == 3
        @test at(WTBUser.tok, WTBUser.uses1) == 1
    end
end

precompile_test_harness("Precompiled code is used at a WorldToken") do load_path
    write(joinpath(load_path, "WTCode.jl"), """
        module WTCode
        const K = 3
        callee(x) = x + K
        f(x) = callee(x) * 2
        precompile(f, (Int,))
        const tok = Base.world_token()
        end""")
    @test !isa(Base.compilecache(Base.PkgId("WTCode")), Base.PrecompilableError)
    @eval using WTCode
    invokelatest() do
        mi = only(Base.specializations(only(methods(WTCode.f))))
        function ncodes(mi)
            isdefined(mi, :cache) || return 0
            n, code = 1, mi.cache
            while isdefined(code, :next)
                n, code = n + 1, code.next
            end
            return n
        end
        @test ncodes(mi) == 1
        ci = mi.cache
        @test in_range(WTCode.tok.world, ci.min_world, ci.max_world)
        @test in_range(Base.get_world_counter(), ci.min_world, ci.max_world)
        @test Base.invoke_in_world(WTCode.tok, WTCode.f, 1) == WTCode.f(1) == 8
        @test ncodes(mi) == 1
        # a change in this session does not affect the code's use at the token
        @eval WTCode callee(x) = 0
        @test invokelatest(WTCode.f, 1) == 0
        @test Base.invoke_in_world(WTCode.tok, WTCode.f, 1) == 8
        @test in_range(WTCode.tok.world, ci.min_world, ci.max_world)
        @test !in_range(Base.get_world_counter(), ci.min_world, ci.max_world)
        @test ncodes(mi) == 2
    end
end

precompile_test_harness("WorldToken and methods of other packages") do load_path
    function write_package(name, body)
        write(joinpath(load_path, "$name.jl"), "module $name\n$body\nend\n")
        @test !isa(Base.compilecache(Base.PkgId(name)), Base.PrecompilableError)
    end
    at(tok, f, args...) = Base.invoke_in_world(tok, f, args...)

    # `amb` becomes ambiguous for `Int` when WTMAmbiguous is loaded.
    write_package("WTMBase", """
        amb(::Union{Int, Float64}) = 5
        callamb(@nospecialize(x)) = amb(x)
        printamb(x) = string("<", callamb(x), ">")
        del(::Any) = 0
        calldel(x) = del(x)
        helper(x) = 1
        const tok = Base.world_token()""")
    write_package("WTMAmbiguous", "using WTMBase\nWTMBase.amb(::Union{Int, String}) = 6")
    write_package("WTMDeleted", "using WTMBase\nWTMBase.del(::Integer) = 1")
    write_package("WTMLessSpecific", "using WTMBase\nWTMBase.del(::Number) = 2")
    write_package("WTMGenerated", """
        using WTMBase
        @generated gen(x) = WTMBase.helper(x)
        @generated own(x) = later(x)
        later(x) = 7""")
    write_package("WTMUser", """
        using WTMBase, WTMDeleted, WTMLessSpecific, WTMGenerated
        @generated own(x) = later(x)
        later(x) = 8
        opaque() = Base.Experimental.@opaque x -> x + 1
        callopaque(x) = opaque()(x)
        const tok = Base.world_token()""")
    @eval using WTMBase, WTMDeleted, WTMAmbiguous
    invokelatest() do
        @test_throws MethodError WTMBase.callamb(1)
        @test_throws MethodError WTMBase.printamb(1)
        @test at(WTMBase.tok, WTMBase.callamb, 1) == 5
        @test at(WTMBase.tok, WTMBase.printamb, 1) == "<5>"
        @eval WTMBase helper(x) = 2
        Base.delete_method(which(WTMBase.del, (Integer,)))
    end
    # WTMUser sees a method that was deleted before the less specific one was loaded
    @eval using WTMLessSpecific, WTMGenerated, WTMUser
    invokelatest() do
        @test WTMBase.calldel(1) == 2
        @test at(WTMUser.tok, WTMBase.del, 1) == at(WTMUser.tok, WTMBase.calldel, 1) == 1
        @test at(WTMBase.tok, WTMBase.del, 1) == at(WTMBase.tok, WTMBase.calldel, 1) == 0
        # The body of a generated function comes from the world of the caller's branch
        @test at(WTMUser.tok, WTMGenerated.gen, 1) == 1
        @test WTMGenerated.gen(1) == 2
        @test at(WTMUser.tok, WTMGenerated.gen, 1) == 1
        # The generator can use everything in its own package once that is loaded, whether or
        # not the package has tokens. A token taken in that same package predates its loading.
        @test WTMGenerated.own(1) == at(WTMUser.tok, WTMGenerated.own, 1) == 7
        @test WTMUser.own(1) == 8
        @test_throws UndefVarError at(WTMUser.tok, WTMUser.own, 1)
        @test WTMUser.callopaque(1) == at(WTMUser.tok, WTMUser.callopaque, 1) == 2
    end
end

precompile_test_harness("WorldToken and import resolution") do load_path
    function write_package(name, body)
        write(joinpath(load_path, "$name.jl"), "module $name\n$body\nend\n")
        @test !isa(Base.compilecache(Base.PkgId(name)), Base.PrecompilableError)
    end
    at(tok, f, args...) = Base.invoke_in_world(tok, f, args...)

    write_package("WTINames", "export x\nconst x = 1")
    # Validating the imports of one module resolves those of the other
    write_package("WTITwoModules", """
        module A; using WTINames; export x; end
        module B; using ..A: x; getx() = x; end
        const tok = Base.world_token()""")
    # Exporting an undefined name after a token
    write_package("WTIUndefined", """
        isdef() = @isdefined(undefined_name)
        const tok = Base.world_token()
        export undefined_name
        Base.invoke_in_world(tok, isdef)""")
    write_package("WTICycle", """
        import WTINames
        module Inner end
        isdef() = @isdefined(x)
        Core.eval(Inner, :(Base.Experimental.@reexport using WTINames))
        using .Inner
        Core.eval(Inner, :(import ..WTICycle: x))
        const tok = Base.world_token()
        const isdef_at_tok = Base.invoke_in_world(tok, isdef)""")
    # Uses names from Base, whose resolution is the same at each of the tokens
    write_package("WTIMany", """
        usesbase(x) = iseven(x) ? string(x) : ""
        const tok1 = Base.world_token()
        f1() = 1
        const tok2 = Base.world_token()
        f2() = 2
        const tok3 = Base.world_token()""")
    @eval using WTINames, WTIUndefined, WTICycle, WTIMany
    invokelatest(() -> @eval WTINames const x = 100)
    @eval using WTITwoModules
    invokelatest() do
        @test GC.enable(true)
        @test WTITwoModules.B.getx() == 100
        @test at(WTITwoModules.tok, WTITwoModules.B.getx) == 1
        @test !WTIUndefined.isdef()
        @test !at(WTIUndefined.tok, WTIUndefined.isdef)
        @test at(WTICycle.tok, WTICycle.isdef) == WTICycle.isdef_at_tok
        for tok in (WTIMany.tok1, WTIMany.tok2, WTIMany.tok3)
            @test at(tok, WTIMany.usesbase, 2) == "2"
        end
        @test WTIMany.usesbase(2) == "2"
        mi = only(Base.specializations(only(methods(WTIMany.usesbase))))
        @test !isdefined(mi.cache, :next)
    end
end

end # module WorldAgeSegments
