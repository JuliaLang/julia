# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test

include("setup_Compiler.jl")
include("irutils.jl")

# Test that the Core._apply_iterate bail path taints effects
function f_apply_bail(f)
    f(()...)
    return nothing
end
@test !Compiler.is_removable_if_unused(Base.infer_effects(f_apply_bail))
@test !fully_eliminated((Function,)) do f
    f_apply_bail(f)
    nothing
end

# Splatting an `Array` or `Memory` reads its elements: an `#undef` element throws
# `UndefRefError`, and the result depends on the current contents
splat_any(xs...) = xs
splat_one(x) = x
for T in (Vector{Any}, Memory{Any}, Vector{Vector{Float64}}, Vector{Union{}},
          Vector{Some{Any}}, # stored inline, but with a pointer that can be `#undef`
          AtomicMemory{Union{Int,Nothing}}, GenericMemory{K,Union{Int,Nothing}} where K)
    @test !Compiler.is_nothrow(Base.infer_effects(a -> splat_any(a...), (T,)))
end
for T in (Vector{Int}, Memory{Int}, AtomicMemory{Int}, Vector{Union{Int,Nothing}})
    @test Compiler.is_nothrow(Base.infer_effects(a -> splat_any(a...), (T,)))
    @test !Compiler.is_consistent(Base.infer_effects(a -> splat_any(a...), (T,)))
end
@test UndefRefError <: Base.infer_exception_type(a -> splat_one(a...), (Vector{Vector{Float64}},))
splat_undef_unused() = (splat_any(Vector{Any}(undef, 1)...); nothing)
@test !fully_eliminated(splat_undef_unused, ())
@test_throws UndefRefError splat_undef_unused()
const SPLAT_GLOBAL = Any[1]
@test !Compiler.is_consistent(Base.infer_effects(() -> splat_one(SPLAT_GLOBAL...), ()))

# `memoryrefget` throws `UndefRefError` for an `#undef` element: atomic memory boxes isbits
# unions, so they can be `#undef` there
for (T, order) in ((MemoryRef{Any}, :not_atomic), (MemoryRef{Some{Any}}, :not_atomic),
                   (Core.AtomicMemoryRef{Any}, :monotonic),
                   (Core.AtomicMemoryRef{Union{Int,Nothing}}, :monotonic))
    argtypes = Any[T, Core.Const(order), Core.Const(false)]
    @test !Compiler.builtin_nothrow(Compiler.fallback_lattice, Core.memoryrefget, argtypes, Any)
end
for (T, order) in ((MemoryRef{Int}, :not_atomic), (MemoryRef{Union{Int,Nothing}}, :not_atomic),
                   (Core.AtomicMemoryRef{Int}, :monotonic))
    argtypes = Any[T, Core.Const(order), Core.Const(false)]
    @test Compiler.builtin_nothrow(Compiler.fallback_lattice, Core.memoryrefget, argtypes, Any)
end
@test UndefRefError <: Base.infer_exception_type(m -> m[1], (AtomicMemory{Union{Int,Nothing}},))

# these builtins check the memory order also if the bounds check is disabled
for T in (Memory{Int}, AtomicMemory{Int}),
    order in (:not_atomic, :unordered, :monotonic, :acquire, :release, :acquire_release, :sequentially_consistent, :other),
    (f, args) in ((Core.memoryrefget, ()), (Core.const_memoryrefget, ()), (Core.memoryref_isassigned, ()),
                  (Core.memoryrefunset!, ()), (Core.memoryrefset!, (1,)))
    ref = memoryref(T(undef, 1))
    nothrow = try
        Base.inferencebarrier(f)(ref, args..., order, false)
        true
    catch err
        err isa ConcurrencyViolationError || rethrow()
        false
    end
    argtypes = Any[typeof(ref), map(Core.Const, args)..., Core.Const(order), Core.Const(false)]
    @test Compiler.builtin_nothrow(Compiler.fallback_lattice, f, argtypes, Any) === nothrow
end
@test !Compiler.builtin_nothrow(Compiler.fallback_lattice, Core.memoryrefget,
    Any[MemoryRef{Int}, Symbol, Core.Const(false)], Any)
@test !Compiler.builtin_nothrow(Compiler.fallback_lattice, Core.memoryrefget,
    Any[GenericMemoryRef{<:Any,Int}, Core.Const(:not_atomic), Core.Const(false)], Any)
memoryset_wrong_order(ref) = try
    Core.memoryrefset!(ref, 1, :monotonic, false)
    nothing
catch err
    typeof(err)
end
@test memoryset_wrong_order(memoryref(Memory{Int}(undef, 1))) === ConcurrencyViolationError

# Test that effect modeling for return_type doesn't incorrectly pick
# up the effects of the function being analyzed
f_throws() = error()
@noinline function return_type_unused(x)
    Compiler.return_type(f_throws, Tuple{})
    return x+1
end
@test Compiler.is_removable_if_unused(Base.infer_effects(return_type_unused, (Int,)))
@test fully_eliminated((Int,)) do x
    return_type_unused(x)
    return nothing
end

# Test that ambiguous calls don't accidentally get nothrow effect
ambig_effects_test(a::Int, b) = 1
ambig_effects_test(a, b::Int) = 1
ambig_effects_test(a, b) = 1
@test !Compiler.is_nothrow(Base.infer_effects(ambig_effects_test, (Int, Any)))
global ambig_unknown_type_global::Any = 1
@noinline function conditionally_call_ambig(b::Bool, a)
    if b
        ambig_effects_test(a, ambig_unknown_type_global)
    end
    return 0
end
@test !fully_eliminated((Bool,)) do b
    conditionally_call_ambig(b, 1)
    return nothing
end

# `supertype(::UnionAll)` can throw (its recursion hits `supertype(::Union)` for
# inputs like `Union{S,T} where {S,T}`), so it must be `:foldable` rather than
# `:total` and a dead call to it must not be eliminated (issue #61988)
@test Compiler.is_foldable(Base.infer_effects(supertype, (UnionAll,)))
@test !Compiler.is_nothrow(Base.infer_effects(supertype, (UnionAll,)))
@test !fully_eliminated((UnionAll,)) do x
    supertype(x)
    return nothing
end
@test_throws MethodError (x -> (supertype(x); nothing))(Union{S,T} where {S,T})

# `DataType.super` is left unset for an instantiation in a package image, and filled
# on demand: a raw read that throws may succeed once the slot is filled, so neither
# the throw nor the `isdefined` answer may be folded
lazy_super_get(T) = getfield(T, :super)
lazy_super_isdef(T) = isdefined(T, :super)
let
    @test !Compiler.is_consistent(Base.infer_effects(lazy_super_get, (DataType,)))
    @test !Compiler.is_consistent(Base.infer_effects(lazy_super_isdef, (DataType,)))
    # some of the flags are only computed with the layout
    @test !Compiler.is_consistent(Base.infer_effects(T -> getfield(T, :flags), (DataType,)))
    # the other fields of a type are still foldable
    @test Compiler.is_foldable(Base.infer_effects(T -> getfield(T, :name), (DataType,)))
    # an object that may be a type but is not mutation free keeps the usual answer
    @test Compiler.is_consistent_if_inaccessiblememonly(Compiler.builtin_effects(Compiler.fallback_lattice,
        Core.isdefined, Any[Any, Symbol], Bool))
end

# Test that a missing methtable identification gets tainted
# appropriately
struct FCallback; f::Union{Nothing, Function}; end
f_invoke_callback(fc) = let f=fc.f; (f !== nothing && f(); nothing); end
@test !Compiler.is_removable_if_unused(Base.infer_effects(f_invoke_callback, (FCallback,)))
@test !fully_eliminated((FCallback,)) do fc
    f_invoke_callback(fc)
    return nothing
end

# @assume_effects override
const ___CONST_DICT___ = Dict{Any,Any}(Symbol(c) => i for (i, c) in enumerate('a':'z'))
Base.@assume_effects :foldable concrete_eval(
    f, args...; kwargs...) = f(args...; kwargs...)
@test fully_eliminated() do
    concrete_eval(getindex, ___CONST_DICT___, :a)
end

# :removable override
Base.@assume_effects :removable removable_call(
    f, args...; kwargs...) = f(args...; kwargs...)
@test fully_eliminated() do
    @noinline removable_call(getindex, ___CONST_DICT___, :a)
    nothing
end

# terminates_globally override
# https://github.com/JuliaLang/julia/issues/41694
Base.@assume_effects :terminates_globally function issue41694(x)
    res = 1
    0 ≤ x < 20 || error("bad fact")
    while x > 1
        res *= x
        x -= 1
    end
    return res
end
@test Compiler.is_foldable(Base.infer_effects(issue41694, (Int,)))
@test fully_eliminated() do
    issue41694(2)
end

Base.@assume_effects :terminates_globally function recur_termination1(x)
    x == 0 && return 1
    0 ≤ x < 20 || error("bad fact")
    return x * recur_termination1(x-1)
end
@test Compiler.is_foldable(Base.infer_effects(recur_termination1, (Int,)))
@test Compiler.is_terminates(Base.infer_effects(recur_termination1, (Int,)))
function recur_termination2()
    Base.@assume_effects :total !:terminates_globally
    recur_termination1(12)
end
@test fully_eliminated(recur_termination2)
@test fully_eliminated() do; recur_termination2(); end

Base.@assume_effects :terminates_globally function recur_termination21(x)
    x == 0 && return 1
    0 ≤ x < 20 || error("bad fact")
    return recur_termination22(x)
end
recur_termination22(x) = x * recur_termination21(x-1)
@test Compiler.is_foldable(Base.infer_effects(recur_termination21, (Int,)))
@test Compiler.is_foldable(Base.infer_effects(recur_termination22, (Int,)))
@test Compiler.is_terminates(Base.infer_effects(recur_termination21, (Int,)))
@test Compiler.is_terminates(Base.infer_effects(recur_termination22, (Int,)))
function recur_termination2x()
    Base.@assume_effects :total !:terminates_globally
    recur_termination21(12) + recur_termination22(12)
end
@test fully_eliminated(recur_termination2x)
@test fully_eliminated() do; recur_termination2x(); end

# the override of one method in a cycle covers the other cycle members it calls,
# also for the other callers of the cycle
Base.@assume_effects :terminates_globally function recur_termination31(x::Int)
    x > 0 || return 0
    return recur_termination32(x)
end
function recur_termination32(x::Int)
    while x > 100
        x -= 1
    end
    return recur_termination33(x - 1)
end
recur_termination33(x::Int) = recur_termination31(x)
@test Compiler.is_terminates(Base.infer_effects(x -> recur_termination33(x), (Int,)))
@test !Compiler.is_terminates(Base.infer_effects(x -> recur_termination32(x), (Int,)))

global recur_consistent_state::Int = 0
Base.@assume_effects :consistent function recur_consistent1(x::Int)
    x > 0 || return 0
    return recur_consistent2(x)
end
recur_consistent2(x::Int) = recur_consistent3(recur_consistent_state == 0 ? x - 1 : x - 2)
recur_consistent3(x::Int) = recur_consistent1(x)
@test Compiler.is_consistent(Base.infer_effects(x -> recur_consistent3(x), (Int,)))
@test !Compiler.is_consistent(Base.infer_effects(x -> recur_consistent2(x), (Int,)))

# and so does a call-site override
recur_callsite1(x::Int) = x > 0 ? (Base.@assume_effects :terminates_globally recur_callsite2(x)) : 0
function recur_callsite2(x::Int)
    while x > 100
        x -= 1
    end
    return recur_callsite1(x - 1)
end
@test Compiler.is_terminates(Base.infer_effects(x -> recur_callsite1(x), (Int,)))

# the effects of a cycle member must not make a call into it look safer than it is:
# this call throws a `MethodError` unless `length(xs) == 1`
Base.@assume_effects :removable recur_removable1(x::Int) = x > 0 ? recur_removable2(Int[x - 1]) : nothing
function recur_removable2(xs::Vector{Int})
    recur_removable1(xs...)
    return nothing
end
recur_removable3(xs::Vector{Int}) = recur_removable2(xs)
@test !Compiler.is_nothrow(Base.infer_effects(recur_removable3, (Vector{Int},)))
@test !fully_eliminated(recur_removable3, (Vector{Int},))

# a taint that a cycle member only acquires after another member has called it still
# reaches that caller, and the flags of its call
global recur_late_state::Int = 0
Base.@assume_effects :terminates_globally function recur_late1(x::Int)
    x > 0 || return 0
    recur_late2(x - 1)
    global recur_late_state = x
    return 0
end
recur_late2(x::Int) = (recur_late1(x); 0)
recur_late3(x::Int) = recur_late2(x)
Base.infer_effects(x -> recur_late1(x), (Int,)) # start the cycle at `recur_late1`
@test !Compiler.is_effect_free(Base.infer_effects(recur_late3, (Int,)))
@test !fully_eliminated(recur_late3, (Int,))

# and so does a frame that calls itself
const recur_self_count = Ref(0)
Base.@assume_effects :terminates_globally function recur_self(x::Int)
    x > 0 || return 0
    recur_self(x - 1)
    recur_self_count[] += 1
    return 0
end
@test any(isinvoke(:recur_self), only(Base.code_typed(recur_self, (Int,)))[1].code)

# a `:terminates_globally` caller lets an unused call into another cycle member be removed
Base.@assume_effects :terminates_globally function recur_dce1(x::Int)
    x > 0 || return 0
    recur_dce2(x - 1)
    return x
end
recur_dce2(x::Int) = (recur_dce1(x); 0)
# (`recur_dce1` is inlined here, and then nothing is left to call)
@test !any(x -> Meta.isexpr(x, :invoke), only(Base.code_typed(x -> recur_dce1(x), (Int,)))[1].code)

# an `@inbounds` call keeps such a taint of `:noub`, rather than taking on the callee's
# `:noub_if_noinbounds` override (`recur_noub_taint` keeps the return and exception types,
# which would revisit the call)
Base.@assume_effects :nothrow :terminates_globally recur_noub_taint() =
    (Base.llvmcall("ret void", Cvoid, Tuple{}); nothing)
Base.@assume_effects :noub_if_noinbounds function recur_noub1(x::Int)
    x > 0 || return 0
    recur_noub2(x - 1)
    recur_noub_taint()
    return 0
end
recur_noub2(x::Int) = (@inbounds recur_noub1(x); 0)
recur_noub3(x::Int) = recur_noub2(x)
Base.infer_effects(x -> recur_noub1(x), (Int,)) # start the cycle at `recur_noub1`
@test Base.infer_effects(recur_noub3, (Int,)).noub === Compiler.ALWAYS_FALSE

# while a `Base.@propagate_inbounds` caller leaves it conditional on its own caller
Base.@assume_effects :noub_if_noinbounds function recur_noub_prop1(x::Int)
    x > 0 || return 0
    recur_noub_prop2(x - 1)
    recur_noub_taint()
    return 0
end
Base.@propagate_inbounds recur_noub_prop2(x::Int) = (recur_noub_prop1(x); 0)
Base.@propagate_inbounds recur_noub_prop3(x::Int) = recur_noub_prop2(x)
Base.infer_effects(x -> recur_noub_prop1(x), (Int,)) # start the cycle at `recur_noub_prop1`
@test Base.infer_effects(recur_noub_prop3, (Int,)).noub === Compiler.NOUB_IF_NOINBOUNDS

# a frame that calls itself under `@inbounds` turns the conditional `:noub` it only
# acquires after that call into a taint, as a cycle would
Base.@assume_effects :noub_if_noinbounds :nothrow :terminates_globally recur_noub_cond_taint() =
    (Base.llvmcall("ret void", Cvoid, Tuple{}); nothing)
Base.@propagate_inbounds function recur_noub_self(x::Int)
    x > 0 || return 0
    @inbounds recur_noub_self(x - 1)
    recur_noub_cond_taint()
    return 0
end
@test Base.infer_effects(x -> recur_noub_self(x), (Int,)).noub === Compiler.ALWAYS_FALSE

# without overrides, a taint that a cycle member acquires late reaches all members, also
# those that only call it through others
function recur_reach1(x::Int)
    x > 0 || return 0
    recur_reach2(x - 1)
    recur_noub_taint()
    return 0
end
recur_reach2(x::Int) = (recur_reach3(x); 0)
recur_reach3(x::Int) = (recur_reach1(x); 0)
Base.infer_effects(x -> recur_reach1(x), (Int,)) # start the cycle at `recur_reach1`
for f in (recur_reach1, recur_reach2, recur_reach3)
    effects = Base.infer_effects(x -> f(x), (Int,))
    @test !Compiler.is_noub(effects) && !Compiler.is_effect_free(effects)
end

# `:nortcall` override (https://github.com/JuliaLang/julia/issues/64893)
rtcall64893(@nospecialize(T)) = Core.Compiler.return_type(identity, Tuple{T})
Base.@assume_effects :nortcall nortcall64893(@nospecialize(T)) = rtcall64893(T)
@test !Compiler.is_nortcall(Base.infer_effects(rtcall64893, (Type,)))
@test Compiler.is_nortcall(Base.infer_effects(nortcall64893, (Type,)))
@test Base.infer_effects((Type,)) do T
    Base.@assume_effects :nortcall
    rtcall64893(T)
end |> Compiler.is_nortcall
@test Base.infer_effects((Type,)) do T
    Base.@assume_effects :nortcall rtcall64893(T)
end |> Compiler.is_nortcall
@test Base.infer_effects((Type,)) do T
    Base.@assume_effects :foldable !:nortcall
    rtcall64893(T)
end |> !Compiler.is_nortcall

# anonymous function support for `@assume_effects`
@test fully_eliminated() do
    map((2,3,4)) do x
        # this :terminates_locally allows this anonymous function to be constant-folded
        Base.@assume_effects :terminates_locally
        res = 1
        0 ≤ x < 20 || error("bad fact")
        while x > 1
            res *= x
            x -= 1
        end
        return res
    end
end

# `@assume_effects` in the code that a `@generated` function returns (issue #60711)
@generated generated_override(x) = x <: Integer ?
    :(Base.@assume_effects :total; rand()) : :(rand())
@test Compiler.is_foldable_nothrow(Base.infer_effects(generated_override, (Int,)))
@test !Compiler.is_consistent(Base.infer_effects(generated_override, (Float64,)))
@test fully_eliminated(() -> (generated_override(1); nothing))
@test !fully_eliminated(() -> (generated_override(1.0); nothing))
Base.@assume_effects :nothrow @generated generated_override_both() =
    :(Base.@assume_effects :effect_free; rand())
let effects = Base.infer_effects(generated_override_both)
    @test Compiler.is_nothrow(effects) && Compiler.is_effect_free(effects)
    @test !Compiler.is_consistent(effects)
end
# it applies to calls that lead back to the function, also from other functions
@generated generated_recur1(x) = quote
    Base.@assume_effects :terminates_globally
    x == 0 && return 1
    0 ≤ x < 20 || error("bad fact")
    return generated_recur2(x)
end
generated_recur2(x) = x * generated_recur1(x-1)
@test Compiler.is_foldable(Base.infer_effects(x -> generated_recur1(x), (Int,)))
@test Compiler.is_foldable(Base.infer_effects(x -> generated_recur2(x), (Int,)))
@test fully_eliminated(() -> generated_recur1(12) + generated_recur2(12))
# and in semi-concrete evaluation
@generated generated_recur3(x, n) = quote
    Base.@assume_effects :terminates_globally
    n == 0 ? x : x + generated_recur3(1.0, n - 1)
end
@test !any(isinvoke(:generated_recur3), get_code(x -> generated_recur3(x, 3), (Float64,)))
# but if a generator derives a `CodeInfo` from the code of some method, the settings
# of that method say nothing about the result
global generated_derived_count::Int = 0
generated_derived_callee() = 1
generated_derived_counting_callee() = (global generated_derived_count += 1)
Base.@assume_effects :total generated_derived_from() = generated_derived_callee()
const generated_derived_method = only(methods(generated_derived_from))
function generated_derived_gen(::UInt, ::Method, @nospecialize self)
    src = Base.uncompressed_ir(generated_derived_method)
    replace_callee(@nospecialize x) =
        x === GlobalRef(@__MODULE__, :generated_derived_callee) ?
            GlobalRef(@__MODULE__, :generated_derived_counting_callee) :
        x isa Expr ? Expr(x.head, Any[replace_callee(a) for a in x.args]...) : x
    src.code = Any[replace_callee(x) for x in src.code]
    return src
end
@eval function generated_derived()
    $(Expr(:meta, :generated, generated_derived_gen))
    $(Expr(:meta, :generated_only))
end
@test !Compiler.is_effect_free(Base.infer_effects(generated_derived))
(() -> (generated_derived(); nothing))()
@test generated_derived_count == 1

# control flow backedge should taint `terminates`
@test Base.infer_effects((Int,)) do n
    for i = 1:n; end
end |> !Compiler.is_terminates
@test Base.infer_effects((Bool,)) do c
    c && return 1
    @label L
    @goto L
end |> !Compiler.is_terminates

# interprocedural-recursion should taint `terminates` **appropriately**
function sumrecur(a, x)
    isempty(a) && return x
    return sumrecur(Base.tail(a), x + first(a))
end
@test Base.infer_effects(sumrecur, (Tuple{Int,Int,Int},Int)) |> Compiler.is_terminates
@test Base.infer_effects(sumrecur, (Tuple{Int,Int,Int,Vararg{Int}},Int)) |> !Compiler.is_terminates

# https://github.com/JuliaLang/julia/issues/45781
@test Base.infer_effects((Float32,)) do a
    out1 = promote_type(Irrational{:π}, Bool)
    out2 = sin(a)
    out1, out2
end |> Compiler.is_terminates

# refine :consistent-cy effect inference using the return type information
@test Base.infer_effects((Any,)) do x
    taint = Ref{Any}(x) # taints :consistent-cy, but will be adjusted
    throw(taint)
end |> Compiler.is_consistent
@test Base.infer_effects((Int,)) do x
    if x < 0
        taint = Ref(x) # taints :consistent-cy, but will be adjusted
        throw(DomainError(x, taint))
    end
    return nothing
end |> Compiler.is_consistent
@test Base.infer_effects((Int,)) do x
    if x < 0
        taint = Ref(x) # taints :consistent-cy, but will be adjusted
        throw(DomainError(x, taint))
    end
    return x == 0 ? nothing : x # should `Union` of isbitstype objects nicely
end |> Compiler.is_consistent
@test Base.infer_effects((Symbol,Any)) do s, x
    if s === :throw
        taint = Ref{Any}(":throw option given") # taints :consistent-cy, but will be adjusted
        throw(taint)
    end
    return s # should handle `Symbol` nicely
end |> Compiler.is_consistent
@test Base.infer_effects((Int,)) do x
    return Ref(x)
end |> !Compiler.is_consistent
@test Base.infer_effects((Int,)) do x
    return x < 0 ? Ref(x) : nothing
end |> !Compiler.is_consistent
@test Base.infer_effects((Int,)) do x
    if x < 0
        throw(DomainError(x, lazy"$x is negative"))
    end
    return nothing
end |> Compiler.is_foldable
# an allocation that is returned as an element of a `SimpleVector`
@noinline new_in_svec(n::Int) = Core.svec(Ref(n))
@noinline new_in_svec_field(n::Int) = Some(Core.svec(Ref(n)))
@test !Compiler.is_consistent(Base.infer_effects(new_in_svec, (Int,)))
@test !Compiler.is_consistent(Base.infer_effects(new_in_svec_field, (Int,)))
@test !(() -> new_in_svec(1) === new_in_svec(1))()
@test !(() -> new_in_svec_field(1) === new_in_svec_field(1))()
@test Base.infer_effects((Int,)) do x
    return Core.svec(Ref(x)[], :a) # the `Ref` is not returned
end |> Compiler.is_consistent

# a `NamedTuple` of unknown type can hold a mutable object
struct NamedTupleField
    nt::NamedTuple
end
const global_namedtuple_field = NamedTupleField((a = Ref(1),))
read_namedtuple_field(x) = (x.nt.a::Base.RefValue{Int})[]
read_global_namedtuple_field() = read_namedtuple_field(global_namedtuple_field)
@test !Compiler.is_consistent(Base.infer_effects(read_namedtuple_field, (NamedTupleField,)))
@test read_global_namedtuple_field() == 1
global_namedtuple_field.nt.a[] = 2
@test read_global_namedtuple_field() == 2
@noinline function write_namedtuple!(@nospecialize(nt::NamedTuple{(:a,)}))
    a = nt.a
    a isa Base.RefValue{Int} && (a[] = 3)
    return nothing
end
call_write_namedtuple!(@nospecialize(x)) = (x isa NamedTuple{(:a,)} && write_namedtuple!(x); nothing)
@test !Compiler.is_effect_free(Base.infer_effects(write_namedtuple!, (NamedTuple{(:a,)},)))
call_write_namedtuple!(global_namedtuple_field.nt)
@test global_namedtuple_field.nt.a[] == 3
@noinline new_in_namedtuple(n::Int) = NamedTupleField((a = Ref(n),))
@test !Compiler.is_consistent(Base.infer_effects(new_in_namedtuple, (Int,)))
@test !(() -> new_in_namedtuple(1) === new_in_namedtuple(1))()

# :the_exception expression should taint :consistent-cy
global inconsistent_var::Int = 42
function throw_inconsistent() # this is still :consistent
    throw(inconsistent_var)
end
function catch_inconsistent()
    try
        throw_inconsistent()
    catch err
        err
    end
end
@test !Compiler.is_consistent(Base.infer_effects(catch_inconsistent))
cache_inconsistent() = catch_inconsistent()
function compare_inconsistent()
    a = cache_inconsistent()
    global inconsistent_var = 0
    b = cache_inconsistent()
    global inconsistent_var = 42
    return a === b
end
@test !compare_inconsistent()
# return type information shouldn't be able to refine it also
function catch_inconsistent(x::T) where T
    v = x
    try
        throw_inconsistent()
    catch err
        v = err::T
    end
    return v
end
@test !Compiler.is_consistent(Base.infer_effects(catch_inconsistent, (Int,)))
cache_inconsistent(x) = catch_inconsistent(x)
function compare_inconsistent(x::T) where T
    x = one(T)
    a = cache_inconsistent(x)
    global inconsistent_var = 0
    b = cache_inconsistent(x)
    global inconsistent_var = 42
    return a === b
end
@test !compare_inconsistent(3)

# Effect modeling for Core.compilerbarrier
@test Base.infer_effects(Base.inferencebarrier, Tuple{Any}) |> Compiler.is_removable_if_unused

# effects modeling for allocation/access of uninitialized fields
struct Maybe{T}
    x::T
    Maybe{T}() where T = new{T}()
    Maybe{T}(x) where T = new{T}(x)
    Maybe(x::T) where T = new{T}(x)
end
Base.getindex(x::Maybe) = x.x
struct SyntacticallyDefined{T}
    x::T
end
@test Base.infer_effects() do
    Maybe{Int}()
end |> !Compiler.is_consistent
@test Base.infer_effects() do
    Maybe{Int}()[]
end |> !Compiler.is_consistent
@test !fully_eliminated() do
    Maybe{Int}()[]
end
@test Base.infer_effects() do
    Maybe{String}()
end |> Compiler.is_consistent
@test Base.infer_effects() do
    Maybe{String}()[]
end |> Compiler.is_consistent
@test Base.infer_effects() do
    Maybe{Some{Base.RefValue{Int}}}()
end |> Compiler.is_consistent
# a `Union` field may be stored inline, too
@test Base.infer_effects() do
    Maybe{Union{Int,Float64}}()
end |> !Compiler.is_consistent
@test Base.infer_effects() do
    Maybe{Union{Int,String}}()
end |> Compiler.is_consistent
mutable struct UninitField{T}
    a::Int
    x::T
    UninitField{T}() where T = new{T}(1)
end
@noinline getfield_a(x::UninitField) = x.a
@noinline read_uninit(::Type{T}) where T = (x = UninitField{T}(); getfield_a(x) == 1 ? x.x : nothing)
read_uninit_union() = read_uninit(Union{Int,Float64})
@test Base.infer_effects(read_uninit_union) |> !Compiler.is_consistent
@test !fully_eliminated() do
    read_uninit_union() # this call shouldn't be concrete evaluated
end
# whether the field is stored inline may depend on a type that isn't known
@test Base.infer_effects((Type{<:Real},)) do T
    Maybe{T}()
end |> !Compiler.is_consistent
read_uninit_unknown() = (T = Ref{Any}(Int); read_uninit(T[])::Int)
@test Base.infer_effects(read_uninit_unknown) |> !Compiler.is_consistent
@test !fully_eliminated() do
    read_uninit_unknown() # this call shouldn't be concrete evaluated
end
struct UninitUnknown{T,S}
    x::T
    y::S
    z::Union{Nothing,Vector{T}}
    UninitUnknown{T,S}(x) where {T,S} = new{T,S}(x)
end
@eval new_uninit_unknown(::Type{T}, ::Type{S}, x) where {T,S} =
    $(Expr(:new, :(UninitUnknown{T,S}), :x))
for (S, consistent) in (Int => false, Union{Int,Float64} => false, Union{Int,String} => true, String => true)
    @test Compiler.is_consistent(Base.infer_effects(new_uninit_unknown, (Type{<:Real},Type{S},Any))) == consistent
end
# the field type of an uninitialized inline field may have no layout
mutable struct UninitSubArray{T<:Real}
    a::Int
    v::SubArray{T,1,Vector{T},Tuple{UnitRange{Int}},true}
    UninitSubArray{T}(a) where {T<:Real} = new{T}(a)
end
@test Base.infer_return_type((Any,)) do T
    UninitSubArray{T}(1)
end == UninitSubArray
let f() = Maybe{String}()[]
    @test Base.return_types() do
        f() # this call should be concrete evaluated
    end |> only === Union{}
end
@test Base.infer_effects() do
    Ref{Int}()
end |> !Compiler.is_consistent
@test Base.infer_effects() do
    Ref{Int}()[]
end |> !Compiler.is_consistent
@test !fully_eliminated() do
    Ref{Int}()[]
end
@test Base.infer_effects() do
    Ref{String}()[]
end |> Compiler.is_consistent
let f() = Ref{String}()[]
    @test Base.return_types() do
        f() # this call should be concrete evaluated
    end |> only === Union{}
end
@test Base.infer_effects((SyntacticallyDefined{Float64}, Symbol)) do w, s
    getfield(w, s)
end |> Compiler.is_foldable

# effects propagation for `Core.invoke` calls
# https://github.com/JuliaLang/julia/issues/44763
global x44763::Int = 0
increase_x44763!(n) = (global x44763; x44763 += n)
invoke44763(x) = @invoke increase_x44763!(x)
@test Base.return_types() do
    invoke44763(42)
end |> only === Int
@test x44763 == 0

# `@inbounds`/`@boundscheck` expression should taint :consistent correctly
# https://github.com/JuliaLang/julia/issues/48099
function A1_inbounds()
    r = 0
    @inbounds begin
        @boundscheck r += 1
    end
    return r
end
@test !Compiler.is_consistent(Base.infer_effects(A1_inbounds))

# Test that purity doesn't try to accidentally run unreachable code due to
# boundscheck elimination
function f_boundscheck_elim(n)
    # Inbounds here assumes that this is only ever called with `n==0`, but of
    # course the compiler has no way of knowing that, so it must not attempt
    # to run the `@inbounds getfield(sin, 1)` that `ntuple` generates.
    ntuple(x->(@inbounds ()[x]), n)
end
@test !Compiler.is_noub(Base.infer_effects(f_boundscheck_elim, (Int,)))
@test Tuple{} <: only(Base.return_types(f_boundscheck_elim, (Int,)))

# Test that purity modeling doesn't accidentally introduce new world age issues
f_redefine_me(x) = x+1
f_call_redefine() = f_redefine_me(0)
f_mk_opaque() = Base.Experimental.@opaque ()->Base.inferencebarrier(f_call_redefine)()
const op_capture_world = f_mk_opaque()
f_redefine_me(x) = x+2
@test op_capture_world() == 1
@test f_mk_opaque()() == 2

# backedge insertion for Any-typed, effect-free frame
const CONST_DICT = let d = Dict()
    for c in 'A':'z'
        push!(d, c => Int(c))
    end
    d
end
Base.@assume_effects :foldable getcharid(c) = CONST_DICT[c]
@noinline callf(f, args...) = f(args...)
function entry_to_be_invalidated(c)
    return callf(getcharid, c)
end
@test Base.infer_effects((Char,)) do x
    entry_to_be_invalidated(x)
end |> Compiler.is_foldable
@test fully_eliminated(; retval=97) do
    entry_to_be_invalidated('a')
end
getcharid(c) = CONST_DICT[c] # now this is not eligible for concrete evaluation
@test Base.infer_effects((Char,)) do x
    entry_to_be_invalidated(x)
end |> !Compiler.is_foldable
@test !fully_eliminated() do
    entry_to_be_invalidated('a')
end

@test !Compiler.builtin_nothrow(Compiler.fallback_lattice, Core.get_binding_type, Any[Rational{Int}, Core.Const(:foo)], Any)

# effects modeling for assignment to globals
global glob_assign_int::Int = 0
f_glob_assign_int() = global glob_assign_int = 1
let effects = Base.infer_effects(f_glob_assign_int, (); optimize=false)
    @test Compiler.is_consistent(effects)
    @test !Compiler.is_effect_free(effects)
    @test Compiler.is_nothrow(effects)
end
# effects modeling for setglobal!
global SETGLOBAL!_NOTHROW::Int = 0
let effects = Base.infer_effects(; optimize=false) do
        setglobal!(@__MODULE__, :SETGLOBAL!_NOTHROW, 42)
    end
    @test Compiler.is_consistent(effects)
    @test !Compiler.is_effect_free(effects)
    @test Compiler.is_nothrow(effects)
end

# we should taint `nothrow` if the binding doesn't exist and isn't fixed yet,
setglobal!_nothrow_undefinedyet() = setglobal!(@__MODULE__, :UNDEFINEDYET, 42)
let effects = Base.infer_effects(setglobal!_nothrow_undefinedyet)
    @test !Compiler.is_nothrow(effects)
end
@test_throws ErrorException setglobal!_nothrow_undefinedyet()
# This declares the binding as ::Any
@eval global_assignment_undefinedyet() = $(GlobalRef(@__MODULE__, :UNDEFINEDYET)) = 42
let effects = Base.infer_effects(global_assignment_undefinedyet)
    @test Compiler.is_nothrow(effects)
end
# Again with type mismatch
global UNDEFINEDYET2::String = "0"
setglobal!_nothrow_undefinedyet2() = setglobal!(@__MODULE__, :UNDEFINEDYET2, 42)
@eval global_assignment_undefinedyet2() = $(GlobalRef(@__MODULE__, :UNDEFINEDYET2)) = 42
let effects = Base.infer_effects(global_assignment_undefinedyet2)
    @test !Compiler.is_nothrow(effects)
end
let effects = Base.infer_effects(setglobal!_nothrow_undefinedyet2)
    @test !Compiler.is_nothrow(effects)
end
@test_throws TypeError setglobal!_nothrow_undefinedyet2()

module ExportMutableGlobal
    global mutable_global_for_setglobal_test::Int = 0
    export mutable_global_for_setglobal_test
end
using .ExportMutableGlobal: mutable_global_for_setglobal_test
f_assign_imported() = global mutable_global_for_setglobal_test = 42
let effects = Base.infer_effects(f_assign_imported)
    @test !Compiler.is_nothrow(effects)
end
@test_throws ErrorException f_assign_imported()

# Nothrow for setfield!
mutable struct SetfieldNothrow
    x::Int
end
f_setfield_nothrow() = SetfieldNothrow(0).x = 1
let effects = Base.infer_effects(f_setfield_nothrow, ())
    @test Compiler.is_nothrow(effects)
    @test Compiler.is_effect_free(effects) # see EFFECT_FREE_IF_INACCESSIBLEMEMONLY
end

# even if 2-arg `getfield` may throw, it should be still `:consistent`
@test Compiler.is_consistent(Base.infer_effects(getfield, (NTuple{5, Float64}, Int)))

# SimpleVector allocation is consistent
@test Compiler.is_consistent(Base.infer_effects(Core.svec))
@test Base.infer_effects() do
    Core.svec(nothing, 1, "foo")
end |> Compiler.is_consistent

# fastmath operations are in-`:consistent`
@test !Compiler.is_consistent(Base.infer_effects((a,b)->@fastmath(a+b), (Float64,Float64)))

# issue 46122: @assume_effects for @ccall
@test Base.infer_effects((Vector{Int},)) do a
    Base.@assume_effects :effect_free @ccall this_call_does_not_really_exist(a::Any)::Ptr{Int}
end |> Compiler.is_effect_free

# `getfield_effects` handles access to union object nicely
let 𝕃 = Compiler.fallback_lattice
    getfield_effects = Compiler.getfield_effects
    @test Compiler.is_consistent(getfield_effects(𝕃, Any[Some{String}, Core.Const(:value)], String))
    @test Compiler.is_consistent(getfield_effects(𝕃, Any[Some{Symbol}, Core.Const(:value)], Symbol))
    @test Compiler.is_consistent(getfield_effects(𝕃, Any[Union{Some{Symbol},Some{String}}, Core.Const(:value)], Union{Symbol,String}))
end
@test Base.infer_effects((Bool,)) do c
    obj = c ? Some{String}("foo") : Some{Symbol}(:bar)
    return getfield(obj, :value)
end |> Compiler.is_consistent

# getfield is nothrow when bounds checking is turned off
@test Base.infer_effects((Tuple{Int,Int},Int)) do t, i
    getfield(t, i, false)
end |> Compiler.is_nothrow
@test Base.infer_effects((Tuple{Int,Int},Symbol)) do t, i
    getfield(t, i, false)
end |> Compiler.is_nothrow
@test Base.infer_effects((Tuple{Int,Int},String)) do t, i
    getfield(t, i, false) # invalid name type
end |> !Compiler.is_nothrow

@test Base.infer_effects((Some{Any},)) do some
    getfield(some, 1, :not_atomic)
end |> Compiler.is_nothrow
@test Base.infer_effects((Some{Any},)) do some
    getfield(some, 1, :invalid_atomic_spec)
end |> !Compiler.is_nothrow
@test Base.infer_effects((Some{Any},Bool)) do some, boundscheck
    getfield(some, 1, boundscheck)
end |> Compiler.is_nothrow
@test Base.infer_effects((Some{Any},Bool)) do some, boundscheck
    getfield(some, 1, :not_atomic, boundscheck)
end |> Compiler.is_nothrow
@test Base.infer_effects((Some{Any},Bool)) do some, boundscheck
    getfield(some, 1, :invalid_atomic_spec, boundscheck)
end |> !Compiler.is_nothrow
@test Base.infer_effects((Some{Any},Any)) do some, boundscheck
    getfield(some, 1, :not_atomic, boundscheck)
end |> !Compiler.is_nothrow
mutable struct GetfieldNothrowAtomic; @atomic x::Int; end
@test Base.infer_effects((GetfieldNothrowAtomic,)) do a
    getfield(a, 1, :not_atomic, false)
end |> !Compiler.is_nothrow
@test Base.infer_effects((GetfieldNothrowAtomic,)) do a
    getfield(a, 1, false)
end |> Compiler.is_nothrow
@test Base.infer_effects((GetfieldNothrowAtomic,)) do a
    getfield(a, :x)
end |> Compiler.is_nothrow
@test Base.infer_effects((Tuple{Vararg{Int}},Int)) do t, i
    getfield(t, i, :not_atomic, false)
end |> Compiler.is_nothrow

@test Compiler.is_consistent(Base.infer_effects(setindex!, (Base.RefValue{Int}, Int)))

# :inaccessiblememonly effect
const global constant_global::Int = 42
const global ConstantType = Ref
global nonconstant_global::Int = 42
const global constant_mutable_global = Ref(0)
const global constant_global_nonisbits = Some(:foo)
@test Base.infer_effects() do
    constant_global
end |> Compiler.is_inaccessiblememonly
@test Base.infer_effects() do
    ConstantType
end |> Compiler.is_inaccessiblememonly
@test Base.infer_effects() do
    ConstantType{Any}()
end |> Compiler.is_inaccessiblememonly
@test Base.infer_effects() do
    constant_global_nonisbits
end |> Compiler.is_inaccessiblememonly
@test Base.infer_effects() do
    getglobal(@__MODULE__, :constant_global)
end |> Compiler.is_inaccessiblememonly
@test Base.infer_effects() do
    nonconstant_global
end |> !Compiler.is_inaccessiblememonly
@test Base.infer_effects() do
    getglobal(@__MODULE__, :nonconstant_global)
end |> !Compiler.is_inaccessiblememonly
@test Base.infer_effects((Symbol,)) do name
    getglobal(@__MODULE__, name)
end |> !Compiler.is_inaccessiblememonly
@test Base.infer_effects((Int,)) do v
    global nonconstant_global = v
end |> !Compiler.is_inaccessiblememonly
@test Base.infer_effects((Int,)) do v
    setglobal!(@__MODULE__, :nonconstant_global, v)
end |> !Compiler.is_inaccessiblememonly
@test Base.infer_effects((Int,)) do v
    constant_mutable_global[] = v
end |> !Compiler.is_inaccessiblememonly
@test Base.infer_effects() do
    Core.current_scope()
end |> !Compiler.is_inaccessiblememonly
module ConsistentModule
const global constant_global::Int = 42
const global ConstantType = Ref
end # module
@test Base.infer_effects() do
    ConsistentModule.constant_global
end |> Compiler.is_inaccessiblememonly
@test Base.infer_effects() do
    ConsistentModule.ConstantType
end |> Compiler.is_inaccessiblememonly
@test Base.infer_effects() do
    ConsistentModule.ConstantType{Any}()
end |> Compiler.is_inaccessiblememonly
@test Base.infer_effects() do
    getglobal(@__MODULE__, :ConsistentModule).constant_global
end |> Compiler.is_inaccessiblememonly
@test Base.infer_effects() do
    getglobal(@__MODULE__, :ConsistentModule).ConstantType
end |> Compiler.is_inaccessiblememonly
@test Base.infer_effects() do
    getglobal(@__MODULE__, :ConsistentModule).ConstantType{Any}()
end |> Compiler.is_inaccessiblememonly
@test Base.infer_effects((Module,)) do M
    M.constant_global
end |> !Compiler.is_inaccessiblememonly
@test Base.infer_effects((Module,)) do M
    M.ConstantType
end |> !Compiler.is_inaccessiblememonly
@test Base.infer_effects() do M
    M.ConstantType{Any}()
end |> !Compiler.is_inaccessiblememonly

# concrete evaluation should preserve the `:inaccessiblememonly` taint of a call whose
# result refers to global mutable memory (JuliaLang/julia#64412)
const constant_mutable_global2 = Ref(0)
pick_constant_mutable_global(x::Bool) = x ? constant_mutable_global : constant_mutable_global2
@noinline pick_constant_mutable_global_noinline(x::Bool) = x ? constant_mutable_global : constant_mutable_global2
let effects = Base.infer_effects() do
        pick_constant_mutable_global(true)[]
    end
    @test !Compiler.is_inaccessiblememonly(effects)
    @test !Compiler.is_consistent(effects)
end
let effects = Base.infer_effects() do
        pick_constant_mutable_global_noinline(true)[]
    end
    @test !Compiler.is_inaccessiblememonly(effects)
    @test !Compiler.is_consistent(effects)
end
@test Base.infer_effects() do
    pick_constant_mutable_global(true) === constant_mutable_global
end |> Compiler.is_consistent

# the `:inaccessiblememonly` helper effect allows us to prove `:consistent`-cy of frames
# including `getfield` / `isdefined` accessing to local mutable object

mutable struct SafeRef{T}
    x::T
end
Base.getindex(x::SafeRef) = x.x;
Base.setindex!(x::SafeRef, v) = x.x = v;
Base.isassigned(x::SafeRef) = true;

function mutable_consistent(s)
    SafeRef(s)[]
end
@test Compiler.is_inaccessiblememonly(Base.infer_effects(mutable_consistent, (Symbol,)))
@test fully_eliminated(; retval=:foo) do
    mutable_consistent(:foo)
end

function nested_mutable_consistent(s)
    SafeRef(SafeRef(SafeRef(SafeRef(SafeRef(s)))))[][][][][]
end
@test Compiler.is_inaccessiblememonly(Base.infer_effects(nested_mutable_consistent, (Symbol,)))
@test fully_eliminated(; retval=:foo) do
    nested_mutable_consistent(:foo)
end

const consistent_global = Some(:foo)
@test Base.infer_effects() do
    consistent_global.value
end |> Compiler.is_consistent
const inconsistent_global = SafeRef(:foo)
@test Base.infer_effects() do
    inconsistent_global[]
end |> !Compiler.is_consistent
const inconsistent_condition_ref = Ref{Bool}(false)
@test Base.infer_effects() do
    if inconsistent_condition_ref[]
        return 0
    else
        return 1
    end
end |> !Compiler.is_consistent

# should handle va-method properly
callgetfield1(xs...) = getfield(getfield(xs, 1), 1)
@test !Compiler.is_inaccessiblememonly(Base.infer_effects(callgetfield1, (Base.RefValue{Symbol},)))
const GLOBAL_XS = Ref(:julia)
global_getfield() = callgetfield1(GLOBAL_XS)
@test let
    Base.Experimental.@force_compile
    global_getfield()
end === :julia
GLOBAL_XS[] = :julia2
@test let
    Base.Experimental.@force_compile
    global_getfield()
end === :julia2

# the `:inaccessiblememonly` helper effect allows us to prove `:effect_free`-ness of frames
# including `setfield!` modifying local mutable object

const global_ref = Ref{Any}()
global const global_bit::Int = 42
makeref() = Ref{Any}()
setref!(ref, @nospecialize v) = ref[] = v

@noinline function removable_if_unused1()
    x = makeref()
    setref!(x, 42)
    x
end
@noinline function removable_if_unused2()
    x = makeref()
    setref!(x, global_bit)
    x
end
for f = Any[removable_if_unused1, removable_if_unused2]
    effects = Base.infer_effects(f)
    @test Compiler.is_inaccessiblememonly(effects)
    @test Compiler.is_effect_free(effects)
    @test Compiler.is_removable_if_unused(effects)
    @test @eval fully_eliminated() do
        $f()
        nothing
    end
end
@noinline function removable_if_unused3(v)
    x = makeref()
    setref!(x, v)
    x
end
let effects = Base.infer_effects(removable_if_unused3, (Int,))
    @test Compiler.is_inaccessiblememonly(effects)
    @test Compiler.is_effect_free(effects)
    @test Compiler.is_removable_if_unused(effects)
end
@test fully_eliminated((Int,)) do v
    removable_if_unused3(v)
    nothing
end

@noinline function unremovable_if_unused1!(x)
    setref!(x, 42)
end
@test !Compiler.is_removable_if_unused(Base.infer_effects(unremovable_if_unused1!, (typeof(global_ref),)))
@test !Compiler.is_removable_if_unused(Base.infer_effects(unremovable_if_unused1!, (Any,)))

@noinline function unremovable_if_unused2!()
    setref!(global_ref, 42)
end
@test !Compiler.is_removable_if_unused(Base.infer_effects(unremovable_if_unused2!))

@noinline function unremovable_if_unused3!()
    getfield(@__MODULE__, :global_ref)[] = nothing
end
@test !Compiler.is_removable_if_unused(Base.infer_effects(unremovable_if_unused3!))

# array ops
# =========

# allocation
# ----------

# low-level constructor
@noinline construct_array(@nospecialize(T), args...) = Array{T}(undef, args...)
# should eliminate safe but dead allocations
let good_dims = [1, 2, 3, 4, 10]
    Ns = [1, 2, 3, 4, 10]
    for dim = good_dims, N = Ns
        Int64(dim)^N > typemax(Int) && continue
        dims = ntuple(i->dim, N)
        @test @eval Base.infer_effects() do
            construct_array(Int, $(dims...))
        end |> Compiler.is_removable_if_unused
        @test @eval fully_eliminated() do
            construct_array(Int, $(dims...))
            nothing
        end
    end
end
# should analyze throwness correctly
let bad_dims = [-1, typemax(Int)]
    for dim in bad_dims, N in [1, 2, 3, 4, 10]
        for T in Any[Int, Union{Missing,Nothing}, Missing, Any]
            dims = ntuple(i->dim, N)
            @test @eval Base.infer_effects() do
                construct_array($T, $(dims...))
            end |> !Compiler.is_removable_if_unused
            @test @eval !fully_eliminated() do
                construct_array($T, $(dims...))
                nothing
            end
            @test_throws "invalid " @eval construct_array($T, $(dims...))
        end
    end
end

# high-level interfaces
# getindex
for safesig = Any[
        (Type{Int},)
        (Type{Int}, Int)
        (Type{Int}, Int, Int)
        (Type{Number},)
        (Type{Number}, Number)
        (Type{Number}, Int)
        (Type{Any},)
        (Type{Any}, Any,)
        (Type{Any}, Any, Any)
    ]
    let effects = Base.infer_effects(getindex, safesig)
        @test Compiler.is_consistent_if_notreturned(effects)
        @test Compiler.is_removable_if_unused(effects)
    end
end
for unsafesig = Any[
        (Type{Int}, String)
        (Type{Int}, Any)
        (Type{Number}, AbstractString)
        (Type{Number}, Any)
    ]
    let effects = Base.infer_effects(getindex, unsafesig)
        @test !Compiler.is_nothrow(effects)
    end
end
# vect
for safesig = Any[
        ()
        (Int,)
        (Int, Int)
    ]
    let effects = Base.infer_effects(Base.vect, safesig)
        @test Compiler.is_consistent_if_notreturned(effects)
        @test Compiler.is_removable_if_unused(effects)
    end
end

# array getindex
let tt = (MemoryRef{Any},Symbol,Bool)
    @testset let effects = Base.infer_effects(Core.memoryrefget, tt)
        @test Compiler.is_consistent_if_inaccessiblememonly(effects)
        @test Compiler.is_effect_free(effects)
        @test !Compiler.is_nothrow(effects)
        @test Compiler.is_terminates(effects)
    end
end

# array setindex!
let tt = (MemoryRef{Any},Any,Symbol,Bool)
    @testset let effects = Base.infer_effects(Core.memoryrefset!, tt)
        @test Compiler.is_consistent_if_inaccessiblememonly(effects)
        @test Compiler.is_effect_free_if_inaccessiblememonly(effects)
        @test !Compiler.is_nothrow(effects)
        @test Compiler.is_terminates(effects)
    end
end

# Byte accesses retain argument-memory effects and account for bounds checks.
@testset "MemoryRef byte access effects" begin
    geteffects = Base.infer_effects((MemoryRef{UInt8}, Int)) do ref, offset
        Core.unsafe_memoryrefload(ref, UInt32, offset, true)
    end
    seteffects = Base.infer_effects((MemoryRef{UInt8}, UInt32, Int)) do ref, value, offset
        Core.unsafe_memoryrefstore!(ref, value, offset, true)
    end
    for effects in (geteffects, seteffects)
        @test Compiler.is_consistent_if_inaccessiblememonly(effects)
        @test Compiler.is_inaccessiblemem_or_argmemonly(effects)
        @test !Compiler.is_nothrow(effects)
        @test Compiler.is_noub(effects)
    end
    @test Compiler.is_effect_free(geteffects)
    @test Compiler.is_effect_free_if_inaccessiblememonly(seteffects)
end

# nothrow for arrayset
@test Base.infer_effects((MemoryRef{Int},Int)) do a, v
    Core.memoryrefset!(a, v, :not_atomic, true)
end |> !Compiler.is_nothrow
@test Base.infer_effects((MemoryRef{Int},Int)) do a, v
    a[] = v # may throw
end |> !Compiler.is_nothrow
# when bounds checking is turned off, it should be safe
@test Base.infer_effects((MemoryRef{Int},Int)) do a, v
    Core.memoryrefset!(a, v, :not_atomic, false)
end |> Compiler.is_nothrow
@test Base.infer_effects((MemoryRef{Number},Number)) do a, v
    Core.memoryrefset!(a, v, :not_atomic, false)
end |> Compiler.is_nothrow

# arraysize
# ---------

let effects = Base.infer_effects(size, (Array,Int))
    @test Compiler.is_consistent_if_inaccessiblememonly(effects)
    @test Compiler.is_effect_free(effects)
    @test !Compiler.is_nothrow(effects)
    @test Compiler.is_terminates(effects)
end
# Test that arraysize has proper effect modeling
@test fully_eliminated(M->(size(M, 2); nothing), (Matrix{Float64},))

# arraylen
# --------

let effects = Base.infer_effects(length, (Vector{Any},))
    @test Compiler.is_consistent_if_inaccessiblememonly(effects)
    @test Compiler.is_effect_free(effects)
    @test Compiler.is_nothrow(effects)
    @test Compiler.is_terminates(effects)
end

# resize
# ------

#for op = Any[
#        Base._growbeg!,
#        Base._growend!,
#        Base._deletebeg!,
#        Base._deleteend!,
#    ]
#    let effects = Base.infer_effects(op, (Vector, Int))
#        @test Compiler.is_effect_free_if_inaccessiblememonly(effects)
#        @test Compiler.is_terminates(effects)
#        @test !Compiler.is_nothrow(effects)
#    end
#end

@test Compiler.is_noub(Base.infer_effects(Base._growbeg!, (Vector{Int}, Int)))
@test Compiler.is_noub(Base.infer_effects(Base._growbeg!, (Vector{Any}, Int)))
@test Compiler.is_noub(Base.infer_effects(Base._growend!, (Vector{Int}, Int)))
@test Compiler.is_noub(Base.infer_effects(Base._growend!, (Vector{Any}, Int)))

# tuple indexing
# --------------

@test Compiler.is_foldable(Base.infer_effects(iterate, Tuple{Tuple{Int, Int}, Int}))

# end to end
# ----------

#function simple_vec_ops(T, op!, op, xs...)
#    a = T[]
#    op!(a, xs...)
#    return op(a)
#end
#for T = Any[Int,Any], op! = Any[push!,pushfirst!], op = Any[length,size],
#    xs = Any[(Int,), (Int,Int,)]
#    let effects = Base.infer_effects(simple_vec_ops, (Type{T},typeof(op!),typeof(op),xs...))
#        @test Compiler.is_foldable(effects)
#    end
#end

# Test that builtin_effects handles vararg correctly
@test !Compiler.is_nothrow(Compiler.builtin_effects(Compiler.fallback_lattice, Core.isdefined,
    Any[String, Vararg{Any}], Bool))

# Test that :new can be eliminated even if an sparam is unknown
struct SparamUnused{T}
    x
    SparamUnused(x::T) where {T} = new{T}(x)
end
mksparamunused(x) = (SparamUnused(x); nothing)
let src = code_typed1(mksparamunused, (Any,))
    @test count(isnew, src.code) == 0
end

struct WrapperOneField{T}
    x::T
end

# Effects for getfield of type instance
@test Base.infer_effects(Tuple{Nothing}) do x
    WrapperOneField{typeof(x)}.instance
end |> Compiler.is_foldable_nothrow
@test Base.infer_effects(Tuple{WrapperOneField{Float64}, Symbol}) do w, s
    getfield(w, s)
end |> Compiler.is_foldable
@test Base.infer_effects(Tuple{WrapperOneField{Symbol}, Symbol}) do w, s
    getfield(w, s)
end |> Compiler.is_foldable

# Flow-sensitive consistent for _typevar
@test Base.infer_effects() do
    return WrapperOneField == (WrapperOneField{T} where T)
end |> Compiler.is_foldable_nothrow

# Test that dead `@inbounds` does not taint consistency
# https://github.com/JuliaLang/julia/issues/48243
@test Base.infer_effects(Tuple{Int64}) do i
    false && @inbounds (1,2,3)[i]
    return 1
end |> Compiler.is_foldable_nothrow

@test Base.infer_effects(Tuple{Int64}) do i
    @inbounds (1,2,3)[i]
end |> !Compiler.is_noub

@test Base.infer_effects(Tuple{Tuple{Int64}}) do x
    @inbounds x[1]
end |> Compiler.is_foldable_nothrow

# Test that :new of non-concrete, but otherwise known type
# does not taint consistency.
@eval struct ImmutRef{T}
    x::T
    ImmutRef(x) = $(Expr(:new, :(ImmutRef{typeof(x)}), :x))
end
@test Compiler.is_foldable(Base.infer_effects(ImmutRef, Tuple{Any}))

# Test that :new and :splatnew of a `Type{T}`-typed value are not `:nothrow`, since the value
# may be a `UnionAll` rep that is `==` to `T`, which they reject (#61323)
struct NewTypeEqRep{T}
    x::T
end
@eval new_typeeq_rep(T::Type{NewTypeEqRep{Int}}, x::Int) = ($(Expr(:new, :T, :x)); nothing)
@eval splatnew_typeeq_rep(T::Type{NewTypeEqRep{Int}}, x::Int) = ($(Expr(:splatnew, :T, :((x,)))); nothing)
@eval splatnew_const_typeeq_rep(T::Type{NewTypeEqRep{Int}}) = ($(Expr(:splatnew, :T, :((1,)))); nothing)
# `Tuple` parameter validity and layout
tuple_apply_nothrow(f, @nospecialize(argtypes...)) = Compiler.is_nothrow(Base.infer_effects(x -> (f(x); nothing), argtypes))
@test tuple_apply_nothrow(x -> Tuple{x, Vararg{Int}}, Type{AbstractVector{<:Real}})
@test tuple_apply_nothrow(x -> Tuple{x}, Union{Symbol, Int})
@test !tuple_apply_nothrow(x -> Tuple{x}, Type{<:Integer})        # `Union{}`
@test !tuple_apply_nothrow(x -> Tuple{x}, Core.TypeofBottom)
@test !tuple_apply_nothrow(x -> Tuple{x}, String)
@test !tuple_apply_nothrow(x -> Tuple{Vararg{Int}, x}, Type{AbstractVector{<:Real}})
@test !tuple_apply_nothrow(x -> Tuple{x, Vararg{Union{}, 1}}, Type{AbstractVector{<:Real}})
# 2049 homogeneous 16-byte vector elements require 65536-byte alignment.
const V66129 = VecElement{UInt128}
function tuple_layout_66129(b::Bool)
    x = b ? V66129 : Int
    Tuple{x, x, Vararg{V66129, 2047}}
    return 42
end
@test !Compiler.is_nothrow(Base.infer_effects(tuple_layout_66129, (Bool,)))
@test_throws "alignment out of bounds" tuple_layout_66129(true)
@test tuple_layout_66129(false) == 42
@test !tuple_apply_nothrow(x -> Tuple{x, Vararg{V66129, 2048}}, Type{>:V66129})
@test !tuple_apply_nothrow(b -> Tuple{b ? V66129 : Int, Vararg{V66129, 2048}}, Bool)
# A nonconcrete spelling of V66129 normalizes to the same concrete field.
const Alias66129 = VecElement{T} where UInt128<:T<:UInt128
@test !tuple_apply_nothrow(x -> Tuple{x, Alias66129, Vararg{V66129, 2047}}, Type{>:V66129})
# a signature that `invoke` has resolved is not built again at run time (#65904)
invoke_sig(v, xs...) = v[1]
for f in (v -> invoke(invoke_sig, Tuple{AbstractVector{<:Real}}, v),
          v -> invoke(invoke_sig, Tuple{Vector{<:Real}}, v),
          v -> invoke(invoke_sig, Tuple{Vector{<:Real}, Int}, v, 1),
          v -> invoke(invoke_sig, Tuple{Union{Nothing, Vector{<:Real}}}, v))
    ci = only(code_typed(f, (Vector{Float64},)))[1]
    @test !any(x -> Meta.isexpr(x, :call) && x.args[1] == GlobalRef(Core, :apply_type), ci.code)
end
# `Core.apply_type(Union, T)` returns `T` itself, which is not necessarily a `DataType`
@eval Base.@nospecializeinfer apply_union_typeeq_rep(@nospecialize(T::Type{NewTypeEqRep{Int}}), x::Int) =
    ($(Expr(:new, :(Core.apply_type(Union, T)), :x)); nothing)
let S = (NewTypeEqRep{T} where Int<:T<:Int)
    @test S == NewTypeEqRep{Int} && S isa Type{NewTypeEqRep{Int}}
    for f in Any[new_typeeq_rep, splatnew_typeeq_rep]
        @test f(NewTypeEqRep{Int}, 1) === nothing
        @test_throws TypeError f(S, 1)
        @test !Compiler.is_nothrow(Base.infer_effects(f, (Type{NewTypeEqRep{Int}}, Int)))
        @test Compiler.is_nothrow(Base.infer_effects(f, (Core.TypeEgal{NewTypeEqRep{Int}}, Int)))
    end
    @test !Compiler.is_nothrow(Base.infer_effects(splatnew_const_typeeq_rep, (Type{NewTypeEqRep{Int}},); optimize=false))
    @test Compiler.is_nothrow(Base.infer_effects(splatnew_const_typeeq_rep, (Core.TypeEgal{NewTypeEqRep{Int}},); optimize=false))
    @test apply_union_typeeq_rep(NewTypeEqRep{Int}, 1) === nothing
    @test_throws TypeError apply_union_typeeq_rep(S, 1)
    @test !Compiler.is_nothrow(Base.infer_effects(apply_union_typeeq_rep, (Type{NewTypeEqRep{Int}}, Int); optimize=true))
end

@test Compiler.is_foldable_nothrow(Base.infer_effects(typejoin, ()))

# nothrow-ness of subtyping operations
# https://github.com/JuliaLang/julia/pull/48566
@test !Compiler.is_nothrow(Base.infer_effects((A,B)->A<:B, (Any,Any)))
@test !Compiler.is_nothrow(Base.infer_effects((A,B)->A>:B, (Any,Any)))

# GotoIfNot should properly mark itself as throwing when given a non-Bool
# https://github.com/JuliaLang/julia/pull/48583
gotoifnot_throw_check_48583(x) = x ? x : 0
@test !Compiler.is_nothrow(Base.infer_effects(gotoifnot_throw_check_48583, (Missing,)))
@test !Compiler.is_nothrow(Base.infer_effects(gotoifnot_throw_check_48583, (Any,)))
@test Compiler.is_nothrow(Base.infer_effects(gotoifnot_throw_check_48583, (Bool,)))
# also when the condition of a loop is known to be a `Bool` only in the first round
function loop_condition_becomes_nonbool(a::Union{Bool,Nothing})
    a isa Bool || return 0
    i = 0
    while i < 4 && a
        i += 1
        a = nothing
    end
    return 1
end
function branch_condition_becomes_nonbool(n::Int, y::Int)
    c = true
    for _ = 1:n
        c ? nothing : nothing
        c = y
    end
    return 1
end
@test !Compiler.is_nothrow(Base.infer_effects(loop_condition_becomes_nonbool, (Union{Bool,Nothing},)))
@test !Compiler.is_nothrow(Base.infer_effects(branch_condition_becomes_nonbool, (Int, Int)))
let caught(f, args...) = try; @noinline f(args...); nothing; catch err; err; end
    @test caught(loop_condition_becomes_nonbool, true) isa TypeError
end

# unknown :static_parameter should taint :nothrow
# https://github.com/JuliaLang/julia/issues/46771
unknown_sparam_throw(::Union{Nothing, Type{T}}) where T = (T; nothing)
unknown_sparam_nothrow1(x::Ref{T}) where T = (T; nothing)
unknown_sparam_nothrow2(x::Ref{Ref{T}}) where T = (T; nothing)
@test Compiler.is_nothrow(Base.infer_effects(unknown_sparam_throw, (Type{Int},)))
@test Compiler.is_nothrow(Base.infer_effects(unknown_sparam_throw, (Type{<:Integer},)))
@test Compiler.is_nothrow(Base.infer_effects(unknown_sparam_throw, (Type{Ref{T}} where {T},)))
@test Compiler.is_nothrow(Base.infer_effects(unknown_sparam_throw, (Type,)))
@test !Compiler.is_nothrow(Base.infer_effects(unknown_sparam_throw, (Nothing,)))
@test !Compiler.is_nothrow(Base.infer_effects(unknown_sparam_throw, (Union{Type{Int},Nothing},)))
@test !Compiler.is_nothrow(Base.infer_effects(unknown_sparam_throw, (Any,)))
@test Compiler.is_nothrow(Base.infer_effects(unknown_sparam_nothrow1, (Ref,)))
@test Compiler.is_nothrow(Base.infer_effects(unknown_sparam_nothrow2, (Ref{Ref{T}} where T,)))

# purely abstract recursion should not taint :terminates
# https://github.com/JuliaLang/julia/issues/48983
abstractly_recursive1() = abstractly_recursive2()
abstractly_recursive2() = (Base._return_type(abstractly_recursive1, Tuple{}); 1)
abstractly_recursive3() = abstractly_recursive2()
@test_broken Compiler.is_terminates(Base.infer_effects(abstractly_recursive3, ()))
actually_recursive1(x) = actually_recursive2(x)
actually_recursive2(x) = (x <= 0) ? 1 : actually_recursive1(x - 1)
actually_recursive3(x) = actually_recursive2(x)
@test !Compiler.is_terminates(Base.infer_effects(actually_recursive3, (Int,)))

# `isdefined` effects
struct MaybeSome{T}
    value::T
    MaybeSome(x::T) where T = new{T}(x)
    MaybeSome{T}(x::T) where T = new{T}(x)
    MaybeSome{T}() where T = new{T}()
end
const undefined_ref = Ref{String}()
const defined_ref = Ref{String}("julia")
const undefined_some = MaybeSome{String}()
const defined_some = MaybeSome{String}("julia")
let effects = Base.infer_effects() do
        isdefined(undefined_ref, :x)
    end
    @test !Compiler.is_consistent(effects)
    @test Compiler.is_nothrow(effects)
end
let effects = Base.infer_effects() do
        isdefined(defined_ref, :x)
    end
    @test !Compiler.is_consistent(effects)
    @test Compiler.is_nothrow(effects)
end
let effects = Base.infer_effects() do
        isdefined(undefined_some, :value)
    end
    @test Compiler.is_consistent(effects)
    @test Compiler.is_nothrow(effects)
end
let effects = Base.infer_effects() do
        isdefined(defined_some, :value)
    end
    @test Compiler.is_consistent(effects)
    @test Compiler.is_nothrow(effects)
end
# high-level interface test
isassigned_effects(s) = isassigned(Ref(s))
@test Compiler.is_consistent(Base.infer_effects(isassigned_effects, (Symbol,)))
@test fully_eliminated(; retval=true) do
    isassigned_effects(:foo)
end

# inference on throw block should be disabled only when the effects are already known to be
# concrete-eval ineligible:
function optimize_throw_block_for_effects(x)
    a = [x]
    if x < 0
        throw(ArgumentError(lazy"negative number given: $x"))
    end
    return a
end
let effects = Base.infer_effects(optimize_throw_block_for_effects, (Int,))
    @test Compiler.is_consistent_if_notreturned(effects)
    @test Compiler.is_effect_free(effects)
    @test !Compiler.is_nothrow(effects)
    @test Compiler.is_terminates(effects)
end

# :isdefined effects
@test @eval Base.infer_effects() do
    @isdefined($(gensym("some_undef_symbol")))
end |> !Compiler.is_consistent

# `@isdefined`-guarded read of a slot whose value is a `MustAlias` must still refine
# the slot's `undef` info
function isdefined_alias_loop(t::Tuple)
    local prev
    s = ""
    for x in t
        @isdefined(prev) && (s = prev)
        prev = x
    end
    return s
end
@test Compiler.is_nothrow(Base.infer_effects(isdefined_alias_loop, (Tuple{String,String},)))

# ... and when two `@isdefined` results of the same slot merge
function isdefined_merged(b1::Bool, b2::Bool)
    if b1
        x = 1
    end
    c = b2 ? @isdefined(x) : @isdefined(x)
    c && return x
    return 0
end
@test Compiler.is_nothrow(Base.infer_effects(isdefined_merged, (Bool, Bool)))

# Effects of Base.hasfield (#50198)
hf50198(s) = hasfield(typeof((;x=1, y=2)), s)
f50198() = (hf50198(Ref(:x)[]); nothing)
@test fully_eliminated(f50198)

# Effects properly applied to flags by irinterp (#50311)
f50311(x, s) = Symbol(s)
g50311(x) = Val{f50311((1.0, x), "foo")}()
@test fully_eliminated(g50311, Tuple{Float64})

# getglobal effects
const my_defined_var = 42
@test Base.infer_effects() do
    getglobal(@__MODULE__, :my_defined_var, :monotonic)
end |> Compiler.is_foldable_nothrow
@test Base.infer_effects() do
    getglobal(@__MODULE__, :my_defined_var, :foo)
end |> !Compiler.is_nothrow
@test Base.infer_effects() do
    getglobal(@__MODULE__, :my_defined_var, :foo, nothing)
end |> !Compiler.is_nothrow

# irinterp should refine `:nothrow` information only if profitable
Base.@assume_effects :nothrow function irinterp_nothrow_override(x, y)
    z = sin(y)
    if x
        return "julia"
    end
    return z
end
@test Base.infer_effects((Float64,)) do y
    isinf(y) && return zero(y)
    irinterp_nothrow_override(true, y)
end |> Compiler.is_nothrow

# Effects for :compilerbarrier
f1_compilerbarrier(b) = Base.compilerbarrier(:type, b)
f2_compilerbarrier(b) = Base.compilerbarrier(:conditional, b)
f3_compilerbarrier(b) = Base.compilerbarrier(:blackbox, b)

@test !Compiler.is_consistent(Base.infer_effects(f1_compilerbarrier, (Bool,)))
@test Compiler.is_consistent(Base.infer_effects(f2_compilerbarrier, (Bool,)))
# :blackbox is not consistent (prevents CSE/constant-folding) but is nothrow
@test !Compiler.is_consistent(Base.infer_effects(f3_compilerbarrier, (Bool,)))
@test Compiler.is_nothrow(Base.infer_effects(f3_compilerbarrier, (Bool,)))

# Optimizer-refined effects
function f1_optrefine(b)
    if Base.inferencebarrier(b)
        error()
    end
    return b
end
@test !Compiler.is_consistent(Base.infer_effects(f1_optrefine, (Bool,)))

function f2_optrefine()
    if Ref(false)[]
        error()
    end
    return true
end
@test !Compiler.is_nothrow(Base.infer_effects(f2_optrefine; optimize=false))
@test Compiler.is_nothrow(Base.infer_effects(f2_optrefine))

function f3_optrefine(x)
    @fastmath sqrt(x)
    return x
end
@test !Compiler.is_consistent(Base.infer_effects(f3_optrefine; optimize=false))
@test Compiler.is_consistent(Base.infer_effects(f3_optrefine, (Float64,)))

# Check that :consistent is properly modeled for throwing statements
const GLOBAL_MUTABLE_SWITCH = Ref{Bool}(false)

check_switch(switch::Base.RefValue{Bool}) = (switch[] && error(); return nothing)
check_switch2() = check_switch(GLOBAL_MUTABLE_SWITCH)

@test (Base.return_types(check_switch2) |> only) === Nothing
GLOBAL_MUTABLE_SWITCH[] = true
# Check that flipping the switch doesn't accidentally change the return type
@test (Base.return_types(check_switch2) |> only) === Nothing

@test !Compiler.is_consistent(Base.infer_effects(check_switch, (Base.RefValue{Bool},)))

# post-opt IPO analysis refinement of `:effect_free`-ness
function post_opt_refine_effect_free(y, c=true)
    x = Ref(c)
    if x[]
        return true
    else
        r = y[] isa Number
        y[] = nothing
    end
    return r
end
@test Compiler.is_effect_free(Base.infer_effects(post_opt_refine_effect_free, (Base.RefValue{Any},)))
@test Base.infer_effects((Base.RefValue{Any},)) do y
    post_opt_refine_effect_free(y, true)
end |> Compiler.is_effect_free

# Check EA-based refinement of :effect_free
Base.@assume_effects :nothrow @noinline _noinline_set!(x) = (x[] = 1; nothing)

function set_ref_with_unused_arg_1(_)
    x = Ref(0)
    _noinline_set!(x)
    return nothing
end
function set_ref_with_unused_arg_2(_)
    x = @noinline Ref(0)
    _noinline_set!(x)
    return nothing
end
function set_arg_ref!(x)
    _noinline_set!(x)
    y = Ref(false)
    y[] && (Main.x = x)
    return nothing
end

function set_arr_with_unused_arg_1(_)
    x = Int[0]
    _noinline_set!(x)
    return nothing
end
function set_arr_with_unused_arg_2(_)
    x = @noinline Int[0]
    _noinline_set!(x)
    return nothing
end
function set_arg_arr!(x)
    _noinline_set!(x)
    y = Bool[false]
    y[] && (Main.x = x)
    return nothing
end

# This is inferable by type analysis only since the arguments have no mutable memory
@test Compiler.is_effect_free_if_inaccessiblememonly(Base.infer_effects(_noinline_set!, (Base.RefValue{Int},)))
@test Compiler.is_effect_free_if_inaccessiblememonly(Base.infer_effects(_noinline_set!, (Vector{Int},)))
for func in (set_ref_with_unused_arg_1, set_ref_with_unused_arg_2,
             set_arr_with_unused_arg_1, set_arr_with_unused_arg_2)
    effects = Base.infer_effects(func, (Nothing,))
    @test Compiler.is_inaccessiblememonly(effects)
    @test Compiler.is_effect_free(effects)
end

# These need EA
@test Compiler.is_effect_free(Base.infer_effects(set_ref_with_unused_arg_1, (Base.RefValue{Int},)))
@test Compiler.is_effect_free(Base.infer_effects(set_ref_with_unused_arg_2, (Base.RefValue{Int},)))
@test Compiler.is_effect_free_if_inaccessiblememonly(Base.infer_effects(set_arg_ref!, (Base.RefValue{Int},)))
@test_broken Compiler.is_effect_free(Base.infer_effects(set_arr_with_unused_arg_1, (Vector{Int},)))
@test_broken Compiler.is_effect_free(Base.infer_effects(set_arr_with_unused_arg_2, (Vector{Int},)))
@test_broken Compiler.is_effect_free_if_inaccessiblememonly(Base.infer_effects(set_arg_arr!, (Vector{Int},)))

# EA must not take an object that a callee returned for a new one: it may be known elsewhere
mutable struct ReturnedObject; x::Int; end
struct ReturnedHolder; obj::ReturnedObject; end
const known_object1, known_object2 = ReturnedObject(0), ReturnedObject(0)
const known_svec = Core.svec(known_object1)
@noinline set_returned!(obj::ReturnedObject, x::Int) = (obj.x = x; nothing)
@noinline set_returned!(holder::ReturnedHolder, x::Int) = (holder.obj.x = x; nothing)
Base.@assume_effects :nothrow @noinline set_returned!(sv::Core.SimpleVector, x::Int) =
    ((sv[1]::ReturnedObject).x = x; nothing)
# each of these writes to an object of its own, so that EA runs on it
@noinline return_new(x::Int) = (obj = ReturnedObject(x); set_returned!(obj, 1); obj)
@noinline return_argument(obj::ReturnedObject) = (set_returned!(ReturnedObject(0), 1); obj)
@noinline return_field(holder::ReturnedHolder) = (set_returned!(ReturnedObject(0), 1); holder.obj)
@noinline return_known(x::Int) =
    (set_returned!(ReturnedObject(0), 1); x > 0 ? known_object1 : known_object2)
@noinline return_new_with_known(x::Int) =
    (set_returned!(ReturnedObject(0), 1); ReturnedHolder(x > 0 ? known_object1 : known_object2))
@noinline return_svec(x::Int) = x > 0 ? known_svec : Core.svec(known_object2)
@noinline set_returned_new!(x::Int) = set_returned!(return_new(x), x)
@noinline set_returned_new_argument!(x::Int) = set_returned!(return_argument(return_new(x)), x)
@noinline set_returned_new_field!(x::Int) = set_returned!(return_field(ReturnedHolder(return_new(x))), x)
@noinline set_returned_known!(x::Int) = set_returned!(return_known(x), x)
@noinline set_returned_known_argument!(x::Int) = set_returned!(return_argument(return_known(x)), x)
@noinline set_returned_known_field!(x::Int) = set_returned!(return_field(return_new_with_known(x)), x)
@noinline set_returned_new_with_known!(x::Int) = set_returned!(return_new_with_known(x), x)
@noinline set_returned_svec!(x::Int) = set_returned!(return_svec(x), x)
for func in (set_returned_new!, set_returned_new_argument!, set_returned_new_field!)
    @test Compiler.is_effect_free(Base.infer_effects(func, (Int,)))
end
for func in (set_returned_known!, set_returned_known_argument!, set_returned_known_field!,
             set_returned_new_with_known!, set_returned_svec!)
    @test !Compiler.is_effect_free(Base.infer_effects(func, (Int,)))
    known_object1.x = 0
    @test @eval ((x) -> ($func(x); known_object1.x))(41) == 41
end

# EA-based refinement of :effect_free
function f_EA_refine(ax, b)
    bx = Ref{Any}()
    @noinline bx[] = b
    return ax[] + b
end
@test Compiler.is_effect_free(Base.infer_effects(f_EA_refine, (Base.RefValue{Int},Int)))

# A call that writes only to its argument in the first round of a loop, and also to a global
# in the later ones, must not be refined to :effect_free
mutable struct EALoopType; T::DataType; end
const ea_loop_type = EALoopType(Float64)
const ea_loop_count = Ref(0)
@noinline function ea_loop_set!(x::Base.RefValue{Int}, @nospecialize(T::DataType))
    x[] = 1
    T === Int || (ea_loop_count[] += 1)
    return nothing
end
Base.@assume_effects :terminates_locally function ea_loop(n::Int)
    T = Int
    i = 0
    while i < n
        ea_loop_set!(Ref(0), T)
        T = ea_loop_type.T
        i += 1
    end
    return nothing
end
@test !Compiler.is_effect_free(Base.infer_effects(ea_loop, (Int,)))
ea_loop_caller() = (@noinline(ea_loop(3)); nothing)
ea_loop_caller()
@test ea_loop_count[] == 2

function issue51837(; openquotechar::Char, newlinechar::Char)
    ncodeunits(openquotechar) == 1 || throw(ArgumentError("`openquotechar` must be a single-byte character"))
    if !isnothing(newlinechar)
        ncodeunits(newlinechar) > 1 && throw(ArgumentError("`newlinechar` must be a single-byte character."))
    end
    return nothing
end
@test Base.infer_effects() do openquotechar::Char, newlinechar::Char
    issue51837(; openquotechar, newlinechar)
end |> !Compiler.is_nothrow
@test_throws ArgumentError issue51837(; openquotechar='α', newlinechar='\n')

# idempotency of effects derived by post-opt analysis
callgetfield(x, f) = getfield(x, f, Base.@_boundscheck)
@test Base.infer_effects(callgetfield, (Some{Any},Symbol)).noub === Compiler.NOUB_IF_NOINBOUNDS
callgetfield1(x, f) = getfield(x, f, Base.@_boundscheck)
callgetfield_simple(x, f) = callgetfield1(x, f)
@test Base.infer_effects(callgetfield_simple, (Some{Any},Symbol)).noub ===
      Base.infer_effects(callgetfield_simple, (Some{Any},Symbol)).noub ===
      Compiler.ALWAYS_TRUE
callgetfield2(x, f) = getfield(x, f, Base.@_boundscheck)
callgetfield_inbounds(x, f) = @inbounds callgetfield2(x, f)
@test Base.infer_effects(callgetfield_inbounds, (Some{Any},Symbol)).noub ===
      Base.infer_effects(callgetfield_inbounds, (Some{Any},Symbol)).noub ===
      Compiler.ALWAYS_FALSE
# an unchecked `getfield` at an index that may be out of bounds is undefined behavior, not a throw
uncheckedgetfield(t, i) = getfield(t, i, false)
@test !Compiler.is_noub(Base.infer_effects(uncheckedgetfield, (Tuple{Int,Int},Int)))
@test Compiler.is_noub(Base.infer_effects(t -> getfield(t, 2, false), (Tuple{Int,Int},)))
@test !Compiler.is_noub(Base.infer_effects(t -> getfield(t, 3, false), (Tuple{Int,Int},)))
@test !Compiler.is_noub(Base.infer_effects(t -> getfield(t, 2, false), (Tuple{Vararg{Int}},)))
@test !Compiler.is_noub(Base.infer_effects(t -> getfield(t, 2, false), (Union{Tuple{Int},Tuple{Int,Int}},)))
@test !Compiler.is_noub(Base.infer_effects(uncheckedgetfield, (Some{Int},Symbol)))
# a field known to exist is checked when it is undefined, and may be read without an order when atomic
mutable struct UncheckedGetfieldUndef; x::Any; UncheckedGetfieldUndef() = new(); end
@test Compiler.is_noub(Base.infer_effects(x -> getfield(x, 1, false), (UncheckedGetfieldUndef,)))
mutable struct UncheckedGetfieldAtomic; @atomic x::Int; end
@test Compiler.is_noub(Base.infer_effects(x -> getfield(x, :x, false), (UncheckedGetfieldAtomic,)))

# noub modeling for memory ops
let (memoryrefnew, memoryrefget, const_memoryrefget, memoryref_isassigned, memoryrefset!) =
        (Core.memoryrefnew, Core.memoryrefget, Core.const_memoryrefget, Core.memoryref_isassigned, Core.memoryrefset!)
    function builtin_effects(@nospecialize xs...)
        interp = Compiler.NativeInterpreter()
        𝕃 = Compiler.typeinf_lattice(interp)
        rt = Compiler.builtin_tfunction(interp, xs..., nothing)
        return Compiler.builtin_effects(𝕃, xs..., rt)
    end
    @test Compiler.is_noub(builtin_effects(memoryrefnew, Any[Memory,]))
    @test Compiler.is_noub(builtin_effects(memoryrefnew, Any[MemoryRef,Int]))
    @test Compiler.is_noub(builtin_effects(memoryrefnew, Any[MemoryRef,Int,Core.Const(true)]))
    @test !Compiler.is_noub(builtin_effects(memoryrefnew, Any[MemoryRef,Int,Core.Const(false)]))
    @test !Compiler.is_noub(builtin_effects(memoryrefnew, Any[MemoryRef,Int,Bool]))
    @test Compiler.is_noub(builtin_effects(memoryrefnew, Any[MemoryRef,Int,Int]))
    @test !Compiler.is_noub(builtin_effects(memoryrefnew, Any[MemoryRef,Int,Vararg{Bool}]))
    @test !Compiler.is_noub(builtin_effects(memoryrefnew, Any[MemoryRef,Vararg{Any}]))
    @test Compiler.is_noub(builtin_effects(memoryrefget, Any[MemoryRef,Symbol,Core.Const(true)]))
    @test !Compiler.is_noub(builtin_effects(memoryrefget, Any[MemoryRef,Symbol,Core.Const(false)]))
    @test !Compiler.is_noub(builtin_effects(memoryrefget, Any[MemoryRef,Symbol,Bool]))
    @test Compiler.is_noub(builtin_effects(memoryrefget, Any[MemoryRef,Symbol,Int]))
    @test !Compiler.is_noub(builtin_effects(memoryrefget, Any[MemoryRef,Symbol,Vararg{Bool}]))
    @test !Compiler.is_noub(builtin_effects(memoryrefget, Any[MemoryRef,Vararg{Any}]))
    # `Core.const_memoryrefget` (loads of `Base.Experimental.Const`, #63129) has the same effects
    @test Compiler.is_noub(builtin_effects(const_memoryrefget, Any[MemoryRef,Symbol,Core.Const(true)]))
    @test !Compiler.is_noub(builtin_effects(const_memoryrefget, Any[MemoryRef,Symbol,Core.Const(false)]))
    @test Compiler.is_effect_free(builtin_effects(const_memoryrefget, Any[MemoryRef,Symbol,Bool]))
    @test Compiler.is_noub(builtin_effects(memoryref_isassigned, Any[MemoryRef,Symbol,Core.Const(true)]))
    @test !Compiler.is_noub(builtin_effects(memoryref_isassigned, Any[MemoryRef,Symbol,Core.Const(false)]))
    @test !Compiler.is_noub(builtin_effects(memoryref_isassigned, Any[MemoryRef,Symbol,Bool]))
    @test Compiler.is_noub(builtin_effects(memoryref_isassigned, Any[MemoryRef,Symbol,Int]))
    @test !Compiler.is_noub(builtin_effects(memoryref_isassigned, Any[MemoryRef,Symbol,Vararg{Bool}]))
    @test !Compiler.is_noub(builtin_effects(memoryref_isassigned, Any[MemoryRef,Vararg{Any}]))
    @test Compiler.is_noub(builtin_effects(memoryrefset!, Any[MemoryRef,Any,Symbol,Core.Const(true)]))
    @test !Compiler.is_noub(builtin_effects(memoryrefset!, Any[MemoryRef,Any,Symbol,Core.Const(false)]))
    @test !Compiler.is_noub(builtin_effects(memoryrefset!, Any[MemoryRef,Any,Symbol,Bool]))
    @test Compiler.is_noub(builtin_effects(memoryrefset!, Any[MemoryRef,Any,Symbol,Int]))
    @test !Compiler.is_noub(builtin_effects(memoryrefset!, Any[MemoryRef,Any,Symbol,Vararg{Bool}]))
    @test !Compiler.is_noub(builtin_effects(memoryrefset!, Any[MemoryRef,Vararg{Any}]))
    # the runtime always checks bounds, so folding an unchecked out-of-bounds access
    # must not turn its undefined behavior into a `:noub` throw
    let ref = Core.Const(memoryrefnew(Memory{Int}(undef, 0)))
        @test builtin_effects(memoryrefnew, Any[ref,Core.Const(1),Core.Const(true)]) === Compiler.EFFECTS_THROWS
        argtypes = Any[ref,Core.Const(1),Core.Const(false)]
        @test Compiler.builtin_tfunction(Compiler.NativeInterpreter(), memoryrefnew, argtypes, nothing) === Union{}
        @test !Compiler.is_noub(builtin_effects(memoryrefnew, argtypes))
    end
    # `:boundscheck` taint should be refined by post-opt analysis
    @test Base.infer_effects() do xs::Vector{Any}, i::Int
        memoryrefget(memoryrefnew(getfield(xs, :ref), i, Base.@_boundscheck), :not_atomic, Base.@_boundscheck)
    end |> Compiler.is_noub_if_noinbounds
end

# high level tests
@test Compiler.is_noub_if_noinbounds(Base.infer_effects(getindex, (Vector{Int},Int)))
@test Compiler.is_noub_if_noinbounds(Base.infer_effects(getindex, (Vector{Any},Int)))
@test Compiler.is_noub_if_noinbounds(Base.infer_effects(setindex!, (Vector{Int},Int,Int)))
@test Compiler.is_noub_if_noinbounds(Base.infer_effects(Base._setindex!, (Vector{Any},Any,Int)))
@test Compiler.is_noub_if_noinbounds(Base.infer_effects(isassigned, (Vector{Int},Int)))
@test Compiler.is_noub_if_noinbounds(Base.infer_effects(isassigned, (Vector{Any},Int)))
@test Base.infer_effects((Vector{Int},Int)) do xs, i
    xs[i]
end |> Compiler.is_noub
@test Base.infer_effects((Vector{Any},Int)) do xs, i
    xs[i]
end |> Compiler.is_noub
@test Base.infer_effects((Vector{Int},Int,Int)) do xs, x, i
    xs[i] = x
end |> Compiler.is_noub
@test Base.infer_effects((Vector{Any},Any,Int)) do xs, x, i
    xs[i] = x
end |> Compiler.is_noub
@test Base.infer_effects((Vector{Int},Int)) do xs, i
    @inbounds xs[i]
end |> !Compiler.is_noub
@test Base.infer_effects((Vector{Any},Int)) do xs, i
    @inbounds xs[i]
end |> !Compiler.is_noub
Base.@propagate_inbounds getindex_propagate(xs, i) = xs[i]
getindex_dont_propagate(xs, i) = xs[i]
@test Compiler.is_noub_if_noinbounds(Base.infer_effects(getindex_propagate, (Vector{Any},Int)))
@test Compiler.is_noub(Base.infer_effects(getindex_dont_propagate, (Vector{Any},Int)))
@test Base.infer_effects((Vector{Any},Int)) do xs, i
    @inbounds getindex_propagate(xs, i)
end |> !Compiler.is_noub
@test Base.infer_effects((Vector{Any},Int)) do xs, i
    @inbounds getindex_dont_propagate(xs, i)
end |> Compiler.is_noub

# refine `:nothrow` when `exct` is known to be `Bottom`
@test Base.infer_exception_type(getindex, (Vector{Int},Int)) == BoundsError
function getindex_nothrow(xs::Vector{Int}, i::Int)
    try
        return xs[i]
    catch err
        err isa BoundsError && return nothing
        rethrow(err)
    end
end
@test Compiler.is_nothrow(Base.infer_effects(getindex_nothrow, (Vector{Int}, Int)))

# callsite `@assume_effects` annotation
let ast = code_lowered((Int,)) do x
        Base.@assume_effects :total identity(x)
    end |> only
    ssaflag = ast.ssaflags[findfirst(!iszero, ast.ssaflags)::Int]
    override = Compiler.decode_statement_effects_override(ssaflag)
    # if this gets broken, check if this is synced with expr.jl
    @test override.consistent && override.effect_free && override.nothrow &&
          override.terminates_globally && !override.terminates_locally &&
          override.notaskstate && override.inaccessiblememonly &&
          override.noub && !override.noub_if_noinbounds
end
@test Base.infer_effects((Float64,)) do x
    isinf(x) && return 0.0
    return Base.@assume_effects :nothrow sin(x)
end |> Compiler.is_nothrow
let effects = Base.infer_effects((Vector{Float64},)) do xs
        isempty(xs) && return 0.0
        Base.@assume_effects :nothrow begin
            x = Base.@assume_effects :noub @inbounds xs[1]
            isinf(x) && return 0.0
            return sin(x)
        end
    end
    # all nested overrides should be applied
    @test Compiler.is_nothrow(effects)
    @test Compiler.is_noub(effects)
end
@test Base.infer_effects((Int,)) do x
    res = 1
    0 ≤ x < 20 || error("bad fact")
    Base.@assume_effects :terminates_locally while x > 1
        res *= x
        x -= 1
    end
    return res
end |> Compiler.is_terminates

# in such a block, a jump has no value that is used, but it must not be removed
assumed_branch(x::Int, y::Int) = Base.@assume_effects :total x > 0 ? y : -y
function assumed_loop(n::Int)
    return Base.@assume_effects :total begin
        s = 0
        while n > 0
            n -= 1
            s += n
        end
        s
    end
end
function assumed_try(x::String)
    return Base.@assume_effects :foldable begin
        try
            parse(Int, x)
        catch
            0
        end
    end
end
for (f, tt) in ((assumed_branch, (Int, Int)), (assumed_loop, (Int,)))
    @test count(@nospecialize(x) -> x isa Core.GotoIfNot, code_typed1(f, tt).code) == 1
end
let code = code_typed1(assumed_try, (String,)).code
    @test count(@nospecialize(x) -> x isa Core.EnterNode, code) == 1
    @test any(@nospecialize(x) -> isexpr(x, :leave), code)
end
@test assumed_branch(1, 5) == 5
@test assumed_branch(-1, 5) == -5
@test assumed_loop(10) == 45
@test assumed_try("5") == 5
@test assumed_try("a") == 0

# nor what must stay together with another statement of the block
let code = code_typed1((Vector{Int},)) do x
        Base.@assume_effects :total GC.@preserve x unsafe_load(pointer(x))
    end.code
    @test any(@nospecialize(x) -> isexpr(x, :gc_preserve_begin), code)
    @test any(@nospecialize(x) -> isexpr(x, :gc_preserve_end), code)
end
@test any(@nospecialize(x) -> isexpr(x, :pop_exception), code_typed1(assumed_try, (String,)).code)
@test fetch(@async (assumed_try(Base.inferencebarrier("a")::String), length(current_exceptions()))) == (0, 0)

# https://github.com/JuliaLang/julia/issues/52531
const a52531 = Core.Ref(1)
@eval getref52531() = $(QuoteNode(a52531)).x
@test !Compiler.is_consistent(Base.infer_effects(getref52531))
let
    global set_a52531!, get_a52531
    _a::Int             = -1
    set_a52531!(a::Int) = (_a = a; return get_a52531())
    get_a52531()        = _a
end
@test !Compiler.is_consistent(Base.infer_effects(set_a52531!, (Int,)))
@test !Compiler.is_consistent(Base.infer_effects(get_a52531, ()))
@test get_a52531() == -1
@test set_a52531!(1) == 1
@test get_a52531() == 1

let
    global is_initialized52531, set_initialized52531!
    _is_initialized                   = false
    set_initialized52531!(flag::Bool) = (_is_initialized = flag)
    is_initialized52531()             = _is_initialized
end
top_52531(_) = (set_initialized52531!(true); nothing)
@test !Compiler.is_consistent(Base.infer_effects(is_initialized52531))
@test !Compiler.is_removable_if_unused(Base.infer_effects(set_initialized52531!, (Bool,)))
@test !is_initialized52531()
top_52531(0)
@test is_initialized52531()

const ref52843 = Ref{Int}()
@eval func52843() = ($ref52843[] = 1; nothing)
@test !Compiler.is_foldable(Base.infer_effects(func52843))
let; Base.Experimental.@force_compile; func52843(); end
@test ref52843[] == 1

@test Compiler.is_inaccessiblememonly(Base.infer_effects(identity∘identity, Tuple{Any}))
@test Compiler.is_inaccessiblememonly(Base.infer_effects(()->Vararg, Tuple{}))

# pointerref nothrow for invalid pointer
@test !Compiler.intrinsic_nothrow(Core.Intrinsics.pointerref, Any[Type{Ptr{Vector{Int64}}}, Int, Int])
@test !Compiler.intrinsic_nothrow(Core.Intrinsics.pointerref, Any[Type{Ptr{T}} where T, Int, Int])
for T in (Integer, Vector{Int}, Union{Int,Nothing}, Union{})
    @test !Compiler.intrinsic_nothrow(Core.Intrinsics.pointerref, Any[Ptr{T}, Int, Int])
    @test !Compiler.intrinsic_nothrow(Core.Intrinsics.pointerset, Any[Ptr{T}, Int, Int, Int])
end
@test !Compiler.intrinsic_nothrow(Core.Intrinsics.pointerref, Any[Ptr, Int, Int])
@test !Compiler.intrinsic_nothrow(Core.Intrinsics.pointerset, Any[Int, Int, Int, Int])
for T in (Any, Int, Nothing, Base.RefValue{Any})
    @test Compiler.intrinsic_nothrow(Core.Intrinsics.pointerref, Any[Ptr{T}, Int, Int])
    @test Compiler.intrinsic_nothrow(Core.Intrinsics.pointerset, Any[Ptr{T}, T, Int, Int])
end
let catch_load(p) = try
        unsafe_load(p)
        false
    catch
        true
    end
    r = Ref(1)
    GC.@preserve r begin
        p = Base.unsafe_convert(Ptr{Int}, r)
        @test !catch_load(p)
        @test catch_load(Ptr{Integer}(p))
        @test catch_load(Ptr{Vector{Int}}(p))
    end
end

# post-opt :consistent-cy analysis correctness
# https://github.com/JuliaLang/julia/issues/53508
@test !Compiler.is_consistent(Base.infer_effects(getindex, (UnitRange{Int},Int)))
@test !Compiler.is_consistent(Base.infer_effects(getindex, (Base.OneTo{Int},Int)))

# the only inconsistent statement reaches the return value through a loop phi
const post_opt_loop_ref = Ref(1)
Base.@assume_effects :terminates_locally function post_opt_loop_read(n::Int)
    r = 0
    i = 0
    while i < n
        r = post_opt_loop_ref[]
        i += 1
    end
    return r
end
post_opt_loop_const() = post_opt_loop_read(3)
@test !Compiler.is_consistent(Base.infer_effects(post_opt_loop_read, (Int,)))
@test post_opt_loop_const() == 1
post_opt_loop_ref[] = 2
@test post_opt_loop_const() == 2

@noinline f53613() = @assert isdefined(@__MODULE__, :v53613)
g53613() = f53613()
h53613() = g53613()
@test !Compiler.is_consistent(Base.infer_effects(f53613))
@test !Compiler.is_consistent(Base.infer_effects(g53613))
@test_throws AssertionError f53613()
@test_throws AssertionError g53613()
@test_throws AssertionError h53613()
global v53613 = nothing
@test f53613() === nothing
@test g53613() === nothing
@test h53613() === nothing

# tuple/svec effects
@test Base.infer_effects((Tuple{Vararg{Any}},)) do xs
    Core.tuple(xs...)
end |> Compiler.is_nothrow
@test Base.infer_effects((Tuple{Vararg{Any}},)) do xs
    Core.svec(xs...)
end |> Compiler.is_nothrow

# effects for unknown `:foreigncall`s
@test Base.infer_effects() do
    @ccall unsafecall()::Cvoid
end == Compiler.EFFECTS_UNKNOWN

# fpext
@test Compiler.intrinsic_nothrow(Core.Intrinsics.fpext, Any[Type{Float32}, Float16])
@test Compiler.intrinsic_nothrow(Core.Intrinsics.fpext, Any[Type{Float64}, Float16])
@test Compiler.intrinsic_nothrow(Core.Intrinsics.fpext, Any[Type{Float64}, Float32])
@test !Compiler.intrinsic_nothrow(Core.Intrinsics.fpext, Any[Type{Float16}, Float16])
@test !Compiler.intrinsic_nothrow(Core.Intrinsics.fpext, Any[Type{Float16}, Float32])
@test !Compiler.intrinsic_nothrow(Core.Intrinsics.fpext, Any[Type{Float32}, Float32])
@test !Compiler.intrinsic_nothrow(Core.Intrinsics.fpext, Any[Type{Float32}, Float64])
@test !Compiler.intrinsic_nothrow(Core.Intrinsics.fpext, Any[Type{Int32}, Float16])
@test !Compiler.intrinsic_nothrow(Core.Intrinsics.fpext, Any[Type{Float32}, Int16])

# Float intrinsics require float arguments
@test Base.infer_effects((Int16,)) do x
    return Core.Intrinsics.abs_float(x)
end |> !Compiler.is_nothrow
@test Base.infer_effects((Int32, Int32)) do x, y
    return Core.Intrinsics.add_float(x, y)
end |> !Compiler.is_nothrow
@test Base.infer_effects((Int32, Int32)) do x, y
    return Core.Intrinsics.add_float(x, y)
end |> !Compiler.is_nothrow
@test Base.infer_effects((Int64, Int64, Int64)) do x, y, z
    return Core.Intrinsics.fma_float(x, y, z)
end |> !Compiler.is_nothrow
@test Base.infer_effects((Int64,)) do x
    return Core.Intrinsics.fptoui(UInt32, x)
end |> !Compiler.is_nothrow
@test Base.infer_effects((Int64,)) do x
    return Core.Intrinsics.fptosi(Int32, x)
end |> !Compiler.is_nothrow
@test Base.infer_effects((Int64,)) do x
    return Core.Intrinsics.sitofp(Int64, x)
end |> !Compiler.is_nothrow
@test Base.infer_effects((UInt64,)) do x
    return Core.Intrinsics.uitofp(Int64, x)
end |> !Compiler.is_nothrow

# The unchecked divisions have undefined behavior for a zero divisor, and the signed ones also
# for `typemin(T) ÷ -1` (https://github.com/JuliaLang/julia/issues/56057)
unchecked_sdiv(x, y) = Core.Intrinsics.sdiv_int(x, y)
unchecked_udiv(x, y) = Core.Intrinsics.udiv_int(x, y)
unchecked_srem(x, y) = Core.Intrinsics.srem_int(x, y)
unchecked_urem(x, y) = Core.Intrinsics.urem_int(x, y)
for f in (unchecked_sdiv, unchecked_udiv, unchecked_srem, unchecked_urem)
    @test !Compiler.is_noub(Base.infer_effects(f, (Int, Int)))
    @test !Compiler.is_noub(Base.infer_effects(x -> f(x, 0), (Int,)))
    @test Compiler.is_foldable_nothrow(Base.infer_effects(x -> f(x, 3), (Int,)))
    # inference must not run the undefined division, nor take it for one that throws
    @test Base.infer_return_type(() -> f(1, 0), ()) === Int
    @test fully_eliminated(() -> f(7, 3), (); retval=f(7, 3))
end
for f in (unchecked_sdiv, unchecked_srem)
    @test !Compiler.is_noub(Base.infer_effects(x -> f(x, -1), (Int,)))
    @test !Compiler.is_noub(Base.infer_effects(() -> f(typemin(Int), -1), ()))
    @test Base.infer_return_type(() -> f(typemin(Int), -1), ()) === Int
    @test fully_eliminated(() -> f(7, -1), (); retval=f(7, -1))
end
for f in (unchecked_udiv, unchecked_urem)
    @test Compiler.is_noub(Base.infer_effects(x -> f(x, -1), (Int,)))
end
let argtypes = Any[Int, Core.Const(-1)]
    @test !Compiler.intrinsic_nothrow(Core.Intrinsics.checked_sdiv_int, argtypes)
    @test Compiler.intrinsic_nothrow(Core.Intrinsics.checked_srem_int, argtypes)
end
# these check the divisor before they use an unchecked division
for f in (fld, cld), T in (Int8, Int32, Int64)
    @test Compiler.is_foldable(Base.infer_effects(f, (T, T)))
end
for f in (rem, mod, Base.FastMath.rem_fast), T in (Float16, Float32, Float64)
    @test Compiler.is_foldable(Base.infer_effects(f, (T, T)))
end

# effects modeling for pointer-related intrinsics
let effects = Base.infer_effects(Core.Intrinsics.pointerref, Tuple{Vararg{Any}})
    @test !Compiler.is_consistent(effects)
    @test Compiler.is_effect_free(effects)
    @test !Compiler.is_inaccessiblememonly(effects)
end
let effects = Base.infer_effects(Core.Intrinsics.pointerset, Tuple{Vararg{Any}})
    @test Compiler.is_consistent(effects)
    @test !Compiler.is_effect_free(effects)
end
@test Compiler.intrinsic_nothrow(Core.Intrinsics.add_ptr, Any[Ptr{Int}, UInt])
@test Compiler.intrinsic_nothrow(Core.Intrinsics.sub_ptr, Any[Ptr{Int}, UInt])
@test !Compiler.intrinsic_nothrow(Core.Intrinsics.add_ptr, Any[UInt, UInt])
@test !Compiler.intrinsic_nothrow(Core.Intrinsics.sub_ptr, Any[UInt, UInt])
@test Compiler.is_nothrow(Base.infer_effects(+, Tuple{Ptr{UInt8}, UInt}))
# effects modeling for atomic intrinsics
# these functions especially need to be marked !effect_free since they imply synchronization
for atomicfunc = Any[
        Core.Intrinsics.atomic_pointerref,
        Core.Intrinsics.atomic_pointerset,
        Core.Intrinsics.atomic_pointerswap,
        Core.Intrinsics.atomic_pointerreplace,
        Core.Intrinsics.atomic_fence]
    @test !Compiler.is_effect_free(Base.infer_effects(atomicfunc, Tuple{Vararg{Any}}))
end

# effects modeling for intrinsics that can do arbitrary things
let effects = Base.infer_effects(Core.Intrinsics.llvmcall, Tuple{Vararg{Any}})
    @test effects == Compiler.Effects()
end
let effects = Base.infer_effects(Core.Intrinsics.atomic_pointermodify, Tuple{Vararg{Any}})
    @test effects == Compiler.Effects()
end

# JuliaLang/julia#57780
let effects = Base.infer_effects(Base.unsetindex!, (MemoryRef{String},))
    @test !Compiler.is_effect_free(effects)
end

# builtin functions that can do arbitrary things should have the top effects
@test Base.infer_effects(Core._call_in_world_total, Tuple{Vararg{Any}}) == Compiler.Effects()
@test Base.infer_effects(Core.invoke_in_world, Tuple{Vararg{Any}}) == Compiler.Effects()
@test Base.infer_effects(invokelatest, Tuple{Vararg{Any}}) == Compiler.Effects()
@test Base.infer_effects(invoke, Tuple{Vararg{Any}}) == Compiler.Effects()

bitsizeof_int() = Core.bitsizeof(Int)
let effects = Base.infer_effects(bitsizeof_int)
    @test Compiler.is_foldable_nothrow(effects)
    @test Compiler.is_inaccessiblememonly(effects)
end
bitsizeof_struct() = (Core.bitsizeof(Pair{Int32,Int16}); nothing)
@test !Compiler.is_nothrow(Base.infer_effects(bitsizeof_struct))
@test_throws ErrorException bitsizeof_struct()
# intrinsics on a primitive `UnionAll` such as `Ptr`, which has no `Core.bitsizeof`
for f in (p -> Core.Intrinsics.bitcast(UInt, p), p -> Core.Intrinsics.trunc_int(UInt8, p),
          Core.Intrinsics.bswap_int)
    @test Base.infer_effects(f, (Ptr,)) isa Compiler.Effects
end

# Core._svec_ref effects modeling (required for external abstract interpreter that doesn't run optimization)
let effects = Base.infer_effects((Core.SimpleVector,Int); optimize=false) do svec, i
        Core._svec_ref(svec, i)
    end
    @test Compiler.is_consistent(effects)
    @test Compiler.is_effect_free(effects)
    @test !Compiler.is_nothrow(effects)
    @test Compiler.is_terminates(effects)
end

@test Compiler.is_nothrow(Base.infer_effects(length, (Core.SimpleVector,)))


# https://github.com/JuliaLang/julia/issues/60009
function null_offset(offset)
    Ptr{UInt8}(C_NULL) + offset
end
@test null_offset(Int(100)) == Ptr{UInt8}(UInt(100))

# https://github.com/JuliaLang/julia/issues/61435
function catch_error_61435(f, x)
    try
        f(x)
    catch
        return :caught
    end
end
let f = (x) -> Core.Intrinsics.sext_int(Int16, x)
    @test Compiler.is_nothrow(Base.infer_effects(f, (Int8,)))
    @test !Compiler.is_nothrow(Base.infer_effects(f, (Int16,)))
    @test !Compiler.is_nothrow(Base.infer_effects(f, (Int32,)))
    @test catch_error_61435(f, Int16(0)) === :caught
end
let f = (x) -> Core.Intrinsics.zext_int(UInt16, x)
    @test Compiler.is_nothrow(Base.infer_effects(f, (UInt8,)))
    @test !Compiler.is_nothrow(Base.infer_effects(f, (UInt16,)))
    @test !Compiler.is_nothrow(Base.infer_effects(f, (UInt32,)))
    @test catch_error_61435(f, UInt16(0)) === :caught
end
let f = (x) -> Core.Intrinsics.trunc_int(Int16, x)
    @test !Compiler.is_nothrow(Base.infer_effects(f, (Int8,)))
    @test !Compiler.is_nothrow(Base.infer_effects(f, (Int16,)))
    @test Compiler.is_nothrow(Base.infer_effects(f, (Int32,)))
    @test catch_error_61435(f, Int16(0)) === :caught
end

# Intrinsic width checks use logical primitive widths rather than storage sizes.
primitive type EffectsUInt17 17 end
primitive type EffectsUInt23 23 end
let f = (x) -> Core.Intrinsics.bitcast(EffectsUInt17, x)
    @test !Compiler.is_nothrow(Base.infer_effects(f, (EffectsUInt23,)))
    @test Base.infer_exception_type(f, (EffectsUInt23,)) === ErrorException
    @test !fully_eliminated((EffectsUInt23,)) do x
        f(x)
        return nothing
    end
end
let f = (x) -> Core.Intrinsics.zext_int(EffectsUInt23, x)
    @test Compiler.is_nothrow(Base.infer_effects(f, (EffectsUInt17,)))
end
let f = (x) -> Core.Intrinsics.sext_int(EffectsUInt23, x)
    @test Compiler.is_nothrow(Base.infer_effects(f, (EffectsUInt17,)))
end
let f = (x) -> Core.Intrinsics.trunc_int(EffectsUInt17, x)
    @test Compiler.is_nothrow(Base.infer_effects(f, (EffectsUInt23,)))
end

# issue #57324
module Issue57324
struct T <: AbstractVector{Float64}
    m::Memory{UInt64}
end
function f(w)
    r = Base.OneTo(w.m[1])
    setindex!(w, 0.0, r[1])
end
Base.setindex!(w::T, v, i::Int) = _setindex!(w, i)
function _setindex!(w, i)
    w.m[w.m[1]] = 0 > i ? nothing : 0
    w
end
Base.size(::T) = (0,)
end
let effects = Base.infer_effects(Issue57324.f, (Issue57324.T,))
    @test Compiler.is_terminates(effects)
    @test Compiler.is_notaskstate(effects)
    @test Compiler.is_nortcall(effects)
end

# issue #61590
@test !Compiler.is_consistent(Base.infer_effects(getproperty, (Core.TypeName, Symbol)))
@test !Compiler.is_consistent(Base.infer_effects(getfield, (Core.TypeName, Symbol)))

# task_result_type effects modeling (should have !consistent effect)
let effects = Base.infer_effects(Core.task_result_type, (Task,))
    @test !Compiler.is_consistent(effects)  # !consistent bit should be set
    @test Compiler.is_effect_free(effects)
    @test Compiler.is_nothrow(effects)
    @test Compiler.is_terminates(effects)
end
let effects = Base.infer_effects(Core.task_result_type, (Union{Task,Int},))
    @test Compiler.is_effect_free(effects)
    @test !Compiler.is_nothrow(effects)
end
for argtypes in ((), (Int,), (Task, Task))
    @test !Compiler.is_nothrow(Base.infer_effects(Core.task_result_type, argtypes))
end

# Core._task effects modeling: creating a task terminates and has no UB, but
# accesses task state (scope inheritance, parent RNG split) and may throw
let effects = Base.infer_effects(Core._task, (Function, Int))
    @test !Compiler.is_consistent(effects)
    @test !Compiler.is_effect_free(effects)
    @test !Compiler.is_nothrow(effects)
    @test Compiler.is_terminates(effects)
    @test !Compiler.is_notaskstate(effects)
    @test Compiler.is_noub(effects)
end

# `Base.Experimental.Const` indexing goes through `Core.const_memoryrefget` (#63129) and must
# keep the effects of the corresponding `Array` indexing
let CT = Base.Experimental.Const{Float64,2}
    @test Compiler.is_noub_if_noinbounds(Base.infer_effects(getindex, (CT, Int)))
    @test Compiler.is_effect_free(Base.infer_effects(getindex, (CT, Int)))
    @test Compiler.is_effect_free(Base.infer_effects(getindex, (CT, Int, Int)))
end

# Every `*_partition` builtin the reformulation pass emits must have its effects modeled by
# `builtin_effects`, so that re-deriving the flags of a reformulated statement is no more
# pessimistic than the `getglobal`/`setglobal!` it replaced.
module PartitionEffects
    const c = 42
    global g::Int = 1
end
let 𝕃 = Compiler.SimpleInferenceLattice.instance,
    Const = Compiler.Const,
    part(name) = Base.lookup_binding_partition(Base.get_world_counter(),
                     convert(Core.Binding, GlobalRef(PartitionEffects, name)))
    for f in (Core.getglobal_partition, Core.setglobal_partition, Core.swapglobal_partition,
              Core.replaceglobal_partition, Core.setglobalonce_partition,
              Core.isdefinedglobal_partition, Core.depwarn_binding)
        @test f in Compiler._EFFECTS_KNOWN_BUILTINS
    end

    effects = Compiler.builtin_effects(𝕃, Core.getglobal_partition,
        Any[Const(GlobalRef(PartitionEffects, :c)), Const(part(:c)), Const(:monotonic)], Int)
    @test Compiler.is_effect_free(effects)
    @test Compiler.is_consistent(effects)
    @test !Compiler.is_nothrow(effects) # the memory order argument may be invalid
    effects = Compiler.builtin_effects(𝕃, Core.getglobal_partition,
        Any[Const(GlobalRef(PartitionEffects, :g)), Const(part(:g)), Const(:monotonic)], Int)
    @test Compiler.is_effect_free(effects)
    @test !Compiler.is_consistent(effects)
    # Only a plain store is `:consistent`; the read-modify-write forms return the old value.
    for f in (Core.setglobal_partition, Core.swapglobal_partition, Core.replaceglobal_partition,
              Core.setglobalonce_partition)
        effects = Compiler.builtin_effects(𝕃, f, Any[Const(part(:g)), Int], Int)
        @test !Compiler.is_effect_free(effects)
        @test Compiler.is_consistent(effects) === (f === Core.setglobal_partition)
    end
    Base.deprecate(PartitionEffects, :c)
    effects = Compiler.builtin_effects(𝕃, Core.getglobal_partition,
        Any[Const(GlobalRef(PartitionEffects, :c)), Const(part(:c)), Const(:monotonic)], Int)
    @test !Compiler.is_effect_free(effects)
    Base.deprecate(PartitionEffects, :c, 0)
end

# reading a `const` field of a mutable object is consistent
mutable struct ConstFieldEffects
    const a::Union{String, Nothing}
    b::Union{String, Nothing}
    const p::Ptr{Cvoid}
end
const const_field_effects = ConstFieldEffects("a", "b", C_NULL)
@test Compiler.is_consistent(Base.infer_effects(x -> x.a, (ConstFieldEffects,)))
@test Compiler.is_consistent(Base.infer_effects(x -> x.p, (ConstFieldEffects,)))
@test !Compiler.is_consistent(Base.infer_effects(x -> x.b, (ConstFieldEffects,)))
@test Compiler.is_foldable_nothrow(Base.infer_effects(() -> const_field_effects.a, ()))
@test !Compiler.is_consistent(Base.infer_effects(() -> const_field_effects.b, ()))
abstract type AbstractConstFieldEffects end
@test !Compiler.is_consistent(Base.infer_effects(x -> getfield(x, 1), (Any,)))
@test !Compiler.is_immutable_type(Union{Nothing, T} where T)
@test !Compiler.is_consistent(Base.infer_effects(x -> x.a, (AbstractConstFieldEffects,)))
# `Memory` and `MemoryRef` data pointers are relocated by staticdata.c
@test !Compiler.is_consistent(Base.infer_effects(x -> getfield(x, :ptr), (Memory{Int},)))
@test !Compiler.is_consistent(Base.infer_effects(x -> getfield(x, :ptr_or_offset), (MemoryRef{Int},)))
let 𝕃 = Compiler.SimpleInferenceLattice.instance
    effects = Compiler.builtin_effects(𝕃, getfield, Any[Memory{Int}, Compiler.Const(:ptr)], Ptr{Cvoid})
    @test Compiler.is_consistent_if_inaccessiblememonly(effects)
    @test Compiler.is_inaccessiblemem_or_argmemonly(effects)
    effects = Compiler.builtin_effects(𝕃, getfield, Any[Core.TypeName, Compiler.Const(:constfields)], Ptr{Cvoid})
    @test !Compiler.is_consistent(effects)
    @test Compiler.is_inaccessiblemem_or_argmemonly(effects)
end

# reading a field that never changes accesses no mutable memory
@test Compiler.is_inaccessiblememonly(Base.infer_effects(x -> x.a, (ConstFieldEffects,)))
@test !Compiler.is_inaccessiblememonly(Base.infer_effects(x -> x.b, (ConstFieldEffects,)))
@test Compiler.is_inaccessiblememonly(Base.infer_effects(x -> getfield(x, 1), (Tuple{Vector{Int}},)))
@test !Compiler.is_inaccessiblememonly(Base.infer_effects(x -> getfield(x, :ptr), (Memory{Int},)))

# The fields of a `Core.TypeName` that are not `const` are global state: every value leads to them,
# also a function or a type, which is mutation free otherwise
set_max_methods!(tn::Core.TypeName) = (tn.max_methods = 0x03; nothing)
set_max_methods!(@nospecialize T::DataType) = set_max_methods!(T.name)
set_max_methods!(@nospecialize f::Function) = set_max_methods!(typeof(f))
get_max_methods(@nospecialize f::Function) = typeof(f).name.max_methods
for T in (Core.TypeName, DataType, Function, typeof(sin))
    @test !Compiler.is_effect_free(Base.infer_effects(set_max_methods!, (T,)))
    @test !fully_eliminated(x -> (set_max_methods!(x); nothing), (T,))
end
@test !Compiler.is_effect_free(Base.infer_effects((x, v) -> (setfield!(x, :singletonname, v); nothing), (Core.TypeName, Symbol)))
@test !Compiler.is_effect_free(Base.infer_effects((x, n, v) -> (setfield!(x, n, v); nothing), (Core.TypeName, Symbol, UInt8)))
for T in (Function, typeof(sin))
    @test !Compiler.is_consistent(Base.infer_effects(get_max_methods, (T,)))
end
@test !fully_eliminated(() -> get_max_methods(sin), ())
@test !Compiler.is_consistent(Base.infer_effects(x -> isdefined(x, :partial), (Core.TypeName,)))
# but not the fields that don't change
@test Compiler.is_foldable(Base.infer_effects(x -> x.flags, (Core.TypeName,)))
@test Compiler.is_foldable(Base.infer_effects(nameof, (typeof(sin),)))
@test fully_eliminated(() -> nameof(sin), (); retval=:sin)
let f = function (x) end, g = function (x) end
    @noinline getm() = (Int(get_max_methods(f)), Int(get_max_methods(g)))
    setall!(fs) = for f in fs; set_max_methods!(f); end
    @test getm() == (0, 0)
    setall!((f, g))
    @test getm() == (3, 3)
end

# relocated pointer fields are not folded from constant objects
const relocatable_mem = Memory{Int}(undef, 2)
const relocatable_refs = (memoryref(relocatable_mem, 1), memoryref(relocatable_mem, 2))
relocatable_ptr(m) = m.ptr
@test !fully_eliminated(() -> relocatable_mem.ptr, ())
@test !fully_eliminated(() -> relocatable_ptr(relocatable_mem), ())
@test !fully_eliminated(() -> getfield(relocatable_refs[1], :ptr_or_offset), ())
@test !any(get_code(c -> getfield(c ? relocatable_refs[1] : relocatable_refs[2], :ptr_or_offset), (Bool,))) do x
    x isa PhiNode && any(v -> v isa Ptr, x.values)
end

# comparing effects whose `:consistent` conditions differ
let c(v) = Compiler.Effects(Compiler.EFFECTS_TOTAL; consistent=v)
    NR = Compiler.CONSISTENT_IF_NOTRETURNED
    IM = Compiler.CONSISTENT_IF_INACCESSIBLEMEMONLY
    AF = Compiler.ALWAYS_FALSE
    @test !Compiler.is_better_effects(c(NR), c(IM))
    @test !Compiler.is_better_effects(c(IM), c(NR))
    @test !Compiler.is_better_effects(c(NR | IM), c(IM))
    @test Compiler.is_better_effects(c(NR), c(NR | IM))
    @test Compiler.is_better_effects(c(AF), Compiler.Effects(c(AF); nothrow=false))
end

# `GC.@preserve` markers are effect-free globally, not effect-free if inaccessiblememonly
let src = code_typed1(x -> GC.@preserve(x, 1), (Vector{Int},); optimize=false)
    i = findfirst(x -> isexpr(x, :gc_preserve_begin), src.code)::Int
    @test iszero(src.ssaflags[i] & Compiler.IR_FLAG_EFIIMO)
end

# `new_opaque_closure` throws on an argument tuple whose arity does not fit the method, on an
# argument type that is not a tuple `DataType` (a `Type{Tuple{Int}}`-typed value may be a
# `UnionAll` rep, unlike the result of `Core.apply_type(Tuple, ...)`), and on free type variables
# in the argument type or the bounds, so it must not be removed
oc_arity_mismatch() = (Base.Experimental.@opaque Tuple{Int,Int}->_ (x)->x; nothing)
@eval oc_arity_va() = ($(Expr(:opaque_closure, Tuple{Vararg{Int}}, Union{}, Any, false, :((x)->1))); nothing)
@test Base.infer_return_type(oc_arity_mismatch, ()) === Union{}
@test !Compiler.is_nothrow(Base.infer_effects(oc_arity_mismatch, ()))
@test Base.infer_return_type(oc_arity_va, ()) === Union{}
@test !Compiler.is_nothrow(Base.infer_effects(oc_arity_va, ()))
let T = TypeVar(:T)
    @eval oc_freetv_lb() = ($(Expr(:opaque_closure, Tuple{}, Vector{T}, Any, true, :(()->1))); nothing)
    @eval oc_freetv_ub() = ($(Expr(:opaque_closure, Tuple{}, Union{}, Vector{T}, true, :(()->1))); nothing)
    @eval oc_freetv_argt() = ($(Expr(:opaque_closure, Tuple{T}, Union{}, Any, false, :((x)->1))); nothing)
end
@eval oc_unionall_argt() = ($(Expr(:opaque_closure, Tuple{Vector{T}} where T, Union{}, Any, true, :((x)->1))); nothing)
oc_abstract_ub(@nospecialize(T::Type)) = (Base.Experimental.@opaque Tuple{Int}->T (x)->x; nothing)
@test !fully_eliminated(oc_freetv_lb, ())
@test !fully_eliminated(oc_freetv_ub, ())
@test !fully_eliminated(oc_freetv_argt, ())
@test !fully_eliminated(oc_unionall_argt, ())
@test !fully_eliminated(oc_abstract_ub, (Type,))
struct OCArgtHolder; t::Type{Tuple{Int}}; end
struct OCTypeHolder; t::Type{Int}; end
@eval oc_typeeq_argt(h::OCArgtHolder) = ($(Expr(:opaque_closure, :(h.t), Union{}, Any, true, :((x)->1))); nothing)
oc_typeeq_apply_type(h::OCTypeHolder) = (Base.Experimental.@opaque Tuple{h.t}->Int (x)->x; nothing)
@test !fully_eliminated(oc_typeeq_argt, (OCArgtHolder,))
@test !any(x -> isexpr(x, :new_opaque_closure), code_typed1(oc_typeeq_apply_type, (OCTypeHolder,)).code)
oc_valid_dead() = (Base.Experimental.@opaque Tuple{Int}->Int (x)->x; nothing)
@test fully_eliminated(oc_valid_dead, ())
oc_valid_va_dead() = (Base.Experimental.@opaque Tuple{Int,Vararg{Int}}->Int (x, ys...)->x; nothing)
oc_valid_va_fixed_dead() = (Base.Experimental.@opaque Tuple{Int,Int}->Int (ys...)->1; nothing)
@test fully_eliminated(oc_valid_va_dead, ())
@test fully_eliminated(oc_valid_va_fixed_dead, ())

# free type variables in an exactly known argument type or bound make `new_opaque_closure`
# throw, so it is inferred as `Union{}` rather than inferring the closure with them
let T = TypeVar(:T)
    @eval oc_freetv_argt_used() = $(Expr(:opaque_closure, Tuple{T}, Union{}, Any, true, :((x)->1)))
    @eval oc_freetv_apply_type_used() = $(Expr(:opaque_closure, :(Core.apply_type(Tuple, $T)), Union{}, Any, true, :((x)->1)))
    @eval oc_freetv_va_used() = $(Expr(:opaque_closure, Tuple{Vararg{T}}, Union{}, Any, true, :((xs...)->1)))
    @eval oc_freetv_lb_used() = $(Expr(:opaque_closure, Tuple{}, Vector{T}, Any, true, :(()->1)))
    @eval oc_freetv_ub_used() = $(Expr(:opaque_closure, Tuple{}, Union{}, Vector{T}, true, :(()->1)))
end
for f in (oc_freetv_argt_used, oc_freetv_apply_type_used, oc_freetv_va_used,
          oc_freetv_lb_used, oc_freetv_ub_used)
    @test Base.infer_return_type(f, ()) === Union{}
    @test !Compiler.is_nothrow(Base.infer_effects(f, ()))
end

@testset "is_better_effects" begin
    (; ALWAYS_TRUE, ALWAYS_FALSE) = Compiler
    # each field's values, from best to worst
    orders = (
        :consistent => (ALWAYS_TRUE, Compiler.CONSISTENT_IF_NOTRETURNED, ALWAYS_FALSE),
        :consistent => (ALWAYS_TRUE, Compiler.CONSISTENT_IF_INACCESSIBLEMEMONLY, ALWAYS_FALSE),
        :effect_free => (ALWAYS_TRUE, Compiler.EFFECT_FREE_IF_INACCESSIBLEMEMONLY, ALWAYS_FALSE),
        :reset_safe => (ALWAYS_TRUE, Compiler.RESET_SAFE_IF_INACCESSIBLEMEMONLY, ALWAYS_FALSE),
        :nothrow => (true, false),
        :terminates => (true, false),
        :notaskstate => (true, false),
        :inaccessiblememonly => (ALWAYS_TRUE, Compiler.INACCESSIBLEMEM_OR_ARGMEMONLY, ALWAYS_FALSE),
        :noub => (ALWAYS_TRUE, Compiler.NOUB_IF_NOINBOUNDS, ALWAYS_FALSE),
        :nonoverlayed => (ALWAYS_TRUE, Compiler.CONSISTENT_OVERLAY, ALWAYS_FALSE),
        :nortcall => (true, false),
    )
    total = Compiler.EFFECTS_TOTAL
    for (field, values) in orders, i in eachindex(values), j in eachindex(values)
        new = Compiler.Effects(total; field => values[i])
        old = Compiler.Effects(total; field => values[j])
        @test Compiler.is_better_effects(new, old) == (i < j)
    end
    # better in one field but worse in another is not better
    @test !Compiler.is_better_effects(Compiler.Effects(total; nothrow=false),
                                      Compiler.Effects(total; terminates=false))
end

# a condition that is only a `Bool` the first time around the loop
function condition_changes_type(k)
    x = true
    for _ in 1:k
        x ? nothing : nothing
        x = 1
    end
end
@test !Compiler.is_nothrow(Base.infer_effects(condition_changes_type, (Int,)))

# a value that is not `:consistent` can decide a branch in the next iteration of a loop, and with it
# which `return` is reached, or if the loop ends
const inconsistent_loop_ref = Ref(1)
Base.@assume_effects :terminates_locally function inconsistent_loop_branch(n::Int)
    x = 0
    while n > 0
        n -= 1
        x == 2 && return 1
        x = inconsistent_loop_ref[]
    end
    return 0
end
@test !Compiler.is_consistent(Base.infer_effects(inconsistent_loop_branch, (Int,)))
function inconsistent_loop_terminate()
    x = 0
    while x != 2
        x = inconsistent_loop_ref[]
    end
    return 0
end
@test !Compiler.is_consistent(Base.infer_effects(inconsistent_loop_terminate))
