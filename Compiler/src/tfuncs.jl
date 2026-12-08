# This file is a part of Julia. License is MIT: https://julialang.org/license

#############
# constants #
#############

"""
    @nospecs def

Adds `@nospecialize` annotation to non-annotated arguments of `def`.
```julia
(Core.Compiler) julia> @macroexpand @nospecs function tfunc(𝕃::AbstractLattice, x, y::Bool, zs...)
                           x, ys
                       end
:(function tfunc(\$(Expr(:meta, :specialize, :(𝕃::AbstractLattice))), x, y::Bool, zs...)
      #= REPL[3]:1 =#
      \$(Expr(:meta, :nospecialize, :x, :zs))
      #= REPL[3]:2 =#
      (x, ys)
  end)
```
"""
macro nospecs(ex)
    is_function_def(ex) || throw(ArgumentError("expected function definition"))
    args, body = ex.args
    if isexpr(args, :call)
        args = args.args[2:end] # skip marking `@nospecialize` on the function itself
    else
        @assert isexpr(args, :tuple) # anonymous function
        args = args.args
    end
    names = Symbol[]
    for arg in args
        isexpr(arg, :macrocall) && continue
        if isexpr(arg, :...)
            arg = arg.args[1]
        elseif isexpr(arg, :kw)
            arg = arg.args[1]
        end
        isexpr(arg, :(::)) && continue
        @assert arg isa Symbol
        push!(names, arg)
    end
    @assert isexpr(body, :block)
    isempty(names) && throw(ArgumentError("no arguments for @nospec"))
    lin = first(body.args)::LineNumberNode
    nospec = Expr(:macrocall, GlobalRef(@__MODULE__, :var"@nospecialize"), lin, names...)
    insert!(body.args, 2, nospec)
    return esc(ex)
end

const INT_INF = typemax(Int) # integer infinity

const N_IFUNC = reinterpret(Int32, cpu_supports) + 1
const T_IFUNC = Vector{Tuple{Int, Int, Any}}(undef, N_IFUNC)
const T_IFUNC_COST = Vector{Int}(undef, N_IFUNC)
const T_FFUNC_KEY = Vector{Any}()
const T_FFUNC_VAL = Vector{Tuple{Int, Int, Any}}()
const T_FFUNC_COST = Vector{Int}()
function find_tfunc(@nospecialize f)
    for i = 1:length(T_FFUNC_KEY)
        if T_FFUNC_KEY[i] === f
            return i
        end
    end
end

const DATATYPE_TYPES_FIELDINDEX = fieldindex(DataType, :types)
const DATATYPE_NAME_FIELDINDEX = fieldindex(DataType, :name)
const DATATYPE_SUPER_FIELDINDEX = fieldindex(DataType, :super)

##########
# tfuncs #
##########

# Note that in most places in the compiler here, we'll assume that T=Type{S} is well-formed,
# and implies that `S <: Type`, not `1::Type{1}`, for example.
# This means that isType(T) implies we can call subtype on type_parameter(T), etc.
# Use isTypeEq(T) or isTypeEgal(T) where equality-only and egality-certain
# type-object kinds need to be distinguished.

function add_tfunc(f::IntrinsicFunction, minarg::Int, maxarg::Int, @nospecialize(tfunc), cost::Int)
    idx = reinterpret(Int32, f) + 1
    T_IFUNC[idx] = (minarg, maxarg, tfunc)
    T_IFUNC_COST[idx] = cost
end
function add_tfunc(@nospecialize(f::Builtin), minarg::Int, maxarg::Int, @nospecialize(tfunc), cost::Int)
    push!(T_FFUNC_KEY, f)
    push!(T_FFUNC_VAL, (minarg, maxarg, tfunc))
    push!(T_FFUNC_COST, cost)
end

add_tfunc(throw, 1, 1, @nospecs((𝕃::AbstractLattice, x)->Bottom), 0)
add_tfunc(Core.throw_methoderror, 1, INT_INF, @nospecs((𝕃::AbstractLattice, x)->Bottom), 0)

"""
    TypeCandidates

A conservative summary of the runtime type objects that an abstract value may evaluate to,
i.e. of the possible runtime values `T` with `T isa Type`. It is only ever produced as part of
a [`TypeValueInfo`](@ref), and says nothing about values that are not types.

- `upper`: every possible runtime type object `T` satisfies `T <: upper`. This is the raw
  represented type, not a bound on its instances: it is `Union{}` for the type object
  `Union{}` and `Type{1}` for the type object `Type{1}`, although neither has instances.
  It is not narrowed by the declared bounds of a type either, since e.g. the type object
  `Complex{T} where String<:T<:String` is a possible value of type
  `Type{Complex{T}} where T<:AbstractString`, but it is not `<: Complex`.
- `inst`: an upper bound on the instances of every possible runtime type object, which is a
  lattice element (valid as a type tag) or `Union{}`. Use [`instance_upper_bound`](@ref) to
  get it.
- `exact`: every possible runtime type object `T` satisfies `T == upper`. This is type
  equality, not egality (`===`), and is conditional on the value being a type at all.
- `all_concrete`: every possible runtime type object is a concrete type. This too is
  conditional on the value being a type. It is never set for a value of type `Type{T}`,
  which may be a representation that is `==` to `T` but not concrete, e.g.
  `Union{U,V} where {U<:Int,V<:Int}` for `Type{Int}`.
- `may_be_bottom`: whether the runtime type object may be `Union{}` itself. This says nothing
  about whether the instances of `upper` are empty.

A flag that is `false` is always a conservative answer except for `may_be_bottom`, for which
`true` is: `exact = false` does not claim that there are several candidates, and
`may_be_bottom = true` does not claim that the candidate `Union{}` is actually possible.

While analyzing the body of a `UnionAll`, `upper` and `inst` may refer to its type variables.
In a final result they have free type variables only if the type objects themselves may have
them (e.g. for `Const(Vector{T})` with a free `T`, or a `Type{Vector{T}}` made by `apply_type`
with a `PartialTypeVar`), so a caller that substitutes, quotes or compares them as closed types
must check `has_free_typevars`.
"""
struct TypeCandidates
    upper::Any
    inst::Any
    exact::Bool
    all_concrete::Bool
    may_be_bottom::Bool
    TypeCandidates(@nospecialize(upper), @nospecialize(inst), exact::Bool, all_concrete::Bool, may_be_bottom::Bool) =
        new(upper, inst, exact, all_concrete, may_be_bottom)
end

"""
    TypeValueInfo

The result of [`instanceof_tfunc`](@ref): what an abstract value tells about the runtime type
objects it may evaluate to.

- `types::Union{Nothing,TypeCandidates}`: `nothing` if the value cannot be a type object at
  runtime, otherwise a [`TypeCandidates`](@ref) summary of the type objects it may be.
  Note that `nothing` does not mean that the represented types have no instances: the type
  objects `Union{}` and `Type{1}` are reported as candidates, whose instances are empty.
- `may_be_nontype::Bool`: whether the value may be something other than a type object at
  runtime. `false` guarantees that it is not.

For an unreachable value, `types` is `nothing` and `may_be_nontype` is `false`.

Properties of `types` that are conditional on the value being a type (`exact` and
`all_concrete`) are enough to compute the normal result of an operation that throws when
given a value that is not a type, but not to prove that it does not throw: that requires
`may_be_nontype` to be `false` as well.
"""
struct TypeValueInfo
    types::Union{Nothing,TypeCandidates}
    may_be_nontype::Bool
end

# an upper bound on the instances of the type object `T`, as a lattice element
instance_bound_of(@nospecialize T) = valid_as_lattice(T, true) ? T : Bottom

# the candidates of a value that is the type object `T` itself
egal_type_candidates(@nospecialize T) =
    TypeCandidates(T, instance_bound_of(T), true, isconcretetype(T), T === Bottom)

"""
    instanceof_tfunc(t)::TypeValueInfo

Analyze the runtime type objects that a value of abstract type `t` may be: the inverse of
`typeof_tfunc`. See [`TypeValueInfo`](@ref) and [`instance_upper_bound`](@ref).
"""
function instanceof_tfunc(@nospecialize t)
    if isa(t, Const)
        T = t.val
        isa(T, Type) || return TypeValueInfo(nothing, true)
        return TypeValueInfo(egal_type_candidates(T), false)
    end
    t = widenconst(t)
    types = _instanceof_tfunc(t, t)
    if types !== nothing && types.may_be_bottom && !hasintersect(t, Core.TypeofBottom)
        types = TypeCandidates(types.upper, types.inst, types.exact, types.all_concrete, false)
    end
    return TypeValueInfo(types, !(t <: Type))
end

"""
    instance_upper_bound(info::TypeValueInfo)

Return an upper bound on the instances of the runtime type objects described by `info`, as an
inference lattice element. It is `Union{}` if there are no candidate type objects, and also if
the candidates have no instances. This is the type of the value of e.g. `x::T` when it does not
throw, but it says nothing about whether `T` is a type.
"""
instance_upper_bound(info::TypeValueInfo) = (types = info.types; types === nothing ? Bottom : types.inst)

"""
    known_exact_type(info::TypeValueInfo)

Return `T` if every possible runtime value described by `info` is a type object `== T`, and
`nothing` otherwise: if the value may not be a type, may be one of several types, or is
unreachable. Unlike `info.types.exact`, this is not conditional on the value being a type, so
it may be used to prove that an operation that requires a type does not throw. It is still type
equality: unless it is known otherwise (e.g. from `Const` or `Core.TypeEgal`), the value may be
a representation `== T` that is not `=== T`, so this does not allow replacing it with the
constant `T`. `T` is the represented type and not a bound on its instances (see
[`instance_upper_bound`](@ref)), and it may have free type variables if the value does.
"""
function known_exact_type(info::TypeValueInfo)
    types = info.types
    (types === nothing || info.may_be_nontype || !types.exact) && return nothing
    return types.upper
end

"""
    known_concrete_types(info::TypeValueInfo)

Return the upper bound `info.types.upper` if every possible runtime value described by `info`
is a concrete type object, and `nothing` otherwise: if the value may not be a type, may be a
type that is not concrete (such as `Union{}`, or a non-concrete representation that is `==`
to a concrete type), or is unreachable. Unlike `info.types.all_concrete`, this is not
conditional on the value being a type. The result bounds the type objects, not their
instances, so it keeps uninhabited (but concrete) candidates such as `Some{Union{}}`.
"""
function known_concrete_types(info::TypeValueInfo)
    types = info.types
    (types === nothing || info.may_be_nontype || !types.all_concrete) && return nothing
    return types.upper
end

# `t` is a widened type, which may refer to the type variables of `troot`.
# Returns `nothing` if a value of type `t` cannot be a type object.
function _instanceof_tfunc(@nospecialize(t), @nospecialize(troot))
    if t === Bottom
        return nothing # runtime unreachable
    elseif t === typeof(Bottom)
        return TypeCandidates(Bottom, Bottom, true, false, true)
    elseif isa(t, Union)
        # split before the `hasintersect` check below, which would treat a `TypeVar` arm as a
        # rigid type rather than as any type within its bounds
        a = _instanceof_tfunc(unwraptv(t.a), troot)
        b = _instanceof_tfunc(unwraptv(t.b), troot)
        a === nothing && return b # nothing is an identity only for the type candidates
        b === nothing && return a
        # at runtime, the value is exactly one of the candidates of `a` or of `b`
        exact = a.exact && b.exact && a.upper == b.upper
        return TypeCandidates(Union{a.upper, b.upper}, Union{a.inst, b.inst}, exact,
            a.all_concrete && b.all_concrete, a.may_be_bottom || b.may_be_bottom)
    elseif !hasintersect(t, Type)
        return nothing # not a type
    elseif isTypeEgal(t)
        # the value is exactly (`===`) the closed type `T`
        T = type_parameter(t)
        isa(T, Type) || return nothing
        return egal_type_candidates(T)
    elseif isTypeEq(t)
        T = type_parameter(t)
        # a value that is `==` to something that is not a type is not possible
        isa(T, Type) || isa(T, TypeVar) || return nothing
        isvalid = valid_as_lattice(T, true)
        # (before widening, which may replace a type variable by its upper bound)
        exact = !has_free_typevars(T)
        may_be_bottom = !exact || T == Bottom
        if troot isa UnionAll
            # Free `TypeVar`s inside `Type` has violated the "diagonal" rule.
            # Widen them before `UnionAll` rewraping to relax concrete constraint.
            T = widen_diagonal(T, troot)
        end
        # the value may be any representation `== T`, which need not be concrete
        return TypeCandidates(T, isvalid ? T : Bottom, exact, false, may_be_bottom)
    elseif isa(t, UnionAll)
        t′ = unwrap_unionall(t)
        types = _instanceof_tfunc(t′, rewrap_unionall(t, troot))
        types === nothing && return nothing
        t′′ = types.upper
        upper = rewrap_unionall(t′′, t)
        inst = rewrap_unionall(types.inst, t)
        if t′′ isa DataType && t′′.name !== Tuple.name && !has_free_typevars(upper)
            # a real instance must be of a valid type, which is within the declared bounds of
            # the type, so we can intersect with the original wrapper. The type object itself
            # need not be (see `TypeCandidates`), so `upper` must not be narrowed.
            inst = instance_bound_of(typeintersect(inst, t′′.name.wrapper))
        end
        # If this is a NamedTuple type with known names but an unknown tuple type
        # parameter, use the length of the names to constrain the tuple type.
        if t′′ isa DataType && t′′.name === _NAMEDTUPLE_NAME && t′′.parameters[1] isa Tuple && has_free_typevars(t′′)
            names = t′′.parameters[1]::Tuple
            n = length(names)
            nt_bound = NamedTuple{names, T} where T<:NTuple{n, Any}
            inst = instance_bound_of(typeintersect(inst, nt_bound))
        end
        return TypeCandidates(upper, inst, types.exact, types.all_concrete, types.may_be_bottom)
    end
    return TypeCandidates(Any, Any, false, false, true)
end

# IntrinsicFunction
# =================

# conversion
# ----------

@nospecs bitcast_tfunc(𝕃::AbstractLattice, t, x) = bitcast_tfunc(widenlattice(𝕃), t, x)
@nospecs bitcast_tfunc(::JLTypeLattice, t, x) = instance_upper_bound(instanceof_tfunc(t))
@nospecs conversion_tfunc(𝕃::AbstractLattice, t, x) = conversion_tfunc(widenlattice(𝕃), t, x)
@nospecs conversion_tfunc(::JLTypeLattice, t, x) = instance_upper_bound(instanceof_tfunc(t))

add_tfunc(bitcast, 2, 2, bitcast_tfunc, 0)
add_tfunc(sext_int, 2, 2, conversion_tfunc, 0)
add_tfunc(zext_int, 2, 2, conversion_tfunc, 0)
add_tfunc(trunc_int, 2, 2, conversion_tfunc, 0)
add_tfunc(fptoui, 2, 2, conversion_tfunc, 1)
add_tfunc(fptosi, 2, 2, conversion_tfunc, 1)
add_tfunc(uitofp, 2, 2, conversion_tfunc, 1)
add_tfunc(sitofp, 2, 2, conversion_tfunc, 1)
add_tfunc(fptrunc, 2, 2, conversion_tfunc, 1)
add_tfunc(fpext, 2, 2, conversion_tfunc, 1)

# arithmetic
# ----------

@nospecs math_tfunc(𝕃::AbstractLattice, x) = math_tfunc(widenlattice(𝕃), x)
@nospecs math_tfunc(𝕃::AbstractLattice, x, y) = math_tfunc(widenlattice(𝕃), x, y)
@nospecs math_tfunc(𝕃::AbstractLattice, x, y, z) = math_tfunc(widenlattice(𝕃), x, y, z)
@nospecs math_tfunc(::JLTypeLattice, x) = widenconst(x)
@nospecs math_tfunc(::JLTypeLattice, x, y) = widenconst(x)
@nospecs math_tfunc(::JLTypeLattice, x, y, z) = widenconst(x)

add_tfunc(neg_int, 1, 1, math_tfunc, 0)
add_tfunc(add_int, 2, 2, math_tfunc, 1)
add_tfunc(sub_int, 2, 2, math_tfunc, 1)
add_tfunc(mul_int, 2, 2, math_tfunc, 3)
add_tfunc(sdiv_int, 2, 2, math_tfunc, 20)
add_tfunc(udiv_int, 2, 2, math_tfunc, 20)
add_tfunc(srem_int, 2, 2, math_tfunc, 20)
add_tfunc(urem_int, 2, 2, math_tfunc, 20)
add_tfunc(neg_float, 1, 1, math_tfunc, 1)
add_tfunc(add_float, 2, 2, math_tfunc, 2)
add_tfunc(sub_float, 2, 2, math_tfunc, 2)
add_tfunc(mul_float, 2, 2, math_tfunc, 4)
add_tfunc(div_float, 2, 2, math_tfunc, 10)
add_tfunc(min_float, 2, 2, math_tfunc, 1)
add_tfunc(max_float, 2, 2, math_tfunc, 1)
add_tfunc(fma_float, 3, 3, math_tfunc, 8)
add_tfunc(muladd_float, 3, 3, math_tfunc, 8)

# fast arithmetic
add_tfunc(neg_float_fast, 1, 1, math_tfunc, 1)
add_tfunc(add_float_fast, 2, 2, math_tfunc, 2)
add_tfunc(sub_float_fast, 2, 2, math_tfunc, 2)
add_tfunc(mul_float_fast, 2, 2, math_tfunc, 4)
add_tfunc(div_float_fast, 2, 2, math_tfunc, 10)
add_tfunc(min_float_fast, 2, 2, math_tfunc, 1)
add_tfunc(max_float_fast, 2, 2, math_tfunc, 1)

# bitwise operators
# -----------------

@nospecs and_int_tfunc(𝕃::AbstractLattice, x, y) = and_int_tfunc(widenlattice(𝕃), x, y)
@nospecs function and_int_tfunc(𝕃::ConstsLattice, x, y)
    if isa(x, Const) && x.val === false && widenconst(y) === Bool
        return Const(false)
    elseif isa(y, Const) && y.val === false && widenconst(x) === Bool
        return Const(false)
    end
    return and_int_tfunc(widenlattice(𝕃), x, y)
end
@nospecs and_int_tfunc(::JLTypeLattice, x, y) = widenconst(x)

@nospecs or_int_tfunc(𝕃::AbstractLattice, x, y) = or_int_tfunc(widenlattice(𝕃), x, y)
@nospecs function or_int_tfunc(𝕃::ConstsLattice, x, y)
    if isa(x, Const) && x.val === true && widenconst(y) === Bool
        return Const(true)
    elseif isa(y, Const) && y.val === true && widenconst(x) === Bool
        return Const(true)
    end
    return or_int_tfunc(widenlattice(𝕃), x, y)
end
@nospecs or_int_tfunc(::JLTypeLattice, x, y) = widenconst(x)

@nospecs shift_tfunc(𝕃::AbstractLattice, x, y) = shift_tfunc(widenlattice(𝕃), x, y)
@nospecs shift_tfunc(::JLTypeLattice, x, y) = widenconst(x)

function not_tfunc(𝕃::AbstractLattice, @nospecialize(b))
    if isa(b, Conditional)
        return Conditional(b.slot, b.ssadef, b.elsetype, b.thentype)
    elseif isa(b, Const)
        return Const(not_int(b.val))
    end
    return math_tfunc(𝕃, b)
end

add_tfunc(and_int, 2, 2, and_int_tfunc, 1)
add_tfunc(or_int, 2, 2, or_int_tfunc, 1)
add_tfunc(xor_int, 2, 2, math_tfunc, 1)
add_tfunc(not_int, 1, 1, not_tfunc, 0) # usually used as not_int(::Bool) to negate a condition
add_tfunc(shl_int, 2, 2, shift_tfunc, 1)
add_tfunc(lshr_int, 2, 2, shift_tfunc, 1)
add_tfunc(ashr_int, 2, 2, shift_tfunc, 1)
add_tfunc(bswap_int, 1, 1, math_tfunc, 1)
add_tfunc(ctpop_int, 1, 1, math_tfunc, 1)
add_tfunc(ctlz_int, 1, 1, math_tfunc, 1)
add_tfunc(cttz_int, 1, 1, math_tfunc, 1)
add_tfunc(checked_sdiv_int, 2, 2, math_tfunc, 40)
add_tfunc(checked_udiv_int, 2, 2, math_tfunc, 40)
add_tfunc(checked_srem_int, 2, 2, math_tfunc, 40)
add_tfunc(checked_urem_int, 2, 2, math_tfunc, 40)

# functions
# ---------

add_tfunc(abs_float, 1, 1, math_tfunc, 2)
add_tfunc(copysign_float, 2, 2, math_tfunc, 2)
add_tfunc(flipsign_int, 2, 2, math_tfunc, 1)
add_tfunc(ceil_llvm, 1, 1, math_tfunc, 10)
add_tfunc(floor_llvm, 1, 1, math_tfunc, 10)
add_tfunc(trunc_llvm, 1, 1, math_tfunc, 10)
add_tfunc(rint_llvm, 1, 1, math_tfunc, 10)
add_tfunc(sqrt_llvm, 1, 1, math_tfunc, 20)
add_tfunc(sqrt_llvm_fast, 1, 1, math_tfunc, 20)

# comparisons
# -----------

@nospecs cmp_tfunc(𝕃::AbstractLattice, a, b) = cmp_tfunc(widenlattice(𝕃), a, b)
@nospecs cmp_tfunc(::JLTypeLattice, a, b) = Bool

add_tfunc(eq_int, 2, 2, cmp_tfunc, 1)
add_tfunc(ne_int, 2, 2, cmp_tfunc, 1)
add_tfunc(slt_int, 2, 2, cmp_tfunc, 1)
add_tfunc(ult_int, 2, 2, cmp_tfunc, 1)
add_tfunc(sle_int, 2, 2, cmp_tfunc, 1)
add_tfunc(ule_int, 2, 2, cmp_tfunc, 1)
add_tfunc(eq_float, 2, 2, cmp_tfunc, 2)
add_tfunc(ne_float, 2, 2, cmp_tfunc, 2)
add_tfunc(lt_float, 2, 2, cmp_tfunc, 2)
add_tfunc(le_float, 2, 2, cmp_tfunc, 2)
add_tfunc(fpiseq, 2, 2, cmp_tfunc, 1)
add_tfunc(eq_float_fast, 2, 2, cmp_tfunc, 1)
add_tfunc(ne_float_fast, 2, 2, cmp_tfunc, 1)
add_tfunc(lt_float_fast, 2, 2, cmp_tfunc, 1)
add_tfunc(le_float_fast, 2, 2, cmp_tfunc, 1)

# checked arithmetic
# ------------------

@nospecs chk_tfunc(𝕃::AbstractLattice, x, y) = chk_tfunc(widenlattice(𝕃), x, y)
@nospecs chk_tfunc(::JLTypeLattice, x, y) = Tuple{widenconst(x), Bool}

add_tfunc(checked_sadd_int, 2, 2, chk_tfunc, 2)
add_tfunc(checked_uadd_int, 2, 2, chk_tfunc, 2)
add_tfunc(checked_ssub_int, 2, 2, chk_tfunc, 2)
add_tfunc(checked_usub_int, 2, 2, chk_tfunc, 2)
add_tfunc(checked_smul_int, 2, 2, chk_tfunc, 5)
add_tfunc(checked_umul_int, 2, 2, chk_tfunc, 5)

# other, misc
# -----------

@nospecs function llvmcall_tfunc(𝕃::AbstractLattice, fptr, rt, at, a...)
    return instance_upper_bound(instanceof_tfunc(rt))
end
add_tfunc(Core.Intrinsics.llvmcall, 3, INT_INF, llvmcall_tfunc, 10)

@nospecs cglobal_tfunc(𝕃::AbstractLattice, fptr) = Ptr{Cvoid}
@nospecs function cglobal_tfunc(𝕃::AbstractLattice, fptr, t)
    isa(t, Const) && return isa(t.val, Type) ? Ptr{t.val} : Ptr
    return isType(t) ? Ptr{type_parameter(t)} : Ptr
end
add_tfunc(Core.Intrinsics.cglobal, 1, 2, cglobal_tfunc, 5)

add_tfunc(Core.Intrinsics.have_fma, 1, 1, @nospecs((𝕃::AbstractLattice, x)->Bool), 1)
add_tfunc(Core.Intrinsics.cpu_supports, 1, 1, @nospecs((𝕃::AbstractLattice, x)->Bool), 1)

# builtin functions
# =================

@nospecs function ifelse_tfunc(𝕃::AbstractLattice, cnd, x, y)
    cnd = widenslotwrapper(cnd)
    if isa(cnd, Const)
        if cnd.val === true
            return x
        elseif cnd.val === false
            return y
        else
            return Bottom
        end
    elseif !hasintersect(widenconst(cnd), Bool)
        return Bottom
    end
    return tmerge(𝕃, x, y)
end
add_tfunc(Core.ifelse, 3, 3, ifelse_tfunc, 1)

@nospecs function ifelse_nothrow(𝕃::AbstractLattice, cond, x, y)
    ⊑ = partialorder(𝕃)
    return cond ⊑ Bool
end

@nospecs egal_tfunc(𝕃::AbstractLattice, x, y) = egal_tfunc(widenlattice(𝕃), x, y)
@nospecs function egal_tfunc(𝕃::MustAliasesLattice, x, y)
    return egal_tfunc(widenlattice(𝕃), widenmustalias(x), widenmustalias(y))
end
@nospecs function egal_tfunc(𝕃::ConditionalsLattice, x, y)
    if isa(x, Conditional)
        y = widenconditional(y)
        if isa(y, Const)
            y.val === false && return Conditional(x.slot, x.ssadef, x.elsetype, x.thentype)
            y.val === true && return x
            return Const(false)
        end
    elseif isa(y, Conditional)
        x = widenconditional(x)
        if isa(x, Const)
            x.val === false && return Conditional(y.slot, y.ssadef, y.elsetype, y.thentype)
            x.val === true && return y
            return Const(false)
        end
    end
    return egal_tfunc(widenlattice(𝕃), x, y)
end
@nospecs function egal_tfunc(𝕃::ConstsLattice, x, y)
    if isa(x, Const) && isa(y, Const)
        return Const(x.val === y.val)
    elseif (isa(x, Const) && y === typeof(x.val) && issingletontype(y)) ||
           (isa(y, Const) && x === typeof(y.val) && issingletontype(x))
        return Const(true)
    end
    return egal_tfunc(widenlattice(𝕃), x, y)
end
@nospecs function egal_tfunc(::JLTypeLattice, x, y)
    hasintersect(widenconst_split(x), widenconst_split(y)) || return Const(false)
    return Bool
end
add_tfunc(===, 2, 2, egal_tfunc, 1)

function isdefined_nothrow(𝕃::AbstractLattice, argtypes::Vector{Any})
    if length(argtypes) ≠ 2
        # TODO prove nothrow when ordering is specified
        return false
    end
    return isdefined_nothrow(𝕃, argtypes[1], argtypes[2])
end
@nospecs function isdefined_nothrow(𝕃::AbstractLattice, x, name)
    ⊑ = partialorder(𝕃)
    isvarargtype(x) && return false
    isvarargtype(name) && return false
    if hasintersect(widenconst(x), Module)
        return name ⊑ Symbol
    else
        return name ⊑ Symbol || name ⊑ Int
    end
end

@nospecs function isdefined_tfunc(𝕃::AbstractLattice, arg1, sym, order)
    return isdefined_tfunc(𝕃, arg1, sym)
end
@nospecs function isdefined_tfunc(𝕃::AbstractLattice, arg1, sym)
    if arg1 isa MustAlias
        arg1 = widenmustalias(arg1)
    end
    arg1t = arg1 isa Const ? typeof(arg1.val) : isconstType(arg1) ? typeof(type_parameter(arg1)) : widenconst_split(arg1)
    a1 = unwrap_unionall(arg1t)
    if isa(a1, DataType) && !isabstracttype(a1)
        if a1 === Module
            hasintersect(widenconst(sym), Symbol) || return Bottom
            # isa(sym, Const) case intercepted in abstract interpretation
        elseif isa(sym, Const)
            val = sym.val
            if isa(val, Symbol)
                idx = fieldindex(a1, val, false)::Int
            elseif isa(val, Int)
                idx = val
            else
                return Bottom
            end
            if 1 ≤ idx ≤ datatype_min_ninitialized(a1)
                return Const(true)
            elseif a1.name === _NAMEDTUPLE_NAME
                if isconcretetype(a1)
                    return Const(false)
                else
                    ns = a1.parameters[1]
                    if isa(ns, Tuple)
                        return Const(1 ≤ idx ≤ length(ns))
                    end
                end
            elseif idx ≤ 0 || (!isvatuple(a1) && idx > fieldcount(a1))
                return Const(false)
            elseif isa(arg1, Const)
                if !ismutabletype(a1) || isconst(a1, idx)
                    return Const(isdefined(arg1.val, idx))
                end
            elseif isa(arg1, PartialStruct)
                if !isvarargtype(arg1.fields[end])
                    aundefᵢ = _getundefs(arg1)[idx]
                    if aundefᵢ isa Bool
                        return Const(!aundefᵢ)
                    end
                end
            elseif !isvatuple(a1)
                fieldT = fieldtype(a1, idx)
                if isa(fieldT, DataType) && isbitstype(fieldT)
                    return Const(true)
                end
            end
        # datatype_fieldcount is what `fieldcount` uses internally
        # and returns nothing (!==0) for non-definite field counts.
        elseif datatype_fieldcount(a1) === 0
            return Const(false)
        end
    elseif isa(a1, Union)
        # Results can only be `Const` or `Bool`
        return tmerge(𝕃,
                      isdefined_tfunc(𝕃, rewrap_unionall(a1.a, arg1t), sym),
                      isdefined_tfunc(𝕃, rewrap_unionall(a1.b, arg1t), sym))
    end
    return Bool
end

add_tfunc(isdefined, 2, 3, isdefined_tfunc, 1)

function sizeof_nothrow(@nospecialize(x))
    if isa(x, Const)
        if !isa(x.val, Type) || x.val === DataType
            return true
        end
    end
    xu = unwrap_unionall(x)
    if isa(xu, Union)
        return sizeof_nothrow(rewrap_unionall(xu.a, x)) &&
               sizeof_nothrow(rewrap_unionall(xu.b, x))
    end
    types = instanceof_tfunc(x).types
    if types === nothing
        # x must be an instance (not a Type), on which `sizeof` does not throw, or is unreachable
        return true
    end
    types.may_be_bottom && return false # `sizeof(Union{})` throws
    xw = widenconst(x)
    # a `Type{T}` value, also under a `UnionAll`, may be a `Union` or `UnionAll` rep that is
    # `==` to `T` but has no definite size (#61323)
    isType(unwrap_unionall(xw)) && !isconstType(xw) && return false
    t = types.upper
    x = unwrap_unionall(t)
    # instances are variable-sized, so the type itself has no definite size
    x === Core.CancellationTokenSource && return false
    x === Core.WaitEntryN && return false
    if types.all_concrete
        if isa(x, DataType) && x.layout != C_NULL
            # there's just a few concrete types with an opaque layout
            (datatype_nfields(x) == 0 && !datatype_pointerfree(x)) && return false
        end
        return true # these must always have a size of these
    end
    types.exact || return false # Could always be an abstract type at runtime, for example, which throws
    t === DataType && return true # DataType itself has a size
    if isa(t, Union)
        isinline = uniontype_layout(t)[1]
        return isinline # even any subset of this union would have a size
    end
    isa(x, DataType) || return false
    x.layout == C_NULL && return false
    (datatype_nfields(x) == 0 && !datatype_pointerfree(x)) && return false # is-layout-opaque
    return true
end

# Whether `Core.bitsizeof` is known not to throw on an argument of type `x`: it throws
# unless the argument is a primitive DataType or an instance of one.
function bitsizeof_nothrow(@nospecialize(x))
    if isa(x, Const)
        v = x.val
        isa(v, Type) || return isprimitivetype(typeof(v))
        return isa(v, DataType) && isprimitivetype(v)
    end
    xu = unwrap_unionall(x)
    if isa(xu, Union)
        return bitsizeof_nothrow(rewrap_unionall(xu.a, x)) &&
               bitsizeof_nothrow(rewrap_unionall(xu.b, x))
    end
    info = instanceof_tfunc(x)
    types = info.types
    xw = widenconst(x)
    # x must be an instance (not a Type), or is unreachable
    types === nothing && return isprimitivetype(xw)
    isType(xw) && !isconstType(xw) && return false
    # x must be a primitive type (it may not also be an instance, whose type is not known)
    T = known_exact_type(info)
    return isa(T, DataType) && isprimitivetype(T)
end

function _const_sizeof(@nospecialize(x))
    # Constant GenericMemory does not have constant size
    isa(x, GenericMemory) && return Int
    size = try
            Core.sizeof(x)
        catch ex
            # Might return
            # "argument is an abstract type; size is indeterminate" or
            # "type does not have a fixed size"
            isa(ex, ErrorException) || rethrow()
            return Int
        end
    return Const(size)
end
@nospecs function sizeof_tfunc(𝕃::AbstractLattice, x)
    x = widenmustalias(x)
    isa(x, Const) && return _const_sizeof(x.val)
    isa(x, Conditional) && return _const_sizeof(Bool)
    isconstType(x) && return _const_sizeof(type_parameter(x))
    xu = unwrap_unionall(x)
    if isa(xu, Union)
        return tmerge(sizeof_tfunc(𝕃, rewrap_unionall(xu.a, x)),
                      sizeof_tfunc(𝕃, rewrap_unionall(xu.b, x)))
    end
    # Core.sizeof operates on either a type or a value.
    # First check which case we're in.
    info = instanceof_tfunc(x)
    types = info.types
    if types !== nothing
        # The value corresponding to `x` at runtime could be a type, but if it could
        # also be another value, that value could have any size.
        info.may_be_nontype && return Int
        # Normalize the query to ask about that type.
        t = types.upper
        t === Bottom && return Bottom # `sizeof(Union{})` throws
        if types.exact && isa(t, Union)
            # any other value `==` to a closed `Union` is a `UnionAll` rep, which throws, but a
            # `Union` body of a `UnionAll` may be `==` to e.g. a `DataType`
            isinline = uniontype_layout(t)[1]
            return isinline ? Const(Int(Core.sizeof(t))) : Bottom
        end
        x = unwrap_unionall(t)
        isa(x, DataType) || return Int
        # a proper subtype of a kind may be a type object of another kind, e.g.
        # `Core.TypeEgal{Int} <: DataType`, whose size differs
        types.exact || !(x <: Type) || return Int
        (isconcretetype(x) || isprimitivetype(x)) && return _const_sizeof(x)
    else
        x = widenconst(x)
        x !== DataType && isconcretetype(x) && return _const_sizeof(x)
        isprimitivetype(x) && return _const_sizeof(x)
    end
    return Int
end
@nospecs function bitsizeof_tfunc(𝕃::AbstractLattice, x)
    x = widenmustalias(x)
    if isa(x, Const)
        bitsizeof_nothrow(x) || return Int
        return Const(Core.bitsizeof(x.val))
    end
    xu = unwrap_unionall(x)
    if isa(xu, Union)
        # each alternative may be a type or another value, whose bit sizes may differ
        return tmerge(bitsizeof_tfunc(𝕃, rewrap_unionall(xu.a, x)),
                      bitsizeof_tfunc(𝕃, rewrap_unionall(xu.b, x)))
    end
    info = instanceof_tfunc(x)
    types = info.types
    if types === nothing
        x = widenconst(x)
    else
        # the argument is the type `x` itself, or a type that throws,
        # unless it may also be another value, whose bit size is unknown
        x = known_exact_type(info)
        x === nothing && return Int
    end
    isa(x, DataType) && isprimitivetype(x) && return Const(Core.bitsizeof(x))
    return Int
end
# Width of a type that passes `isprimitivetype`, for the intrinsic exception checks.
# Unlike `Core.bitsizeof`, it accepts a `UnionAll` such as `Ptr{T} where T`: every
# instance has the width of the body (this assumes the width does not depend on a
# type parameter).
primitive_bitsizeof(@nospecialize(T)) = Core.bitsizeof(unwrap_unionall(T))
add_tfunc(Core.sizeof, 1, 1, sizeof_tfunc, 1)
add_tfunc(Core.bitsizeof, 1, 1, bitsizeof_tfunc, 1)
@nospecs function nfields_tfunc(𝕃::AbstractLattice, x)
    isa(x, Const) && return Const(nfields(x.val))
    isa(x, Conditional) && return Const(0)
    xt = widenconst(x)
    x = unwrap_unionall(xt)
    isconstType(x) && return Const(nfields(type_parameter(x)))
    if isa(x, DataType) && !isabstracttype(x)
        if x.name === _NAMEDTUPLE_NAME
            length(x.parameters) == 2 || return Int
            names = x.parameters[1]
            isa(names, Tuple{Vararg{Symbol}}) || return nfields_tfunc(𝕃, rewrap_unionall(x.parameters[2], xt))
            return Const(length(names))
        end
        n = datatype_fieldcount(x)
        return n === nothing ? Int : Const(n)
    end
    if isa(x, Union)
        na = nfields_tfunc(𝕃, unwraptv(x.a))
        na === Int && return Int
        return tmerge(𝕃, na, nfields_tfunc(𝕃, unwraptv(x.b)))
    end
    return Int
end
add_tfunc(nfields, 1, 1, nfields_tfunc, 1)
add_tfunc(Core._expr, 1, INT_INF, @nospecs((𝕃::AbstractLattice, args...)->Expr), 100)
add_tfunc(svec, 0, INT_INF, @nospecs((𝕃::AbstractLattice, args...)->SimpleVector), 20)

@nospecs function _svec_len_tfunc(::AbstractLattice, s)
    if isa(s, Const) && isa(s.val, SimpleVector)
        return Const(length(s.val))
    end
    return Int
end
add_tfunc(Core._svec_len, 1, 1, _svec_len_tfunc, 1)
@nospecs function _svec_len_nothrow(𝕃::AbstractLattice, s)
    ⊑ = partialorder(𝕃)
    return s ⊑ SimpleVector
end

@nospecs function _svec_ref_tfunc(::AbstractLattice, s, i)
    if isa(s, Const) && isa(i, Const)
        s, i = s.val, i.val
        if isa(s, SimpleVector) && isa(i, Int)
            return 1 ≤ i ≤ length(s) ? Const(s[i]) : Bottom
        end
    end
    return Any
end
add_tfunc(Core._svec_ref, 2, 2, _svec_ref_tfunc, 1)
@nospecs function typevar_tfunc(::AbstractLattice, n, lb_arg, ub_arg)
    ub_certain = lb_certain = true
    if isa(n, Const)
        nval = n.val
        isa(nval, Symbol) || return Union{}
        if isa(lb_arg, Const)
            lb = lb_arg.val
        else
            lb_arg = widenslotwrapper(lb_arg)
            if isTypeEgal(lb_arg)
                lb = type_parameter(lb_arg)
            elseif isTypeEq(lb_arg)
                lb = type_parameter(lb_arg)
                lb_certain = false
            else
                return TypeVar
            end
        end
        if isa(ub_arg, Const)
            ub = ub_arg.val
        else
            ub_arg = widenslotwrapper(ub_arg)
            if isTypeEgal(ub_arg)
                ub = type_parameter(ub_arg)
            elseif isTypeEq(ub_arg)
                ub = type_parameter(ub_arg)
                ub_certain = false
            else
                return TypeVar
            end
        end
        lb_valid = lb isa Type || lb isa TypeVar
        ub_valid = ub isa Type || ub isa TypeVar
        if lb_valid && ub_valid
            tv = TypeVar(nval, lb, ub)
            return PartialTypeVar(tv, lb_certain, ub_certain)
        end
        # A TypeApp bound (deferred in a typegroup definition) is accepted, but
        # not modeled further, as it cannot take part in subtyping
        if !lb_valid && !isa(lb, Core.TypeApp) && lb_certain
            return Union{}
        elseif !ub_valid && !isa(ub, Core.TypeApp) && ub_certain
            return Union{}
        end
    end
    return TypeVar
end
@nospecs function typebound_nothrow(𝕃::AbstractLattice, b)
    ⊑ = partialorder(𝕃)
    b = widenconst(b)
    (b ⊑ TypeVar) && return true
    (b ⊑ Core.TypeApp) && return true
    if isType(b) || b === typeof(Union{})
        return true
    end
    return false
end
@nospecs function typevar_nothrow(𝕃::AbstractLattice, n, lb, ub)
    ⊑ = partialorder(𝕃)
    n ⊑ Symbol || return false
    typebound_nothrow(𝕃, lb) || return false
    typebound_nothrow(𝕃, ub) || return false
    return true
end
add_tfunc(Core._typevar, 3, 3, typevar_tfunc, 100)

struct MemoryOrder x::Cint end
const MEMORY_ORDER_UNSPECIFIED = MemoryOrder(-2)
const MEMORY_ORDER_INVALID     = MemoryOrder(-1)
const MEMORY_ORDER_NOTATOMIC   = MemoryOrder(0)
const MEMORY_ORDER_UNORDERED   = MemoryOrder(1)
const MEMORY_ORDER_MONOTONIC   = MemoryOrder(2)
const MEMORY_ORDER_CONSUME     = MemoryOrder(3)
const MEMORY_ORDER_ACQUIRE     = MemoryOrder(4)
const MEMORY_ORDER_RELEASE     = MemoryOrder(5)
const MEMORY_ORDER_ACQ_REL     = MemoryOrder(6)
const MEMORY_ORDER_SEQ_CST     = MemoryOrder(7)

function get_atomic_order(order::Symbol, loading::Bool, storing::Bool)
    if order === :not_atomic
        return MEMORY_ORDER_NOTATOMIC
    elseif order === :unordered && (loading ⊻ storing)
        return MEMORY_ORDER_UNORDERED
    elseif order === :monotonic && (loading | storing)
        return MEMORY_ORDER_MONOTONIC
    elseif order === :acquire && loading
        return MEMORY_ORDER_ACQUIRE
    elseif order === :release && storing
        return MEMORY_ORDER_RELEASE
    elseif order === :acquire_release && (loading & storing)
        return MEMORY_ORDER_ACQ_REL
    elseif order === :sequentially_consistent
        return MEMORY_ORDER_SEQ_CST
    end
    return MEMORY_ORDER_INVALID
end

function pointer_eltype(@nospecialize(ptr))
    a = widenconst(ptr)
    if !has_free_typevars(a)
        unw = unwrap_unionall(a)
        if isa(unw, DataType) && unw.name === Ptr.body.name
            T = unw.parameters[1]
            valid_as_lattice(T, true) || return Bottom
            return rewrap_unionall(T, a)
        end
    end
    return Any
end

@nospecs function pointerarith_tfunc(𝕃::AbstractLattice, ptr, offset)
    return widenconst(ptr)
end
@nospecs function pointerref_tfunc(𝕃::AbstractLattice, a, i, align)
    return pointer_eltype(a)
end
@nospecs function pointerset_tfunc(𝕃::AbstractLattice, a, v, i, align)
    return a
end
@nospecs function atomic_fence_tfunc(𝕃::AbstractLattice, order, syncscope)
    return Nothing
end
@nospecs function atomic_pointerref_tfunc(𝕃::AbstractLattice, a, order)
    return pointer_eltype(a)
end
@nospecs function atomic_pointerset_tfunc(𝕃::AbstractLattice, a, v, order)
    return a
end
@nospecs function atomic_pointerswap_tfunc(𝕃::AbstractLattice, a, v, order)
    return pointer_eltype(a)
end
@nospecs function atomic_pointermodify_tfunc(𝕃::AbstractLattice, ptr, op, v, order)
    a = widenconst(ptr)
    if !has_free_typevars(a)
        unw = unwrap_unionall(a)
        if isa(unw, DataType) && unw.name === Ptr.body.name
            T = unw.parameters[1]
            # note: we could sometimes refine this to a PartialStruct if we analyzed `op(T, T)::T`
            valid_as_lattice(T, true) || return Bottom
            return rewrap_unionall(Pair{T, T}, a)
        end
    end
    return Pair
end
@nospecs function atomic_pointerreplace_tfunc(𝕃::AbstractLattice, ptr, x, v, success_order, failure_order)
    a = widenconst(ptr)
    if !has_free_typevars(a)
        unw = unwrap_unionall(a)
        if isa(unw, DataType) && unw.name === Ptr.body.name
            T = unw.parameters[1]
            valid_as_lattice(T) || return Bottom
            return rewrap_unionall(ccall(:jl_apply_cmpswap_type, Any, (Any,), T), a)
        end
    end
    return ccall(:jl_apply_cmpswap_type, Any, (Any,), T) where T
end
add_tfunc(add_ptr, 2, 2, pointerarith_tfunc, 1)
add_tfunc(sub_ptr, 2, 2, pointerarith_tfunc, 1)
add_tfunc(pointerref, 3, 3, pointerref_tfunc, 4)
add_tfunc(pointerset, 4, 4, pointerset_tfunc, 5)
add_tfunc(atomic_fence, 2, 2, atomic_fence_tfunc, 4)
add_tfunc(atomic_pointerref, 2, 2, atomic_pointerref_tfunc, 4)
add_tfunc(atomic_pointerset, 3, 3, atomic_pointerset_tfunc, 5)
add_tfunc(atomic_pointerswap, 3, 3, atomic_pointerswap_tfunc, 5)
add_tfunc(atomic_pointermodify, 4, 4, atomic_pointermodify_tfunc, 5)
add_tfunc(atomic_pointerreplace, 5, 5, atomic_pointerreplace_tfunc, 5)
add_tfunc(donotdelete, 0, INT_INF, @nospecs((𝕃::AbstractLattice, args...)->Nothing), 0)
@nospecs function compilerbarrier_tfunc(𝕃::AbstractLattice, setting, val)
    # strongest barrier if a precise information isn't available at compiler time
    # XXX we may want to have "compile-time" error instead for such case
    isa(setting, Const) || return Any
    setting = setting.val
    isa(setting, Symbol) || return Any
    if setting === :const
        return widenconst(val)
    elseif setting === :conditional
        return widenconditional(val)
    elseif setting === :type
        return Any
    elseif setting === :blackbox
        return widenconst(val)
    else
        return Bottom
    end
end
add_tfunc(compilerbarrier, 2, 2, compilerbarrier_tfunc, 5)
add_tfunc(Core.finalizer, 2, 4, @nospecs((𝕃::AbstractLattice, args...)->Nothing), 5)

@nospecs function compilerbarrier_nothrow(setting, val)
    return isa(setting, Const) && contains_is((:type, :const, :conditional, :blackbox), setting.val)
end

# more accurate typeof_tfunc for vararg tuples abstract only in length
function typeof_concrete_vararg(t::DataType)
    np = length(t.parameters)
    for i = 1:np
        p = t.parameters[i]
        if i == np && isvarargtype(p)
            if isdefined(p, :T) && isconcretetype(p.T)
                t = Type{Tuple{t.parameters[1:np-1]..., Vararg{p.T, N}}} where N
                if isdefined(p, :N)
                    return t{p.N}
                end
                return t
            end
        elseif !isconcretetype(p)
            break
        end
    end
    return nothing
end

@nospecs function typeof_tfunc(𝕃::AbstractLattice, t)
    isa(t, Const) && return Const(typeof(t.val))
    t = widenconst(t)
    if isconstType(t)
        return Const(typeof(type_parameter(t)))
    elseif isTypeEq(t)
        # the value is only `== tp`, so its `typeof` is not pinned down (#61323)
    elseif isa(t, DataType)
        if isconcretetype(t)
            return Const(t)
        elseif t === Any
            return DataType
        else
            if t.name === Tuple.name
                tt = typeof_concrete_vararg(t)
                tt === nothing || return tt
            end
            return Type{<:t}
        end
    elseif isa(t, Union)
        a = widenconst(_typeof_tfunc(𝕃, t.a))
        b = widenconst(_typeof_tfunc(𝕃, t.b))
        return Union{a, b}
    elseif isa(t, UnionAll)
        u = unwrap_unionall(t)
        if isa(u, DataType) && !isabstracttype(u)
            if u.name === Tuple.name
                uu = typeof_concrete_vararg(u)
                if uu !== nothing
                    return rewrap_unionall(uu, t)
                end
            else
                return rewrap_unionall(Type{u}, t)
            end
        end
        return rewrap_unionall(widenconst(typeof_tfunc(𝕃, u)), t)
    end
    return DataType # typeof(anything)::DataType
end
# helper function of `typeof_tfunc`, which accepts `TypeVar`
@nospecs function _typeof_tfunc(𝕃::AbstractLattice, t)
    if isa(t, TypeVar)
        return t.ub !== Any ? _typeof_tfunc(𝕃, t.ub) : DataType
    end
    return typeof_tfunc(𝕃, t)
end
add_tfunc(typeof, 1, 1, typeof_tfunc, 1)

@nospecs function has_free_typevars_tfunc(𝕃::AbstractLattice, t)
    isa(t, Const) && return Const(has_free_typevars(t.val))
    t = widenconst(t)
    if isType(t)
        p = type_parameter(t)
        # a free typevar in the lattice element stands for closed runtime values
        has_free_typevars(p) && return Bool
        return Const(has_free_typevars(p))
    elseif t === TypeVar
        return Const(true)
    elseif !hasintersect(t, Type) && !hasintersect(t, TypeVar) && !hasintersect(t, TypeofVararg)
        return Const(false)
    end
    return Bool
end
add_tfunc(has_free_typevars, 1, 1, has_free_typevars_tfunc, 1)

@nospecs function typeassert_tfunc(𝕃::AbstractLattice, v, t)
    # the normal result is an instance of the type object `t`; whether `t` may not be a type
    # matters only for `typeassert_nothrow`
    t = instance_upper_bound(instanceof_tfunc(t))
    t === Any && return v
    return tmeet(𝕃, v, t)
end
add_tfunc(typeassert, 2, 2, typeassert_tfunc, 4)

@nospecs function typeassert_nothrow(𝕃::AbstractLattice, v, t)
    ⊑ = partialorder(𝕃)
    # `t` must be a type object, and `v` must be within the instances of every possible one,
    # which are all the same when they are `==`
    info = instanceof_tfunc(t)
    known_exact_type(info) === nothing && return false
    return v ⊑ instance_upper_bound(info)
end

@nospecs function isa_tfunc(𝕃::AbstractLattice, v, tt)
    info = instanceof_tfunc(tt)
    types = info.types
    # `isa` throws if `tt` is not a type, so without a candidate there is no normal result
    types === nothing && return Union{}
    t = instance_upper_bound(info)
    if t === Bottom
        # no candidate has instances, e.g. the type `Union{}` or an uninhabited struct type
        return Const(false)
    end
    if !has_free_typevars(t)
        if ⊑(𝕃, v, t)
            # `==` candidates have the same instances; the non-type alternatives of `tt`
            # need not be considered here, since `isa` throws for them
            if types.exact && isnotbrokensubtype(v, t)
                return Const(true)
            end
        else
            if isa(v, Const) || isa(v, Conditional)
                # this and the `isdispatchelem` below test for knowledge of a
                # leaftype appearing on the LHS (ensuring the isa is precise)
                return Const(false)
            end
            v = widenconst(v)
            isdispatchelem(v) && return Const(false)
            if !hasintersect(v, t)
                # similar to `isnotbrokensubtype` check above, `typeintersect(v, t)`
                # can't be trusted for kind types so we do an extra check here
                if !iskindtype(v)
                    return Const(false)
                end
            end
        end
    end
    # TODO: handle non-leaftype(t) by testing against lower and upper bounds
    return Bool
end
add_tfunc(isa, 2, 2, isa_tfunc, 1)

@nospecs function isa_nothrow(𝕃::AbstractLattice, obj, typ)
    ⊑ = partialorder(𝕃)
    return typ ⊑ Type
end

@nospecs function subtype_tfunc(𝕃::AbstractLattice, a, b)
    # `<:` throws unless both arguments are types, so only their type candidates matter, and
    # these are compared as the types they represent rather than by their instances (`Type{1}`
    # has no instances, but `Type{1} <: Int` is `false`). Any result is correct when an argument
    # cannot be a type at all; such an argument is analyzed as if it were `Union{}` (but is not
    # used for the disjointness check below, which keeps the existing results for these inputs).
    atypes = instanceof_tfunc(a).types
    btypes = instanceof_tfunc(b).types
    a′, isexact_a, maybe_bottom_a = atypes === nothing ? (Bottom, true, true) :
        (atypes.upper, atypes.exact, atypes.may_be_bottom)
    b′, isexact_b = btypes === nothing ? (Bottom, true) : (btypes.upper, btypes.exact)
    if !has_free_typevars(a′) && !has_free_typevars(b′)
        if a′ <: b′
            if isexact_b || a′ === Bottom
                return Const(true)
            end
        elseif isexact_a || (btypes !== nothing && !hasintersect(a′, b′))
            # `a` may still be `Union{}`, which is a subtype of every `b`
            maybe_bottom_a || return Const(false)
        end
    end
    return Bool
end
add_tfunc(<:, 2, 2, subtype_tfunc, 10)

@nospecs function subtype_nothrow(𝕃::AbstractLattice, lty, rty)
    ⊑ = partialorder(𝕃)
    # `<:` only throws for an argument that is not a type: every type object is fine,
    # including those without instances such as `Union{}` and `Type{1}`
    return lty ⊑ Type && rty ⊑ Type
end

function try_compute_fieldidx(@nospecialize(typ), @nospecialize(field))
    typ = unwraptv(typ)
    typ isa Union || typ isa UnionAll || typ isa DataType || return nothing
    if isa(field, Symbol)
        field = fieldindex(typ, field, false)
        field == 0 && return nothing
    elseif isa(field, Int)
        # Numerical field name can only be of type `Int`
        max_fields = fieldcount_noerror(typ)
        max_fields === nothing && return nothing
        (1 <= field <= max_fields) || return nothing
    else
        return nothing
    end
    return field
end

function getfield_boundscheck(argtypes::Vector{Any})
    if length(argtypes) == 2
        isvarargtype(argtypes[2]) && return :unsafe
        return :on
    elseif length(argtypes) == 3
        boundscheck = argtypes[3]
        isvarargtype(boundscheck) && return :unsafe
        if widenconst(boundscheck) === Symbol
            return :on
        end
    elseif length(argtypes) == 4
        boundscheck = argtypes[4]
        isvarargtype(boundscheck) && return :unsafe
    else
        return :unsafe
    end
    boundscheck = widenconditional(boundscheck)
    if widenconst(boundscheck) === Bool
        if isa(boundscheck, Const)
            return boundscheck.val::Bool ? :on : :off
        end
        return :unknown # including a case when specified as `:boundscheck`
    end
    return :unsafe
end

function getfield_nothrow(𝕃::AbstractLattice, argtypes::Vector{Any}, boundscheck::Symbol=getfield_boundscheck(argtypes))
    boundscheck === :unsafe && return false
    ordering = Const(:not_atomic)
    if length(argtypes) == 3
        isvarargtype(argtypes[3]) && return false
        if widenconst(argtypes[3]) !== Bool
            ordering = argtypes[3]
        end
    elseif length(argtypes) == 4
        ordering = argtypes[3]
    elseif length(argtypes) ≠ 2
        return false
    end
    isa(ordering, Const) || return false
    ordering = ordering.val
    isa(ordering, Symbol) || return false
    if ordering !== :not_atomic # TODO: this is assuming not atomic
        return false
    end
    return getfield_nothrow(𝕃, argtypes[1], argtypes[2], !(boundscheck === :off))
end
@nospecs function getfield_nothrow(𝕃::AbstractLattice, s00, name, boundscheck::Bool)
    # If we don't have boundscheck off and don't know the field, don't even bother
    if boundscheck
        isa(name, Const) || return false
    end

    ⊑ = partialorder(𝕃)

    # If we have s00 being a const, we can potentially refine our type-based analysis above
    if isa(s00, Const) || isconstType(s00) || isa(s00, PartialStruct)
        if isa(s00, Const)
            sv = s00.val
            sty = typeof(sv)
            nflds = nfields(sv)
            ismod = sv isa Module
        elseif isa(s00, PartialStruct)
            sty = unwrap_unionall(s00.typ)
            nflds = fieldcount_noerror(sty)
            ismod = false
        else
            sv = type_parameter(s00)
            sty = typeof(sv)
            nflds = nfields(sv)
            ismod = sv isa Module
        end
        if isa(name, Const)
            nval = name.val
            if !isa(nval, Symbol)
                ismod && return false
                isa(nval, Int) || return false
            end
            return isdefined_tfunc(𝕃, s00, name) === Const(true)
        end

        # If bounds checking is disabled and all fields are assigned,
        # we may assume that we don't throw
        @assert !boundscheck
        ismod && return false
        name ⊑ Int || name ⊑ Symbol || return false
        sty.name.n_uninitialized == 0 && return true
        nflds === nothing && return false
        for i = (datatype_min_ninitialized(sty)+1):nflds
            isdefined_tfunc(𝕃, s00, Const(i)) === Const(true) || return false
        end
        return true
    end

    s0 = widenconst_split(s00)
    s = unwrap_unionall(s0)
    if isa(s, Union)
        return getfield_nothrow(𝕃, rewrap_unionall(s.a, s00), name, boundscheck) &&
               getfield_nothrow(𝕃, rewrap_unionall(s.b, s00), name, boundscheck)
    elseif isa(s, Core.TypeEgal) && isTypeDataType(type_parameter(s))
        s = s0 = DataType
    end
    if isa(s, DataType)
        # Can't say anything about abstract types
        isabstracttype(s) && return false
        # If all fields are always initialized, and bounds check is disabled,
        # we can assume we don't throw
        if !boundscheck && s.name.n_uninitialized == 0
            name ⊑ Int || name ⊑ Symbol || return false
            return true
        end
        # Else we need to know what the field is
        isa(name, Const) || return false
        field = try_compute_fieldidx(s, name.val)
        field === nothing && return false
        isfieldatomic(s, field) && return false # TODO: currently we're only testing for ordering === :not_atomic
        field <= datatype_min_ninitialized(s) && return true
        # `try_compute_fieldidx` already check for field index bound.
        !isvatuple(s) && isbitstype(fieldtype(s0, field)) && return true
    end

    return false
end

@nospecs function getfield_tfunc(𝕃::AbstractLattice, s00, name, boundscheck_or_order)
    if !isvarargtype(boundscheck_or_order)
        t = widenconst(boundscheck_or_order)
        hasintersect(t, Symbol) || hasintersect(t, Bool) || return Bottom
    end
    return getfield_tfunc(𝕃, s00, name)
end
@nospecs function getfield_tfunc(𝕃::AbstractLattice, s00, name, order, boundscheck)
    # the `Vararg` may be empty, and then `order` is the boundscheck flag
    isvarargtype(boundscheck) && return getfield_tfunc(𝕃, s00, name, order)
    hasintersect(widenconst(order), Symbol) || return Bottom
    hasintersect(widenconst(boundscheck), Bool) || return Bottom
    return getfield_tfunc(𝕃, s00, name)
end
@nospecs function getfield_tfunc(𝕃::AbstractLattice, s00, name)
    _getfield_tfunc(𝕃, s00, name, false)
end

function _getfield_fieldindex(s::DataType, name::Const)
    nv = name.val
    if isa(nv, Symbol)
        nv = fieldindex(s, nv, false)
    end
    if isa(nv, Int)
        return nv
    end
    return nothing
end

function _getfield_tfunc_const(@nospecialize(sv), name::Const)
    nv = _getfield_fieldindex(typeof(sv), name)
    nv === nothing && return Bottom
    # relocated pointers change between processes, so their value can't be folded
    is_relocatable_ptr_field(Const(sv), name) && return nothing
    # `types` and `super` are write-once: non-const (filled lazily), but once
    # a defined value is observed it can never change, so folding it is sound
    if isa(sv, DataType) && (nv == DATATYPE_TYPES_FIELDINDEX || nv == DATATYPE_SUPER_FIELDINDEX) && isdefined(sv, nv)
        return Const(getfield(sv, nv))
    end
    if !isa(sv, Module) && isconst(typeof(sv), nv)
        if isdefined(sv, nv)
            return Const(getfield(sv, nv))
        end
        return Bottom
    end
    return nothing
end

@nospecs function _getfield_tfunc(𝕃::InferenceLattice, s00, name, setfield::Bool)
    if isa(s00, LimitedAccuracy)
        # This will error, but it's better than duplicating the error here
        s00 = widenconst(s00)
    end
    return _getfield_tfunc(widenlattice(𝕃), s00, name, setfield)
end

@nospecs function _getfield_tfunc(𝕃::AnyConditionalsLattice, s00, name, setfield::Bool)
    if isa(s00, AnyConditional)
        return Bottom # Bool has no fields
    end
    return _getfield_tfunc(widenlattice(𝕃), s00, name, setfield)
end

@nospecs function _getfield_tfunc(𝕃::AnyMustAliasesLattice, s00, name, setfield::Bool)
    return _getfield_tfunc(widenlattice(𝕃), widenmustalias(s00), widenmustalias(name), setfield)
end

@nospecs function _getfield_tfunc(𝕃::PartialsLattice, s00, name, setfield::Bool)
    if isa(s00, PartialStruct)
        s = widenconst(s00)
        sty = unwrap_unionall(s)::DataType
        if isa(name, Const)
            nv = _getfield_fieldindex(sty, name)
            # `nv` is 0 both for a name that is not a field and for every name of a
            # `NamedTuple` whose names are not known, so only the type-level tfunc
            # below can tell whether such an access throws
            if isa(nv, Int) && 1 ≤ nv ≤ length(s00.fields)
                setfield && isconst(sty, nv) && return Bottom
                return unwrapva(s00.fields[nv])
            end
        end
        s00 = s
    elseif isa(s00, PartialTask)
        # N.B.: Do not use `PartialTask.fetch_type` to refine any field load here (e.g.
        # `:result`). Task fields are mutable, so `fetch_type` is not an invariant of the
        # current field contents; it is only sound as the *checked* side of the `typeassert`
        # in `fetch` (via `task_result_type_tfunc`). Refining the load itself would let the
        # optimizer prove that typeassert and delete it, turning a field mutation into
        # silent type confusion instead of a runtime `TypeError`.
        s00 = Task
    end
    return _getfield_tfunc(widenlattice(𝕃), s00, name, setfield)
end

@nospecs function _getfield_tfunc(𝕃::ConstsLattice, s00, name, setfield::Bool)
    if isa(s00, Const)
        sv = s00.val
        if isa(name, Const)
            nv = name.val
            if isa(sv, Module)
                setfield && return Bottom
                if isa(nv, Symbol)
                    # In ordinary inference, this case is intercepted early and
                    # re-routed to `getglobal`.
                    return Any
                end
                return Bottom
            end
            r = _getfield_tfunc_const(sv, name)
            r !== nothing && return r
        end
        s00 = widenconst(s00)
    end
    return _getfield_tfunc(widenlattice(𝕃), s00, name, setfield)
end

@nospecs function _getfield_tfunc(𝕃::JLTypeLattice, s00, name, setfield::Bool)
    s = unwrap_unionall(s00)
    if isa(s, Union)
        return tmerge(_getfield_tfunc(𝕃, rewrap_unionall(s.a, s00), name, setfield),
                      _getfield_tfunc(𝕃, rewrap_unionall(s.b, s00), name, setfield))
    end
    if isType(s)
        if isconstType(s)
            sv = type_parameter(s)
            if isa(name, Const)
                r = _getfield_tfunc_const(sv, name)
                r !== nothing && return r
            end
            s = typeof(sv)
        else
            sv = type_parameter(s)
            if isa(sv, DataType) && isa(name, Const) && name.val === :super &&
               # read without forcing: on a deferred instantiation whose slot
               # is still unset the modeled `getfield` throws, so no precision
               # is lost by falling through (see issue #61347)
               isdefined(sv, :super) &&
               (svsuper = getfield(sv, :super); !has_free_typevars(svsuper))
                # only `DataType` reps reach `.super` without throwing, and the
                # `.super`s of `==`-equal `DataType`s are `==`-equal (if not egal)
                return Type{svsuper}
            end
            if isTypeDataType(sv) && isa(name, Const)
                nv = _getfield_fieldindex(DataType, name)
                # neither a `Symbol` nor an `Int`, so the access throws for any rep
                nv === nothing && return Bottom
                if nv == DATATYPE_NAME_FIELDINDEX
                    # N.B. This only works for fields that do not depend on type
                    # parameters (which we do not know here).
                    rt = Const(sv.name)
                else
                    rt = _getfield_tfunc(𝕃, DataType, name, setfield)
                end
                # the value may also be a `UnionAll` or `Union` rep that is `==` to `sv`
                # (#61323), which reaches the fields of its own type instead
                rt = tmerge(rt, _getfield_tfunc(𝕃, UnionAll, name, setfield))
                return tmerge(rt, _getfield_tfunc(𝕃, Union, name, setfield))
            end
        end
    end
    isa(s, DataType) || return Any
    isabstracttype(s) && return Any
    if s <: Tuple && !hasintersect(widenconst(name), Int)
        return Bottom
    end
    if s <: Module
        setfield && return Bottom
        hasintersect(widenconst(name), Symbol) || return Bottom
        return Any
    end
    if s.name === _NAMEDTUPLE_NAME && !isconcretetype(s)
        if isa(name, Const) && isa(name.val, Symbol)
            if isa(s.parameters[1], Tuple)
                name = Const(Int(ccall(:jl_field_index, Cint, (Any, Any, Cint), s, name.val, false)+1))
            else
                name = Int
            end
        elseif Symbol ⊑ name
            name = Int
        end
        _ts = unwraptv(s.parameters[2])
        _ts = rewrap_unionall(_ts, s00)
        if !(_ts <: Tuple)
            return Any
        end
        return _getfield_tfunc(𝕃, _ts, name, setfield)
    end
    ftypes = datatype_fieldtypes(s)
    nf = length(ftypes)
    # If no value has this type, then this statement should be unreachable.
    # Bail quickly now.
    if !has_concrete_subtype(s) || nf == 0
        return Bottom
    end
    if isa(name, Conditional)
        return Bottom # can't index fields with Bool
    end
    if !isa(name, Const)
        name = widenconst(name)
        if !(Int <: name || Symbol <: name)
            return Bottom
        end
        if nf == 1
            fld = 1
        else
            # union together types of all fields
            t = Bottom
            for i in 1:nf
                _ft = unwrapva(ftypes[i])
                valid_as_lattice(_ft, true) || continue
                setfield && isconst(s, i) && continue
                t = tmerge(t, rewrap_unionall(_ft, s00))
                t === Any && break
            end
            return t
        end
    else
        fld = _getfield_fieldindex(s, name)
        fld === nothing && return Bottom
    end
    if s <: Tuple && fld >= nf && isvarargtype(ftypes[nf])
        R = unwrapva(ftypes[nf])
    else
        if fld < 1 || fld > nf
            return Bottom
        elseif setfield && isconst(s, fld)
            return Bottom
        end
        R = ftypes[fld]
        valid_as_lattice(R, true) || return Bottom
        if isempty(s.parameters)
            return R
        end
    end
    return rewrap_unionall(R, s00)
end

@nospecs function setfield!_tfunc(𝕃::AbstractLattice, o, f, v, order)
    if !isvarargtype(order)
        hasintersect(widenconst(order), Symbol) || return Bottom
    end
    return setfield!_tfunc(𝕃, o, f, v)
end
@nospecs function setfield!_tfunc(𝕃::AbstractLattice, o, f, v)
    mutability_errorcheck(o) || return Bottom
    ft = _getfield_tfunc(𝕃, o, f, true)
    ft === Bottom && return Bottom
    hasintersect(widenconst(v), widenconst(ft)) || return Bottom
    return v
end
mutability_errorcheck(@nospecialize obj) = _mutability_errorcheck(widenconst(obj))
function _mutability_errorcheck(@nospecialize objt0)
    objt = unwrap_unionall(objt0)
    if isa(objt, Union)
        return _mutability_errorcheck(rewrap_unionall(objt.a, objt0)) ||
               _mutability_errorcheck(rewrap_unionall(objt.b, objt0))
    elseif isa(objt, DataType)
        # Can't say anything about abstract types
        isabstracttype(objt) && return true
        return ismutabletype(objt)
    end
    return true
end

@nospecs function setfield!_nothrow(𝕃::AbstractLattice, s00, name, v, order)
    order === Const(:not_atomic) || return false # currently setfield!_nothrow is assuming not atomic
    return setfield!_nothrow(𝕃, s00, name, v)
end
@nospecs function setfield!_nothrow(𝕃::AbstractLattice, s00, name, v)
    s0 = widenconst_split(s00)
    s = unwrap_unionall(s0)
    if isa(s, Union)
        return setfield!_nothrow(𝕃, rewrap_unionall(s.a, s00), name, v) &&
               setfield!_nothrow(𝕃, rewrap_unionall(s.b, s00), name, v)
    elseif isa(s, DataType)
        # Can't say anything about abstract types
        isabstracttype(s) && return false
        ismutabletype(s) || return false
        isa(name, Const) || return false
        field = try_compute_fieldidx(s, name.val)
        field === nothing && return false
        # `try_compute_fieldidx` already check for field index bound.
        isconst(s, field) && return false
        isfieldatomic(s, field) && return false # TODO: currently we're only testing for ordering === :not_atomic
        v_expected = fieldtype(s0, field)
        ⊑ = partialorder(𝕃)
        return v ⊑ v_expected
    end
    return false
end

@nospecs function swapfield!_tfunc(𝕃::AbstractLattice, o, f, v, order=Symbol)
    setfield!_tfunc(𝕃, o, f, v) === Bottom && return Bottom
    return getfield_tfunc(𝕃, o, f)
end
@nospecs function modifyfield!_tfunc(𝕃::AbstractLattice, o, f, op, v, order=Symbol)
    # the stored value is `op(o.f, v)`, so check only that `o.f` is writable at all
    setfield!_tfunc(𝕃, o, f, Any) === Bottom && return Bottom
    o′ = widenconst(o)
    exact = isconcretetype(o′)
    egal = isa(o, Const) || exact
    T = _fieldtype_tfunc(𝕃, o′, f, exact, egal)
    T === Bottom && return Bottom
    PT = Const(Pair)
    return instance_upper_bound(instanceof_tfunc(apply_type_tfunc(𝕃, Any[PT, T, T])))
end
@nospecs function replacefield!_tfunc(𝕃::AbstractLattice, o, f, x, v, success_order=Symbol, failure_order=Symbol)
    # `replacefield!` type-checks the replacement `v` before the comparison, so a
    # non-writable field or a `v` that cannot be stored always throws (even when the
    # comparison would have failed)
    setfield!_tfunc(𝕃, o, f, v) === Bottom && return Bottom
    o′ = widenconst(o)
    exact = isconcretetype(o′)
    egal = isa(o, Const) || exact
    T = _fieldtype_tfunc(𝕃, o′, f, exact, egal)
    T === Bottom && return Bottom
    PT = Const(ccall(:jl_apply_cmpswap_type, Any, (Any,), T) where T)
    return instance_upper_bound(instanceof_tfunc(apply_type_tfunc(𝕃, Any[PT, T])))
end
@nospecs function setfieldonce!_tfunc(𝕃::AbstractLattice, o, f, v, success_order=Symbol, failure_order=Symbol)
    setfield!_tfunc(𝕃, o, f, v) === Bottom && return Bottom
    isdefined_tfunc(𝕃, o, f) === Const(true) && return Const(false)
    return Bool
end

@nospecs function abstract_modifyop!(interp::AbstractInterpreter, ff, argtypes::Vector{Any}, si::StmtInfo, vtypes::Union{VarTable,Nothing}, sv::AbsIntState)
    if ff === modifyfield!
        minargs = 5
        maxargs = 6
        op_argi = 4
        v_argi = 5
    elseif ff === Core.modifyglobal!
        minargs = 5
        maxargs = 6
        op_argi = 4
        v_argi = 5
    elseif ff === Core.modifyglobal_partition
        minargs = 4
        maxargs = 5
        op_argi = 3
        v_argi = 4
    elseif ff === Core.memoryrefmodify!
        minargs = 6
        maxargs = 6
        op_argi = 3
        v_argi = 4
    elseif ff === atomic_pointermodify
        minargs = 5
        maxargs = 5
        op_argi = 3
        v_argi = 4
    else
        @assert false "unreachable"
    end

    nargs = length(argtypes)
    if !isempty(argtypes) && isvarargtype(argtypes[nargs])
        nargs - 1 <= maxargs || return Future(CallMeta(Bottom, Any, EFFECTS_THROWS, NoCallInfo()))
        nargs + 1 >= op_argi || return Future(CallMeta(Any, Any, Effects(), NoCallInfo()))
    else
        minargs <= nargs <= maxargs || return Future(CallMeta(Bottom, Any, EFFECTS_THROWS, NoCallInfo()))
    end
    𝕃ᵢ = typeinf_lattice(interp)
    if ff === modifyfield!
        o = unwrapva(argtypes[2])
        f = unwrapva(argtypes[3])
        RT = modifyfield!_tfunc(𝕃ᵢ, o, f, Any, Any, Symbol)
        TF = getfield_tfunc(𝕃ᵢ, o, f)
    elseif ff === Core.modifyglobal!
        o = unwrapva(argtypes[2])
        f = unwrapva(argtypes[3])
        GT = abstract_eval_get_binding_type(interp, sv, o, f).rt
        RT = isa(GT, Const) ? Pair{GT.val, GT.val} : Pair
        TF = isa(GT, Const) ? GT.val : Any
    elseif ff === Core.modifyglobal_partition
        GT = nothing
        p = unwrapva(argtypes[2])
        if isa(p, Const) && isa(p.val, Core.BindingPartition)
            p = p.val::Core.BindingPartition
            kind = binding_kind(p)
            if kind === PARTITION_KIND_GLOBAL
                restriction = partition_restriction(p)
                isa(restriction, Type) && (GT = restriction)
            elseif kind === PARTITION_KIND_DECLARED
                GT = Any
            end
        end
        RT = GT === nothing ? Pair : Pair{GT, GT}
        TF = GT === nothing ? Any : GT
    elseif ff === Core.memoryrefmodify!
        o = unwrapva(argtypes[2])
        RT = memoryrefmodify!_tfunc(𝕃ᵢ, o, Any, Any, Symbol, Bool)
        TF = memoryrefget_tfunc(𝕃ᵢ, o, Symbol, Bool)
    elseif ff === atomic_pointermodify
        o = unwrapva(argtypes[2])
        RT = atomic_pointermodify_tfunc(𝕃ᵢ, o, Any, Any, Symbol)
        TF = atomic_pointerref_tfunc(𝕃ᵢ, o, Symbol)
    else
        @assert false "unreachable"
    end
    if nargs >= v_argi && RT !== Bottom
        # we may be able to refine this to a PartialStruct by analyzing `op(o.f, v)::T`
        # as well as compute the info for the method matches
        op = unwrapva(argtypes[op_argi])
        v = unwrapva(argtypes[v_argi])
        callinfo = abstract_call(interp, ArgInfo(nothing, Any[op, TF, v]), StmtInfo(true, si.saw_latestworld), vtypes, sv, #=max_methods=#1)
        # `TF` and `RT` are not statically typed, so capture them in explicit boxes
        # to make the type of the closure statically known
        TF_box = Core.Box(TF)
        RT_box = Core.Box(RT)
        return Future{CallMeta}(callinfo, interp, sv) do callinfo, interp, _
            local TF = TF_box.contents
            local RT = RT_box.contents
            TF2 = tmeet(ipo_lattice(interp), callinfo.rt, widenconst(TF))
            if TF2 === Bottom
                RT = Bottom
            elseif isconcretetype(RT) && has_nontrivial_extended_info(𝕃ᵢ, TF2) # isconcrete condition required to form a PartialStruct
                RT = PartialStruct(fallback_lattice, RT, Union{Nothing,Bool}[false,false], Any[TF, TF2])
            end
            info = ModifyOpInfo(callinfo.info)
            return CallMeta(RT, Any, Effects(), info)
        end
    end
    return Future(CallMeta(RT, Any, Effects(), NoCallInfo()))
end

# we could use tuple_tfunc instead of widenconst, but `o` is mutable, so that is unlikely to be beneficial

add_tfunc(getfield, 2, 4, getfield_tfunc, 1)
add_tfunc(setfield!, 3, 4, setfield!_tfunc, 3)
add_tfunc(swapfield!, 3, 4, swapfield!_tfunc, 3)
add_tfunc(modifyfield!, 4, 5, modifyfield!_tfunc, 3)
add_tfunc(replacefield!, 4, 6, replacefield!_tfunc, 3)
add_tfunc(setfieldonce!, 3, 5, setfieldonce!_tfunc, 3)

function fieldtype_egal_lattice(@nospecialize(s0))
    s = widenconst(s0)
    if isa(s, Union)
        return fieldtype_egal_lattice(s.a) && fieldtype_egal_lattice(s.b)
    end
    return isa(s, Core.TypeEgal)
end

@nospecs function fieldtype_nothrow(𝕃::AbstractLattice, s0, name)
    s0 === Bottom && return true # unreachable
    ⊑ = partialorder(𝕃)
    if s0 === Any || s0 === Type || DataType ⊑ s0 || UnionAll ⊑ s0
        # We have no idea
        return false
    end

    if !isa(name, Const) || (!isa(name.val, Symbol) && !isa(name.val, Int))
        # Due to bounds checking, we can't say anything unless we know what
        # the name is.
        return false
    end

    su = unwrap_unionall(s0)
    if isa(su, Union)
        return fieldtype_nothrow(𝕃, rewrap_unionall(su.a, s0), name) &&
               fieldtype_nothrow(𝕃, rewrap_unionall(su.b, s0), name)
    end

    info = instanceof_tfunc(s0)
    types = info.types
    # `fieldtype` throws unless its argument is a type object other than `Union{}`
    (types === nothing || info.may_be_nontype || types.may_be_bottom) && return false
    egal = isa(s0, Const) || fieldtype_egal_lattice(s0)
    return _fieldtype_nothrow(types.upper, types.exact, egal, name)
end

# whether `fieldtype` of the member `m` of a union type can fail only by contributing `Union{}`
# (when it lacks the field), rather than by throwing a `TypeError` (see `get_fieldtype`)
function _fieldtype_fails_softly(@nospecialize m)
    isTypeEq(m) && return true
    u = unwrap_unionall(m)
    isa(u, Union) && return _fieldtype_fails_softly(u.a) && _fieldtype_fails_softly(u.b)
    return isa(u, DataType) || isTypeEgal(u)
end

# whether the type of the field `name` of the member `m` of a union type, for which
# `_fieldtype_nothrow` holds, may be `Union{}`
function _fieldtype_may_be_bottom(@nospecialize(m), name::Const)
    isTypeEq(m) && return true
    u = unwrap_unionall(m)
    if isa(u, Union)
        return _fieldtype_may_be_bottom(rewrap_unionall(u.a, m), name) &&
               _fieldtype_may_be_bottom(rewrap_unionall(u.b, m), name)
    end
    isTypeEgal(u) && return _fieldtype_may_be_bottom(typeof(type_parameter(u)), name)
    isa(u, DataType) || return true
    fld = name.val
    isa(fld, Symbol) && (fld = fieldindex(u, fld, false))
    isa(fld, Int) || return true
    ftypes = datatype_fieldtypes(u)
    (1 <= fld && (fld <= length(ftypes) || isvatuple(u))) || return true
    ft = rewrap_unionall(unwrapva(ftypes[min(fld, length(ftypes))]), m)
    return has_free_typevars(ft) || ft == Bottom
end

function _fieldtype_nothrow(@nospecialize(s), exact::Bool, egal::Bool, name::Const)
    u = unwrap_unionall(s)
    if isa(u, Union)
        a = _fieldtype_nothrow(u.a, exact, egal, name)
        b = _fieldtype_nothrow(u.b, exact, egal, name)
        exact || return a && b
        # `fieldtype` of a union type is the union of the field types of its members, where a
        # member that lacks the field contributes `Union{}`, but it throws if that union is
        # `Union{}`: a member whose field type may be `Union{}` (e.g. of an uninhabited struct
        # type) does not prevent that. A member that is not a `DataType` throws in any case.
        return (a && b) ||
            (a && !_fieldtype_may_be_bottom(u.a, name) && _fieldtype_fails_softly(u.b)) ||
            (b && !_fieldtype_may_be_bottom(u.b, name) && _fieldtype_fails_softly(u.a))
    end
    egal || return false
    u isa DataType || return false
    isabstracttype(u) && return false
    if u.name === _NAMEDTUPLE_NAME && !isconcretetype(u)
        # TODO: better approximate inference
        return false
    end
    fld = name.val
    if isa(fld, Symbol)
        fld = fieldindex(u, fld, false)
    end
    isa(fld, Int) || return false
    ftypes = datatype_fieldtypes(u)
    nf = length(ftypes)
    fld >= 1 || return false
    if u.name === Tuple.name && nf > 0 && isvarargtype(ftypes[nf])
        if !exact && fld >= nf
            # If we don't know the exact type, the length of the tuple will be determined
            # at runtime and we can't say anything.
            return false
        end
    elseif fld > nf
        return false
    end
    return true
end

@nospecs function fieldtype_tfunc(𝕃::AbstractLattice, s0, name, boundscheck)
    return fieldtype_tfunc(𝕃, s0, name)
end
@nospecs function fieldtype_tfunc(𝕃::AbstractLattice, s0, name)
    s0 = widenmustalias(s0)
    if s0 === Bottom
        return Bottom
    end
    if s0 === Any || s0 === Type || DataType ⊑ s0 || UnionAll ⊑ s0
        # For a generic DataType, one of the fields could still be a TypeVar
        # which is not a Type. Tuple{...} can also contain Symbols etc.
        return Any
    end
    # fieldtype only accepts Types
    if isa(s0, Const) && !(isa(s0.val, DataType) || isa(s0.val, UnionAll) || isa(s0.val, Union) || isa(s0.val, Core.TypeEgal))
        return Bottom
    end
    if (s0 isa Type && s0 == Type{Union{}}) || isa(s0, Conditional)
        return Bottom
    end

    su = unwrap_unionall(s0)
    if isa(su, Union)
        return tmerge(fieldtype_tfunc(𝕃, rewrap_unionall(su.a, s0), name),
                      fieldtype_tfunc(𝕃, rewrap_unionall(su.b, s0), name))
    end

    types = instanceof_tfunc(s0).types
    # `fieldtype` throws unless its argument is a type object other than `Union{}`,
    # so neither a value that is not a type nor `Union{}` contributes to the result
    types === nothing && return Bottom
    s = types.upper
    s === Bottom && return Bottom
    # `exact` from a `Type{X}` element still admits `==`-equal but non-egal reps
    # of `X`, whose `fieldtype` results are only `==`-equal to the stored type;
    # the `Const` folds below additionally require an egality-certain argument
    # value (#61323)
    egal = isa(s0, Const) || isa(widenconst(s0), Core.TypeEgal)
    return _fieldtype_tfunc(𝕃, s, name, types.exact, egal)
end

# `egal` must be true only if `s` is the type of a runtime value (a canonical
# tag, whose stored field types are interned) or the egality-certain value of a
# `fieldtype` argument; a merely `==`-certain `fieldtype` argument yields field
# types that are `==` but not necessarily `===` the stored ones (#61323).
@nospecs function _fieldtype_tfunc(𝕃::AbstractLattice, s, name, exact::Bool, egal::Bool)
    exact = exact && !has_free_typevars(s)
    u = unwrap_unionall(s)
    if isa(u, Union)
        ta0 = _fieldtype_tfunc(𝕃, rewrap_unionall(u.a, s), name, exact, egal)
        tb0 = _fieldtype_tfunc(𝕃, rewrap_unionall(u.b, s), name, exact, egal)
        # At runtime, `fieldtype` of a union is the `Union` of the field types of its
        # members (a member whose lookup fails contributes `Union{}`), which throws if one
        # of them is not a type; if `s` is not exact, it may also be the field type of a
        # single member. With an unknown `name`, the members may contribute different
        # fields, whose `Union` need not be within the wider of `ta0` and `tb0`; and if
        # `s` is a `UnionAll`, the `Union` is rewrapped in all of its type variables at
        # once, so it need not be egal to an egality-pinned field type of either member.
        if ta0 === Bottom || tb0 === Bottom || (isa(name, Const) && !(egal && isa(s, UnionAll)))
            ta0 ⊑ tb0 && return tb0
            tb0 ⊑ ta0 && return ta0
        end
        a, b = instanceof_tfunc(ta0), instanceof_tfunc(tb0)
        ta, tb = a.types, b.types
        if exact
            # a member without a type-valued field contributes `Union{}` or throws
            ta === nothing && return tb0
            tb === nothing && return ta0
            if ta.exact && tb.exact && isa(name, Const)
                U = Union{ta.upper, tb.upper}
                # `Const` only if both field types are pinned by egality (see `fieldtype_tfunc`)
                # and `s` has no type variables to rewrap their `Union` in (see above)
                if egal && !isa(s, UnionAll) && is_const_argtype(ta0) && is_const_argtype(tb0)
                    return Const(U)
                end
                return Type{U}
            end
        elseif ta === nothing || tb === nothing || a.may_be_nontype || b.may_be_nontype
            # the field value of a single member need not be a type
            return Any
        end
        return Type{<:Union{ta.upper, tb.upper}}
    end
    # the sole instance of `TypeEgal{T}` is `T`, a value whose type is a canonical tag
    isTypeEgal(u) && return _fieldtype_tfunc(𝕃, typeof(type_parameter(u)), name, true, true)
    if isType(u)
        # a `Type{X}` type object has no fields, but a proper subtype of it may be a type
        # object that has the fields of a kind, e.g. `DataType <: Type`, or `Core.TypeEgal{X}`,
        # whose fields are those of `typeof(X)`
        exact && return Bottom
        return _fieldtype_tfunc(𝕃, Union{DataType, UnionAll, Union, Core.TypeofBottom, TypeEq, Core.TypeEgal},
            name, false, false)
    end
    u isa DataType || return Any
    if isabstracttype(u)
        # Abstract types have no fields
        exact && return Bottom
        return Any
    end
    if u.name === _NAMEDTUPLE_NAME && !isconcretetype(u)
        # TODO: better approximate inference
        return Union{Type, TypeVar}
    end
    ftypes = datatype_fieldtypes(u)
    if isempty(ftypes)
        return Bottom
    end

    if !isa(name, Const)
        name = widenconst(name)
        if !(Int <: name || Symbol <: name)
            return Bottom
        end
        t = Bottom
        for i in 1:length(ftypes)
            fti = ftypes[i]
            ft1 = unwrapva(fti)
            if !(isa(ft1, Type) || isa(ft1, TypeVar))
                if !isvarargtype(fti) && u.name === Tuple.name
                    # A genuine tuple field may be a value parameter (e.g.
                    # `Tuple{1:2}`); `fieldtype` returns that value rather than
                    # throwing. Type identity compares non-type parameters by
                    # egality, so the stored value is `===` the parameter even
                    # when the argument type is only `==`-certain (#61323) -- the
                    # `==`-vs-`===` ambiguity is specific to type-valued fields.
                    t = tmerge(t, Const(ft1))
                    t === Any && break
                    continue
                end
                # Malformed Vararg types like `NTuple{<:Any, 3}` have non-Type
                # components (e.g., `3`); `fieldtype` would throw at runtime.
                continue
            end
            exactft1 = exact || (!has_free_typevars(ft1) && u.name !== Tuple.name)
            ft1 = rewrap_unionall(ft1, s)
            if exactft1
                # `fieldtype` returns exactly (`===`) the stored type, but only
                # an egality-certain argument pins which stored rep is returned
                ft1 = egal ? Const(ft1) : Type{ft1}
            elseif ft1 isa Type || ft1 isa TypeVar
                if ft1 === Any && u.name === Tuple.name
                    # Tuple{:x} is possible in this case
                    ft1 = Any
                else
                    ft1 = Type{ft} where ft<:ft1
                end
            else
                ft1 = Const(ft1)
            end
            t = tmerge(t, ft1)
            t === Any && break
        end
        return t
    end

    fld = name.val
    if isa(fld, Symbol)
        fld = fieldindex(u, fld, false)
    end
    if !isa(fld, Int)
        return Bottom
    end
    nf = length(ftypes)
    if u.name === Tuple.name && fld >= nf && isvarargtype(ftypes[nf])
        ft = unwrapva(ftypes[nf])
    elseif fld < 1 || fld > nf
        return Bottom
    else
        ft = ftypes[fld]
        if !(isa(ft, Type) || isa(ft, TypeVar)) && u.name === Tuple.name
            # a value parameter in a genuine tuple field (see the loop above):
            # non-type parameters are compared by egality, so this is `Const`
            # even for an `==`-only argument
            return Const(ft)
        end
    end
    if !(isa(ft, Type) || isa(ft, TypeVar))
        return Bottom # see non-`Const` case above
    end

    exactft = exact || (!has_free_typevars(ft) && u.name !== Tuple.name)
    ft = rewrap_unionall(ft, s)
    if exactft
        # only an egality-certain argument pins the stored rep (see above)
        return egal ? Const(ft) : Type{ft}
    end
    if u.name === Tuple.name && ft === Any
        # Tuple{:x} is possible
        return Any
    end
    return Type{<:ft}
end
add_tfunc(fieldtype, 2, 3, fieldtype_tfunc, 0)

# Like `valid_tparam`, but in the type domain.
valid_tparam_type(T::DataType) = valid_typeof_tparam(T)
valid_tparam_type(T::TypeEq) = true
valid_tparam_type(T::Core.TypeEgal) = true
valid_tparam_type(U::Union) = valid_tparam_type(U.a) && valid_tparam_type(U.b)
valid_tparam_type(U::UnionAll) = valid_tparam_type(unwrap_unionall(U))
valid_tparam_type(T::TypeVar) = valid_tparam_type(T.ub)

# whether every value of type `t` is known to be a type object `isa Type{T}` for some `T` other
# than the literal `Union{}`, i.e. `t` is a `Type{T}` or `Core.TypeEgal{T}`, or a `Union` or
# `UnionAll` of them
function is_type_keyed(@nospecialize t)
    t = unwrap_unionall(t)
    isa(t, Union) && return is_type_keyed(t.a) && is_type_keyed(t.b)
    return isType(t) && !(isTypeEq(t) && type_parameter(t) === Union{})
end

function typeeq_apply_type_nothrow(𝕃::AbstractLattice, argtypes::Vector{Any})
    length(argtypes) == 2 || return false
    ai = widenslotwrapper(widenconditional(argtypes[2]))
    # a bare `TypeEgal{T}` element pins the argument value like `Const(T)` does
    ai = maybe_singleton_const(ai)
    if isa(ai, Const)
        v = ai.val
        return isa(v, Type) || isa(v, TypeVar) || valid_tparam(v)
    end
    isTypeEq(ai) && return true
    isa(ai, PartialTypeVar) && return true
    ai = widenconst(ai)
    return (⊑(𝕃, ai, AnyType) || ⊑(𝕃, ai, TypeVar) ||
            (isa(ai, Type) && valid_tparam_type(ai)))
end

function typeeq_apply_type_tfunc(𝕃::AbstractLattice, argtypes::Vector{Any})
    length(argtypes) == 2 || return Bottom
    ai = widenslotwrapper(argtypes[2])
    # a bare `TypeEgal{T}` element pins the argument value like `Const(T)` does
    ai = maybe_singleton_const(ai)
    if isa(ai, Const)
        v = ai.val
        (isa(v, Type) || isa(v, TypeVar) || valid_tparam(v)) || return Bottom
        return Const(apply_type(TypeEq, v))
    end
    if isTypeEq(ai)
        # the argument is only `== X`, so the result is only `== Type{X}` (#61323)
        return Type{ai}
    end
    if isa(ai, PartialTypeVar)
        (ai.lb_certain && ai.ub_certain) || return TypeEq
        return Type{TypeEq{ai.tv}}
    end
    ai = widenconst(ai)
    if ⊑(𝕃, ai, AnyType) || ⊑(𝕃, ai, TypeVar) || (isa(ai, Type) && valid_tparam_type(ai))
        return TypeEq
    end
    if isa(ai, Type) && isconcretetype(ai)
        return Bottom
    end
    return TypeEq
end

# like `TypeEq`, but only closed type values are valid parameters
function typeegal_apply_type_nothrow(𝕃::AbstractLattice, argtypes::Vector{Any})
    length(argtypes) == 2 || return false
    ai = widenslotwrapper(widenconditional(argtypes[2]))
    if isa(ai, Const)
        v = ai.val
        return isa(v, Type) && !has_free_typevars(v)
    end
    # for a non-constant parameter we cannot rule out non-types or free typevars
    return false
end

function typeegal_apply_type_tfunc(𝕃::AbstractLattice, argtypes::Vector{Any})
    length(argtypes) == 2 || return Bottom
    ai = widenslotwrapper(argtypes[2])
    if isa(ai, Const)
        v = ai.val
        (isa(v, Type) && !has_free_typevars(v)) || return Bottom
        return Const(Core.apply_type(Core.TypeEgal, v))
    end
    return Core.TypeEgal
end

function apply_type_nothrow(𝕃::AbstractLattice, argtypes::Vector{Any}, @nospecialize(rt))
    rt === Type && return false
    length(argtypes) >= 1 || return false
    headtypetype = argtypes[1]
    if isa(headtypetype, Const)
        headtype = headtypetype.val
    elseif isconstType(headtypetype)
        headtype = type_parameter(headtypetype)
    else
        return false
    end
    # We know the apply_type is well formed. Otherwise our rt would have been
    # Bottom (or Type).
    (headtype === Union) && return true
    headtype === TypeEq && return typeeq_apply_type_nothrow(𝕃, argtypes)
    headtype === Core.TypeEgal && return typeegal_apply_type_nothrow(𝕃, argtypes)
    isa(rt, Const) && return true
    u = headtype
    # TODO: implement optimization for isvarargtype(u) and istuple occurrences (which are valid but are not UnionAll)
    for i = 2:length(argtypes)
        isa(u, UnionAll) || return false
        ai = widenconditional(argtypes[i])
        if ⊑(𝕃, ai, TypeVar) || ai === DataType
            # We don't know anything about the bounds of this typevar, but as
            # long as the UnionAll is not constrained, that's ok.
            if !(u.var.lb === Union{} && u.var.ub === Any)
                return false
            end
        elseif (isa(ai, Const) && isa(ai.val, Type)) || isconstType(ai)
            ai = isa(ai, Const) ? ai.val : type_parameter(ai)
            if has_free_typevars(u.var.lb) || has_free_typevars(u.var.ub)
                return false
            end
            if !(u.var.lb <: ai <: u.var.ub)
                return false
            end
        else
            typeinfo = instanceof_tfunc(ai)
            candidates = typeinfo.types
            if candidates === nothing
                # `ai` is never a type object (or unreachable): a value that is not a type is a
                # valid parameter (e.g. `Val{1}`) only of an unconstrained type variable
                if !(u.var.lb === Union{} && u.var.ub === Any)
                    return false
                end
                if !valid_tparam_type(widenconst(ai))
                    return false
                end
            else
                # `ai` must be a type object within the bounds of the type variable. Give up if it is
                # not known to be a `Type{T}` (e.g. it is a kind like `UnionAll`, or may be `Union{}`
                # itself), or if it may also be another value.
                typeinfo.may_be_nontype && return false
                is_type_keyed(widenconst(ai)) || return false
                if isa(u.var.ub, TypeVar)
                    return false
                end
                # compare the represented types (`Type{1}` has no instances, but is a valid parameter)
                T = candidates.upper
                Tub = T
                while isa(Tub, TypeVar)
                    Tub = Tub.ub
                end
                if !(Tub <: u.var.ub)
                    return false
                end
                if candidates.exact ? !(u.var.lb <: T) : !(u.var.lb === Bottom)
                    return false
                end
            end
        end
        u = u.body
    end
    return true
end

const _tvarnames = Symbol[:_A, :_B, :_C, :_D, :_E, :_F, :_G, :_H, :_I, :_J, :_K, :_L, :_M,
                          :_N, :_O, :_P, :_Q, :_R, :_S, :_T, :_U, :_V, :_W, :_X, :_Y, :_Z]

function apply_type_tfunc(𝕃::AbstractLattice, argtypes::Vector{Any};
                          max_union_splitting::Int=InferenceParams().max_union_splitting)
    if isempty(argtypes)
        return Bottom
    end
    headtypetype = argtypes[1]
    headtypetype = widenslotwrapper(headtypetype)
    if isa(headtypetype, Const)
        headtype = headtypetype.val
    elseif isconstType(headtypetype)
        headtype = type_parameter(headtypetype)
    elseif isTypeEq(headtypetype)
        # an `==`-only head cannot be pinned down; a `Union` head can also collapse
        # `Union{T}` to a bare `TypeVar`
        return type_parameter(headtypetype) == Union ? Union{Type, TypeVar} : Type
    else
        return Any
    end
    largs = length(argtypes)
    if largs > 1 && isvarargtype(argtypes[end])
        return isvarargtype(headtype) ? TypeofVararg : Type
    end
    if headtype === Union
        largs == 1 && return Const(Bottom)
        hasnonType = false
        for i = 2:largs
            ai = argtypes[i]
            if isa(ai, Const)
                if !isa(ai.val, Type)
                    if isa(ai.val, TypeVar)
                        hasnonType = true
                    else
                        return Bottom
                    end
                end
            else
                if !(isTypeEq(ai) || (isTypeEgal(ai) && type_parameter(ai) isa Type))
                    if !isa(ai, Type) || hasintersect(ai, Type) || hasintersect(ai, TypeVar)
                        hasnonType = true
                    else
                        return Bottom
                    end
                end
            end
        end
        if largs == 2 # Union{T} --> T
            return tmeet(widenconst(argtypes[2]), Union{Type,TypeVar})
        end
        hasnonType && return Type
        ty = Union{}
        allconst = true
        for i = 2:largs
            ai = argtypes[i]
            if isTypeEgal(ai)
                aty = type_parameter(ai)
            elseif isTypeEq(ai)
                aty = type_parameter(ai)
                # `Union` instantiation does not canonicalize its arguments the
                # way datatype instantiation does (`Union{S}` is `S` itself), so
                # an `==`-only argument leaves the result only `==`-certain
                allconst = false
            else
                aty = (ai::Const).val
            end
            ty = Union{ty, aty}
        end
        return allconst ? Const(ty) : Type{ty}
    end
    if headtype === TypeEq
        return typeeq_apply_type_tfunc(𝕃, argtypes)
    end
    if headtype === Core.TypeEgal
        return typeegal_apply_type_tfunc(𝕃, argtypes)
    end
    if 1 < unionsplitcost(𝕃, argtypes) ≤ max_union_splitting
        rt = Bottom
        for split_argtypes = switchtupleunion(𝕃, argtypes)
            this_rt = widenconst(_apply_type_tfunc(𝕃, headtype, split_argtypes))
            rt = Union{rt, this_rt}
        end
        return rt
    end
    return _apply_type_tfunc(𝕃, headtype, argtypes)
end

function apply_type_arg_value(@nospecialize(t))
    if isa(t, Const)
        val = t.val
    elseif isType(t)
        val = type_parameter(t)
    else
        val = singleton_type(t)
        val === nothing && return nothing
    end
    return (isa(val, Type) || isvarargtype(val)) ? val : nothing
end

function partial_typeofvararg_value(@nospecialize(t))
    isa(t, PartialStruct) || return nothing
    t.typ === TypeofVararg || return nothing
    length(t.fields) >= 1 || return nothing
    undefs = _getundefs(t)
    undefs[1] === false || return nothing
    T = apply_type_arg_value(t.fields[1])
    isa(T, Type) || return nothing
    try
        if length(t.fields) >= 2 && undefs[2] === false
            N = t.fields[2]
            isa(N, Const) && isa(N.val, Int) || return nothing
            return Core.apply_type(Vararg, T, N.val)
        end
        # `Vararg{T}` claims the `N` field is absent; an unknown defined-ness
        # (e.g. from merging `Vararg{T}` and `Vararg{T,n}` partials) may stand
        # for a value that does carry `N`
        (length(undefs) >= 2 && undefs[2] === true) || return nothing
        return Core.apply_type(Vararg, T)
    catch ex
        ex isa InterruptException && rethrow()
        return nothing
    end
end

@nospecs function _apply_type_tfunc(𝕃::AbstractLattice, headtype, argtypes::Vector{Any})
    largs = length(argtypes)
    istuple = headtype === Tuple
    if !istuple && !isa(headtype, UnionAll) && !isvarargtype(headtype)
        return Union{}
    end
    uw = unwrap_unionall(headtype)
    uncertain = false
    canconst = true
    anyeq = false # some argument is only known up to type equality (`==`)
    tparams = Any[]
    outervars = TypeVar[]

    # first push the tailing vars from headtype into outervars
    outer_start, ua = 0, headtype
    while isa(ua, UnionAll)
        if (outer_start += 1) > largs - 1
            push!(outervars, ua.var)
        end
        ua = ua.body
    end
    if largs - 1 > outer_start && isa(headtype, UnionAll) # e.g. !isvarargtype(ua) && !istuple
        return Bottom # too many arguments
    end
    outer_start = outer_start - largs + 2

    varnamectr = 1
    ua = headtype
    for i = 2:largs
        ai = widenslotwrapper(argtypes[i])
        if isTypeEgal(ai)
            push!(tparams, type_parameter(ai))
        elseif isTypeEq(ai)
            aip1 = type_parameter(ai)
            canconst &= !has_free_typevars(aip1)
            anyeq = true
            push!(tparams, aip1)
        elseif istuple && (pva = partial_typeofvararg_value(ai)) !== nothing
            anyeq = true
            push!(tparams, pva)
        elseif isa(ai, Const) && (isa(ai.val, Type) || isa(ai.val, TypeVar) ||
                                  valid_tparam(ai.val) || (istuple && isvarargtype(ai.val)))
            push!(tparams, ai.val)
        elseif isa(ai, PartialTypeVar)
            canconst = false
            push!(tparams, ai.tv)
        else
            if widenconst(ai) <: TypeVar && widenconst(ai) !== Union{}
                # A TypeVar value of unknown identity used as a type parameter
                # yields a type with a free typevar, which `jl_isa` excludes
                # from every closed `Type{...}` form this function could
                # construct; only the top kind forms are sound here.
                return isvarargtype(headtype) ? TypeofVararg : Type
            end
            uncertain = true
            unw = unwrap_unionall(ai)
            isT = isType(unw)
            # compute our desired upper bound value
            if isT
                ub = rewrap_unionall(type_parameter(unw), ai)
            else
                ub = Any
            end
            if !istuple && unionall_depth(ai) > 3
                # Heuristic: if we are adding more than N unknown parameters here to the
                # outer type, use the wrapper type, instead of letting it nest more
                # complexity here. This is not monotonic, but seems to work out pretty well.
                if isT
                    ub = unwrap_unionall(type_parameter(unw))
                    if ub isa DataType
                        ub = ub.name.wrapper
                        unw = Type{unwrap_unionall(ub)}
                        ai = rewrap_unionall(unw, ub)
                    else
                        isT = false
                        ai = unw = ub = Any
                    end
                else
                    isT = false
                    ai = unw = ub = Any
                end
            elseif !isT
                # if we didn't have isType to compute ub directly, try to use instanceof_tfunc to refine this guess.
                # The parameter is the type object itself, so use the raw upper bound of the type candidates
                # (e.g. `Type{1}` has no instances, but it is not `<: Union{}`), and only if `ai` cannot be a
                # value other than a type, which may be a valid parameter too (e.g. a trailing `Vararg`).
                typeinfo = instanceof_tfunc(ai)
                candidates = typeinfo.types
                ub = (candidates === nothing || typeinfo.may_be_nontype) ? Any : candidates.upper
            end
            if istuple
                # in the last parameter of a Tuple type, if the upper bound is Any
                # then this could be a Vararg type.
                if i == largs && ub === Any
                    ub = Vararg
                end
                push!(tparams, ub)
            elseif isT
                tai = ai
                while isa(tai, UnionAll)
                    # make sure vars introduced here are unique
                    if contains_is(outervars, tai.var)
                        ai = rename_unionall(ai)
                        unw = unwrap_unionall(ai)
                        # ub = rewrap_unionall(unw, ai)
                        break
                    end
                    tai = tai.body
                end
                push!(tparams, type_parameter(unw))
                while isa(ai, UnionAll)
                    push!(outervars, ai.var)
                    ai = ai.body
                end
            else
                # Is this the second parameter to a NamedTuple?
                if isa(uw, DataType) && uw.name === _NAMEDTUPLE_NAME && isa(ua, UnionAll) && uw.parameters[2] === ua.var
                    # If the names are known, keep the upper bound, but otherwise widen to Tuple.
                    # This is a widening heuristic to avoid keeping type information
                    # that's unlikely to be useful.
                    if !(uw.parameters[1] isa Tuple || (i == 3 && tparams[1] isa Tuple))
                        ub = Any
                    end
                else
                    ub = Any
                end
                tvname = varnamectr <= length(_tvarnames) ? _tvarnames[varnamectr] : :_Z
                varnamectr += 1
                v = TypeVar(tvname, ub)
                push!(tparams, v)
                push!(outervars, v)
            end
        end
        if ua isa UnionAll
            ua = ua.body
            #otherwise, sometimes ua isa Vararg (Core.TypeofVararg) or Tuple (DataType)
        end
    end
    local appl
    try
        appl = apply_type(headtype, tparams...)
    catch ex
        ex isa InterruptException && rethrow()
        # type instantiation might fail if one of the type parameters doesn't
        # match, which could happen only if a type estimate is too coarse
        # and might guess a concrete value while the actual type for it is Bottom
        if !uncertain
            return Union{}
        end
        canconst = false
        uncertain = true
        empty!(outervars)
        outer_start = 1
        # FIXME: if these vars are substituted with TypeVar here, the result
        # might be wider than the input, so should we use the `.name.wrapper`
        # object here instead, to replace all of these outervars with
        # unconstrained ones? Note that this code is nearly unreachable though,
        # and possibly should simply return Union{} here also, since
        # `apply_type` is already quite conservative about detecting and
        # throwing errors.
        appl = headtype
        if isa(appl, UnionAll)
            for _ = 2:largs
                appl = appl::UnionAll
                push!(outervars, appl.var)
                appl = appl.body
            end
        end
    end
    # An `==`-only (`Type{X}`) argument still yields a `Const`: datatype instantiation
    # normalizes and `==`-deduplicates its (invariant) parameters, so all `S == X` reps
    # apply to the same (egal) object. Wrapper (`Type{...}`), `UnionAll` and covariant
    # `Tuple` results do not canonicalize and stay egal-distinct across reps (#61323).
    !uncertain && canconst &&
        (!anyeq || (isa(appl, DataType) && appl.name !== Tuple.name)) && return Const(appl)
    if isvarargtype(appl)
        !uncertain && canconst && !anyeq && return Const(appl)
        if !uncertain && canconst && 2 <= largs <= 3
            fields = Any[widenslotwrapper(argtypes[2]), largs == 3 ? widenslotwrapper(argtypes[3]) : Any]
            undefs = Union{Nothing,Bool}[false, largs == 3 ? false : true]
            return PartialStruct(𝕃, TypeofVararg, undefs, fields)
        end
        return TypeofVararg
    end
    if istuple
        if !uncertain && canconst
            # every parameter is exactly known and only `==`-certainty (`anyeq`)
            # blocked the `Const` fold above: the invariant parameters still pin
            # the tuple up to type equality (`S == X` implies `Tuple{S} == Tuple{X}`)
            return Type{appl}
        end
        return Type{<:appl}
    end
    ans = Type{appl}
    for i = length(outervars):-1:outer_start
        ans = UnionAll(outervars[i], ans)
    end
    return ans
end
@nospecs apply_type_tfunc(𝕃::AbstractLattice, headtypetype, args...) =
    apply_type_tfunc(𝕃, Any[i == 0 ? headtypetype : args[i] for i in 0:length(args)])
add_tfunc(apply_type, 1, INT_INF, apply_type_tfunc, 10)

# convert the dispatch tuple type argtype to the real (concrete) type of
# the tuple of those values
function tuple_tfunc(𝕃::AbstractLattice, argtypes::Vector{Any})
    isempty(argtypes) && return Const(())
    argtypes = anymap(widenslotwrapper, argtypes)
    if isvarargtype(argtypes[end]) && unwrapva(argtypes[end]) === Union{}
        # Drop the Vararg in Tuple{...,Vararg{Union{}}} since it must be length 0.
        # If there is a Vararg num also, it must be a TypeVar, and it must be
        # zero, but that generally shouldn't show up here, since it implies a
        # UnionAll context is missing around this.
        pop!(argtypes)
    end
    if is_all_const_arg(argtypes, 1) # repeated from builtin_tfunction for the benefit of callers that use this tfunc directly
        return Const(tuple(collect_const_args(argtypes, 1)...))
    end
    params = Vector{Any}(undef, length(argtypes))
    anyinfo = false
    for i in 1:length(argtypes)
        x = argtypes[i]
        if has_nontrivial_extended_info(𝕃, x)
            anyinfo = true
        else
            if !isvarargtype(x)
                x = widenconst_split(x)
            end
            argtypes[i] = x
        end
        if isa(x, Const)
            params[i] = typeof(x.val)
        else
            va = isvarargtype(x) ? x : nothing
            x = va === nothing ? widenconst_split(x) : unwrapva(va)
            # since there don't exist any values whose runtime type are `Tuple{Type{...}}`,
            # here we should turn such `Type{...}`-parameters to valid parameters, e.g.
            # (::Type{Int},) -> Tuple{DataType} (or PartialStruct for more accuracy)
            # (::Union{Type{Int32},Type{Int64}}) -> Tuple{Type}
            # and the same for the element type of a trailing `Vararg`
            if isTypeEgal(x)
                anyinfo |= va === nothing
                param = typeof(type_parameter(x))
            elseif isTypeEq(x)
                anyinfo |= va === nothing
                xparam = type_parameter(x)
                # an `==`-only type value has no pinned `typeof` (#61323), except
                # `Type{Union{}}` whose only value is `Union{}`
                if xparam === Bottom
                    param = typeof(xparam)
                else
                    param = Type
                end
            elseif iskindtype(x)
                param = x
            elseif hasintersect(x, Type)
                param = Union{x, Type}
            elseif x === Union{}
                return Bottom # argtypes is malformed, but try not to crash
            else
                param = x
            end
            if va === nothing
                params[i] = param
            else
                params[i] = isdefined(va, :N) ? Vararg{param, va.N} : Vararg{param}
                # a `PartialStruct`'s trailing `Vararg` field mirrors the type's
                argtypes[i] = params[i]
            end
        end
    end
    typ = Tuple{params...}
    # replace a singleton type with its equivalent Const object
    issingletontype(typ) && return Const(typ.instance)
    return anyinfo ? PartialStruct(𝕃, typ, partialstruct_init_undefs(typ, argtypes)::Vector, argtypes) : typ
end

@nospecs function memorynew_tfunc(𝕃::AbstractLattice, memtype, memlen)
    hasintersect(widenconst(memlen), Int) || return Bottom
    memt = tmeet(𝕃, instance_upper_bound(instanceof_tfunc(memtype)), GenericMemory)
    memt == Union{} && return memt
    # PartialStruct so that loads of Const `length` get inferred
    return PartialStruct(𝕃, memt, Union{Nothing,Bool}[false,false], Any[memlen, Ptr{Nothing}])
end
add_tfunc(Core.memorynew, 2, 2, memorynew_tfunc, 10)

@nospecs function memoryrefget_tfunc(𝕃::AbstractLattice, mem, order, boundscheck)
    memoryref_builtin_common_errorcheck(mem, order, boundscheck) || return Bottom
    return memoryref_elemtype(mem)
end
@nospecs function memoryrefset!_tfunc(𝕃::AbstractLattice, mem, item, order, boundscheck)
    hasintersect(widenconst(item), memoryrefget_tfunc(𝕃, mem, order, boundscheck)) || return Bottom
    return item
end
@nospecs function memoryrefunset!_tfunc(𝕃::AbstractLattice, mem, order, boundscheck)
    memoryref_builtin_common_errorcheck(mem, order, boundscheck) || return Bottom
    return Nothing
end
@nospecs function memoryrefswap!_tfunc(𝕃::AbstractLattice, mem, v, order, boundscheck)
    memoryrefset!_tfunc(𝕃, mem, v, order, boundscheck) === Bottom && return Bottom
    return memoryrefget_tfunc(𝕃, mem, order, boundscheck)
end
@nospecs function memoryrefmodify!_tfunc(𝕃::AbstractLattice, mem, op, v, order, boundscheck)
    memoryrefget_tfunc(𝕃, mem, order, boundscheck) === Bottom && return Bottom
    T = _memoryref_elemtype(mem)
    T === Bottom && return Bottom
    PT = Const(Pair)
    return instance_upper_bound(instanceof_tfunc(apply_type_tfunc(𝕃, Any[PT, T, T])))
end
@nospecs function memoryrefreplace!_tfunc(𝕃::AbstractLattice, mem, x, v, success_order, failure_order, boundscheck)
    memoryrefset!_tfunc(𝕃, mem, v, success_order, boundscheck) === Bottom && return Bottom
    hasintersect(widenconst(failure_order), Symbol) || return Bottom
    T = _memoryref_elemtype(mem)
    T === Bottom && return Bottom
    PT = Const(ccall(:jl_apply_cmpswap_type, Any, (Any,), T) where T)
    return instance_upper_bound(instanceof_tfunc(apply_type_tfunc(𝕃, Any[PT, T])))
end
@nospecs function memoryrefsetonce!_tfunc(𝕃::AbstractLattice, mem, v, success_order, failure_order, boundscheck)
    memoryrefset!_tfunc(𝕃, mem, v, success_order, boundscheck) === Bottom && return Bottom
    hasintersect(widenconst(failure_order), Symbol) || return Bottom
    return Bool
end

add_tfunc(Core.memoryrefget, 3, 3, memoryrefget_tfunc, 20)
add_tfunc(Core.const_memoryrefget, 3, 3, memoryrefget_tfunc, 20)
add_tfunc(Core.memoryrefset!, 4, 4, memoryrefset!_tfunc, 20)
add_tfunc(Core.memoryrefunset!, 3, 3, memoryrefunset!_tfunc, 20)
add_tfunc(Core.memoryrefswap!, 4, 4, memoryrefswap!_tfunc, 20)
add_tfunc(Core.memoryrefmodify!, 5, 5, memoryrefmodify!_tfunc, 20)
add_tfunc(Core.memoryrefreplace!, 6, 6, memoryrefreplace!_tfunc, 20)
add_tfunc(Core.memoryrefsetonce!, 5, 5, memoryrefsetonce!_tfunc, 20)

@nospecs function unsafe_memoryrefload_tfunc(𝕃::AbstractLattice, mem, typ, offset, boundscheck)
    hasintersect(widenconst(mem), MemoryRef) || return Bottom
    hasintersect(widenconst(offset), Int) || return Bottom
    hasintersect(widenconst(boundscheck), Bool) || return Bottom
    info = instanceof_tfunc(typ)
    types = info.types
    types === nothing && return Bottom # `typ` is never a type object
    T = instance_upper_bound(info)
    # The load throws unless `typ` is an isbits `DataType`, so the normal result may ignore the
    # alternatives that are not types. It always throws if `typ` is egal to a type that is not
    # isbits, or if all instances are within a concrete `T` that is not isbits, since an isbits
    # type (which is concrete and has instances) with instances within `T` can only be `T`.
    egal = typ isa Const || isTypeEgal(widenconst(typ))
    egal && types.exact && !isbitstype(types.upper) && return Bottom
    isconcretetype(T) && !isbitstype(T) && return Bottom
    return T
end
@nospecs function unsafe_memoryrefstore!_tfunc(𝕃::AbstractLattice, mem, item, offset, boundscheck)
    hasintersect(widenconst(mem), MemoryRef) || return Bottom
    hasintersect(widenconst(offset), Int) || return Bottom
    hasintersect(widenconst(boundscheck), Bool) || return Bottom
    T = widenconst(item)
    isconcretetype(T) && !isbitstype(T) && return Bottom
    return item
end
add_tfunc(unsafe_memoryrefload, 4, 4, unsafe_memoryrefload_tfunc, 20)
add_tfunc(unsafe_memoryrefstore!, 4, 4, unsafe_memoryrefstore!_tfunc, 20)

@nospecs function memoryref_isassigned_tfunc(𝕃::AbstractLattice, mem, order, boundscheck)
    return _memoryref_isassigned_tfunc(𝕃, mem, order, boundscheck)
end
@nospecs function _memoryref_isassigned_tfunc(𝕃::AbstractLattice, mem, order, boundscheck)
    memoryref_builtin_common_errorcheck(mem, order, boundscheck) || return Bottom
    return Bool
end
add_tfunc(memoryref_isassigned, 3, 3, memoryref_isassigned_tfunc, 20)

@nospecs function memoryref_tfunc(𝕃::AbstractLattice, mem)
    a = widenconst(unwrapva(mem))
    if !has_free_typevars(a)
        unw = unwrap_unionall(a)
        if isa(unw, DataType) && unw.name === GenericMemory.body.body.body.name
            A = unw.parameters[1]
            T = unw.parameters[2]
            AS = unw.parameters[3]
            T isa Type || T isa TypeVar || return Bottom
            return rewrap_unionall(GenericMemoryRef{A, T, AS}, a)
        end
    end
    return GenericMemoryRef
end
@nospecs function memoryref_tfunc(𝕃::AbstractLattice, ref, idx)
    if isvarargtype(idx)
        idx = unwrapva(idx)
    end
    return memoryref_tfunc(𝕃, ref, idx, Const(true))
end
@nospecs function memoryref_tfunc(𝕃::AbstractLattice, ref, idx, boundscheck)
    memoryref_builtin_common_errorcheck(ref, Const(:not_atomic), boundscheck) || return Bottom
    hasintersect(widenconst(idx), Int) || return Bottom
    hasintersect(widenconst(ref), GenericMemory) && return memoryref_tfunc(𝕃, ref)
    # a reference at another index, so not the constant `ref` itself
    return widenconst(ref)
end
add_tfunc(memoryrefnew, 1, 3, memoryref_tfunc, 1)

@nospecs function memoryrefoffset_tfunc(𝕃::AbstractLattice, mem)
    hasintersect(widenconst(mem), GenericMemoryRef) || return Bottom
    return Int
end
add_tfunc(memoryrefoffset, 1, 1, memoryrefoffset_tfunc, 5)

@nospecs function memoryref_builtin_common_errorcheck(mem, order, boundscheck)
    hasintersect(widenconst(mem), Union{GenericMemory, GenericMemoryRef}) || return false
    hasintersect(widenconst(order), Symbol) || return false
    hasintersect(widenconst(unwrapva(boundscheck)), Bool) || return false
    return true
end

@nospecs function memoryref_elemtype(mem)
    m = widenconst(mem)
    if !has_free_typevars(m) && m <: GenericMemoryRef
        m0 = m
        if isa(m, UnionAll)
            m = unwrap_unionall(m0)
        end
        if isa(m, DataType)
            T = m.parameters[2]
            valid_as_lattice(T, true) || return Bottom
            return rewrap_unionall(T, m0)
        end
    end
    return Any
end

@nospecs function _memoryref_elemtype(mem)
    m = widenconst(mem)
    if !has_free_typevars(m) && m <: GenericMemoryRef
        m0 = m
        if isa(m, UnionAll)
            m = unwrap_unionall(m0)
        end
        if isa(m, DataType)
            T = m.parameters[2]
            valid_as_lattice(T, true) || return Bottom
            has_free_typevars(T) || return Const(T)
            return rewrap_unionall(Type{T}, m0)
        end
    end
    return Type
end

@nospecs function opaque_closure_tfunc(𝕃::AbstractLattice, arg, lb, ub, source, env::Vector{Any}, mi::MethodInstance)
    # The closure type is parameterized by the argument and return type objects themselves,
    # so use the represented types, not bounds on their instances. Construction throws
    # unless all three are types, so facts that are conditional on that are enough here.
    arg_types = instanceof_tfunc(arg).types
    lb_types = instanceof_tfunc(lb).types
    ub_types = instanceof_tfunc(ub).types
    (arg_types === nothing || lb_types === nothing || ub_types === nothing) && return Bottom
    argt = arg_types.upper
    # an inexact `upper` only bounds the lower bound from above, which says nothing about `T`
    lbt = lb_types.exact ? lb_types.upper : Union{}
    ubt = ub_types.upper

    t = (arg_types.exact ? Core.OpaqueClosure{argt, T} : Core.OpaqueClosure{<:argt, T}) where T
    t = lbt == ubt ? t{ubt} : (t{T} where lbt <: T <: ubt)

    (isa(source, Const) && isa(source.val, Method)) || return t

    return PartialOpaque(t, tuple_tfunc(𝕃, env), mi, source.val)
end

# whether getindex for the elements can potentially throw UndefRef
@nospecs function array_type_undefable(arytype)
    arytype = unwrap_unionall(arytype)
    if isa(arytype, Union)
        return array_type_undefable(arytype.a) || array_type_undefable(arytype.b)
    elseif arytype isa DataType
        elmtype = memoryref_elemtype(arytype)
        # TODO: use arraytype layout instead to derive this
        return !((elmtype isa DataType && isbitstype(elmtype)) || (elmtype isa Union && isbitsunion(elmtype)))
    end
    return true
end

@nospecs function memoryset_typecheck(𝕃::AbstractLattice, memtype, elemtype)
    # Check that we can determine the element type
    isa(memtype, DataType) || return false
    elemtype_expected = memoryref_elemtype(memtype)
    elemtype_expected === Union{} && return false
    # Check that the element type is compatible with the element we're assigning
    ⊑ = partialorder(𝕃)
    elemtype ⊑ elemtype_expected || return false
    return true
end

function memoryref_builtin_common_nothrow(argtypes::Vector{Any})
    if length(argtypes) == 1
        memtype = widenconst(argtypes[1])
        return memtype ⊑ GenericMemory
    else
        if length(argtypes) == 2
            boundscheck = Const(true)
        elseif length(argtypes) == 3
            boundscheck = argtypes[3]
        else
            return false
        end
        memtype = widenconst(argtypes[1])
        idx = widenconst(argtypes[2])
        idx ⊑ Int || return false
        boundscheck ⊑ Bool || return false
        memtype ⊑ Union{GenericMemory, GenericMemoryRef} || return false
        # If we have @inbounds (last argument is false), we're allowed to assume
        # we don't throw bounds errors.
        if isa(boundscheck, Const)
            boundscheck.val::Bool || return true
        end
        # Else we can't really say anything here
        # TODO: In the future we may be able to track the minimum length though inference.
        return false
    end
end

function memoryrefop_builtin_common_nothrow(𝕃::AbstractLattice, argtypes::Vector{Any}, @nospecialize f)
    ismemoryset = f === memoryrefset!
    nargs = ismemoryset ? 4 : 3
    length(argtypes) == nargs || return false
    order = argtypes[2 + ismemoryset]
    boundscheck = argtypes[3 + ismemoryset]
    memtype = widenconst(argtypes[1])
    memoryref_builtin_common_typecheck(𝕃, boundscheck, memtype, order) || return false
    if ismemoryset
        # Additionally check element type compatibility
        memoryset_typecheck(𝕃, memtype, argtypes[2]) || return false
    elseif f === memoryrefget || f === const_memoryrefget
        # If we could potentially throw undef ref errors, bail out now.
        array_type_undefable(memtype) && return false
    end
    # memoryrefunset! has no value-typed arg to check; element type is always
    # compatible with `nothing` since we are only zeroing pointer slots.
    # If we have @inbounds (last argument is false), we're allowed to assume
    # we don't throw bounds errors.
    if isa(boundscheck, Const)
        boundscheck.val::Bool || return true
    end
    # Else we can't really say anything here
    # TODO: In the future we may be able to track the minimum length though inference.
    return false
end

function unsafe_memoryref_nothrow(𝕃::AbstractLattice, argtypes::Vector{Any}, isget::Bool)
    length(argtypes) == 4 || return false
    boundscheck = argtypes[4]
    boundscheck isa Const && boundscheck.val === false || return false
    memtype = widenconst(argtypes[1])
    isconcretetype(memtype) && memtype <: MemoryRef || return false
    S = memtype.parameters[2]
    isbitstype(S) && sizeof(S) > 0 || return false
    widenconst(argtypes[3]) <: Int || return false
    if isget
        typ = argtypes[2]
        typ isa Const || isconstType(typ) || return false
        T = known_exact_type(instanceof_tfunc(typ))
        T === nothing && return false
    else
        T = widenconst(argtypes[2])
    end
    return isbitstype(T)
end

@nospecs function memoryref_builtin_common_typecheck(𝕃::AbstractLattice, boundscheck, memtype, order)
    ⊑ = partialorder(𝕃)
    return boundscheck ⊑ Bool && memtype ⊑ GenericMemoryRef && order ⊑ Symbol
end

function memorynew_nothrow(argtypes::Vector{Any})
    if !(argtypes[1] isa Const && argtypes[2] isa Const)
        return false
    end
    MemT = argtypes[1].val
    if !(isconcretetype(MemT) && MemT <: GenericMemory)
        return false
    end
    len = argtypes[2].val
    if !(len isa Int && 0 <= len < typemax(Int))
        return false
    end
    elsz = datatype_layoutsize(MemT)
    overflows = checked_smul_int(len, elsz)[2]
    return !overflows
end

# Query whether the given builtin is guaranteed not to throw given the `argtypes`.
# `argtypes` can be assumed not to contain varargs.
function _builtin_nothrow(𝕃::AbstractLattice, @nospecialize(f::Builtin), argtypes::Vector{Any},
                          @nospecialize(rt))
    ⊑ = partialorder(𝕃)
    na = length(argtypes)
    if f === Core.memorynew
        return memorynew_nothrow(argtypes)
    elseif f === memoryrefnew
        return memoryref_builtin_common_nothrow(argtypes)
    elseif f === memoryrefoffset
        length(argtypes) == 1 || return false
        memtype = widenconst(argtypes[1])
        return memtype ⊑ GenericMemoryRef
    elseif f === unsafe_memoryrefload || f === unsafe_memoryrefstore!
        return unsafe_memoryref_nothrow(𝕃, argtypes, f === unsafe_memoryrefload)
    elseif f === memoryrefset!
        return memoryrefop_builtin_common_nothrow(𝕃, argtypes, f)
    elseif f === memoryrefunset!
        return memoryrefop_builtin_common_nothrow(𝕃, argtypes, f)
    elseif f === memoryrefget || f === const_memoryrefget
        return memoryrefop_builtin_common_nothrow(𝕃, argtypes, f)
    elseif f === memoryref_isassigned
        return memoryrefop_builtin_common_nothrow(𝕃, argtypes, f)
    elseif f === Core._expr
        length(argtypes) >= 1 || return false
        return argtypes[1] ⊑ Symbol
    elseif f === Core._typevar
        na == 3 || return false
        return typevar_nothrow(𝕃, argtypes[1], argtypes[2], argtypes[3])
    elseif f === invoke
        return false
    elseif f === getfield
        return getfield_nothrow(𝕃, argtypes)
    elseif f === setfield!
        if na == 3
            return setfield!_nothrow(𝕃, argtypes[1], argtypes[2], argtypes[3])
        elseif na == 4
            return setfield!_nothrow(𝕃, argtypes[1], argtypes[2], argtypes[3], argtypes[4])
        end
        return false
    elseif f === fieldtype
        na == 2 || return false
        return fieldtype_nothrow(𝕃, argtypes[1], argtypes[2])
    elseif f === apply_type
        return apply_type_nothrow(𝕃, argtypes, rt)
    elseif f === isa
        na == 2 || return false
        return isa_nothrow(𝕃, nothing, argtypes[2])
    elseif f === (<:)
        na == 2 || return false
        return subtype_nothrow(𝕃, argtypes[1], argtypes[2])
    elseif f === isdefined
        return isdefined_nothrow(𝕃, argtypes)
    elseif f === Core.sizeof
        na == 1 || return false
        return sizeof_nothrow(argtypes[1])
    elseif f === Core.bitsizeof
        na == 1 || return false
        return bitsizeof_nothrow(argtypes[1])
    elseif f === Core.ifelse
        na == 3 || return false
        return ifelse_nothrow(𝕃, argtypes[1], nothing, nothing)
    elseif f === typeassert
        na == 2 || return false
        return typeassert_nothrow(𝕃, argtypes[1], argtypes[2])
    elseif f === Core.get_binding_type
        na == 2 || return false
        return get_binding_type_nothrow(𝕃, argtypes[1], argtypes[2])
    elseif f === donotdelete
        return true
    elseif f === Core.finalizer
        2 <= na <= 4 || return false
        # Core.finalizer does no error checking - that's done in Base.finalizer
        return true
    elseif f === Core.compilerbarrier
        na == 2 || return false
        return compilerbarrier_nothrow(argtypes[1], nothing)
    elseif f === Core._svec_len
        na == 1 || return false
        return _svec_len_nothrow(𝕃, argtypes[1])
    elseif f === Core._svec_ref
        na == 2 || return false
        return _svec_ref_tfunc(𝕃, argtypes[1], argtypes[2]) isa Const
    elseif f === Core.task_result_type
        na == 1 || return false
        return argtypes[1] ⊑ Task
    end
    return false
end

# known to be always effect-free (in particular also nothrow)
const _PURE_BUILTINS = Any[
    tuple,
    svec,
    ===,
    typeof,
    has_free_typevars,
    nfields,
]

const _CONSISTENT_BUILTINS = Any[
    tuple, # Tuple is immutable, thus tuples of egal arguments are egal
    svec,  # SimpleVector is immutable, thus svecs of egal arguments are egal
    ===,
    typeof,
    has_free_typevars,
    nfields,
    fieldtype,
    apply_type,
    isa,
    UnionAll,
    Core.bitsizeof,
    Core.sizeof,
    Core.ifelse,
    (<:),
    typeassert,
    throw,
    Core.throw_methoderror,
    setfield!,
    donotdelete,
    memoryrefnew,
    memoryrefoffset,
    Core._svec_len,
    Core._svec_ref,
]

# known to be effect-free (but not necessarily nothrow)
const _EFFECT_FREE_BUILTINS = [
    fieldtype,
    apply_type,
    isa,
    UnionAll,
    getfield,
    Core.memorynew,
    memoryrefnew,
    memoryrefoffset,
    memoryrefget,
    const_memoryrefget,
    unsafe_memoryrefload,
    memoryref_isassigned,
    isdefined,
    Core.bitsizeof,
    Core.sizeof,
    Core.ifelse,
    Core._typevar,
    (<:),
    typeassert,
    throw,
    Core.throw_methoderror,
    getglobal,
    Core.getglobal_partition,
    Core.isdefinedglobal_partition,
    compilerbarrier,
    Core._svec_len,
    Core._svec_ref,
    Core.task_result_type,
]

const _INACCESSIBLEMEM_BUILTINS = Any[
    (<:),
    (===),
    apply_type,
    Core.bitsizeof,
    Core.ifelse,
    Core.sizeof,
    svec,
    fieldtype,
    isa,
    nfields,
    Core.task_result_type,
    throw,
    Core.throw_methoderror,
    tuple,
    typeassert,
    typeof,
    has_free_typevars,
    compilerbarrier,
    Core._typevar,
    donotdelete,
    Core.memorynew,
]

const _ARGMEM_BUILTINS = Any[
    memoryrefnew,
    memoryrefoffset,
    memoryrefget,
    const_memoryrefget,
    memoryref_isassigned,
    memoryrefset!,
    unsafe_memoryrefload,
    unsafe_memoryrefstore!,
    memoryrefunset!,
    modifyfield!,
    replacefield!,
    setfield!,
    swapfield!,
    Core._svec_len,
    Core._svec_ref,
]

const _INCONSISTENT_INTRINSICS = Any[
    # all is_pure_intrinsic_infer plus
    # ... all the unsound fastmath functions which should have been in is_pure_intrinsic_infer
    # join(string.("Intrinsics.", sort(filter(endswith("_fast")∘string, names(Core.Intrinsics)))), ",\n")
    Intrinsics.add_float_fast,
    Intrinsics.div_float_fast,
    Intrinsics.eq_float_fast,
    Intrinsics.le_float_fast,
    Intrinsics.lt_float_fast,
    Intrinsics.mul_float_fast,
    Intrinsics.ne_float_fast,
    Intrinsics.neg_float_fast,
    Intrinsics.sqrt_llvm_fast,
    Intrinsics.sub_float_fast,
    # TODO needs to revive #31193 to mark this as inconsistent to be accurate
    # while preserving the currently optimizations for many math operations
    # Intrinsics.muladd_float,    # this is not interprocedurally consistent
]

# Intrinsics that require all arguments to be floats
const _FLOAT_INTRINSICS = Any[
    Intrinsics.neg_float,
    Intrinsics.add_float,
    Intrinsics.sub_float,
    Intrinsics.mul_float,
    Intrinsics.div_float,
    Intrinsics.min_float,
    Intrinsics.max_float,
    Intrinsics.fma_float,
    Intrinsics.muladd_float,
    Intrinsics.neg_float_fast,
    Intrinsics.add_float_fast,
    Intrinsics.sub_float_fast,
    Intrinsics.mul_float_fast,
    Intrinsics.div_float_fast,
    Intrinsics.min_float_fast,
    Intrinsics.max_float_fast,
    Intrinsics.eq_float,
    Intrinsics.ne_float,
    Intrinsics.lt_float,
    Intrinsics.le_float,
    Intrinsics.eq_float_fast,
    Intrinsics.ne_float_fast,
    Intrinsics.lt_float_fast,
    Intrinsics.le_float_fast,
    Intrinsics.fpiseq,
    Intrinsics.abs_float,
    Intrinsics.copysign_float,
    Intrinsics.ceil_llvm,
    Intrinsics.floor_llvm,
    Intrinsics.trunc_llvm,
    Intrinsics.rint_llvm,
    Intrinsics.sqrt_llvm,
    Intrinsics.sqrt_llvm_fast
]

# Types compatible with fpext/fptrunc
const CORE_FLOAT_TYPES = Union{Core.BFloat16, Float16, Float32, Float64}

# `DataType.super` and `DataType.types` are write-once slots filled lazily: a slot
# that is unset now can be filled later, so `isdefined` or an `UndefRefError` for
# it is not `:consistent` even though `DataType` is otherwise mutation free
function is_lazy_datatype_field_argtype(@nospecialize(obj), @nospecialize(name))
    hasintersect(widenconst(ignorelimited(obj)), DataType) || return false
    name isa Const || return true
    fidx = _getfield_fieldindex(DataType, name)
    return fidx == DATATYPE_SUPER_FIELDINDEX || fidx == DATATYPE_TYPES_FIELDINDEX
end

function isdefined_effects(𝕃::AbstractLattice, argtypes::Vector{Any})
    # consistent if the first arg is immutable
    na = length(argtypes)
    2 ≤ na ≤ 3 || return EFFECTS_THROWS
    wobj, sym = argtypes
    wobj = unwrapva(wobj)
    sym = unwrapva(sym)
    consistent = CONSISTENT_IF_INACCESSIBLEMEMONLY
    if is_immutable_argtype(wobj)
        consistent = ALWAYS_TRUE
    elseif isdefined_tfunc(𝕃, wobj, sym) isa Const
        # Some bindings/fields are not allowed to transition from defined to undefined or the reverse, so even
        # if the object is not immutable, we can prove `:consistent`-cy of this:
        consistent = ALWAYS_TRUE
    elseif is_mutation_free_argtype(wobj) && is_lazy_datatype_field_argtype(wobj, sym)
        # mutation free makes it `:consistent` below (`inaccessiblememonly`), but a
        # lazily filled slot is not
        consistent = ALWAYS_FALSE
    end
    nothrow = isdefined_nothrow(𝕃, argtypes)
    if hasintersect(widenconst(wobj), Module)
        inaccessiblememonly = ALWAYS_FALSE
    elseif is_mutation_free_argtype(wobj)
        inaccessiblememonly = ALWAYS_TRUE
    else
        inaccessiblememonly = INACCESSIBLEMEM_OR_ARGMEMONLY
    end
    return Effects(EFFECTS_TOTAL; consistent, nothrow, inaccessiblememonly)
end

function is_relocatable_ptr_field(@nospecialize(ty), @nospecialize(fld))
    # Special case: these fields are not mutated, but they are the only native pointer fields
    # that have relocations in staticdata.c, so they can change between processes.
    t = widenconst_split(ty)
    if hasintersect(t, Core.TypeName) &&
        (Const(:constfields) ⊑ fld || Const(fieldindex(Core.TypeName, :constfields)) ⊑ fld ||
        Const(:atomicfields) ⊑ fld || Const(fieldindex(Core.TypeName, :atomicfields)) ⊑ fld)
        return true
    elseif hasintersect(t, DataType) &&
        (Const(:layout) ⊑ fld || Const(fieldindex(DataType, :layout)) ⊑ fld)
        return true
    elseif hasintersect(t, GenericMemory) &&
        (Const(:ptr) ⊑ fld || Const(fieldindex(GenericMemory, :ptr)) ⊑ fld)
        return true
    elseif hasintersect(t, GenericMemoryRef) &&
        (Const(:ptr_or_offset) ⊑ fld || Const(fieldindex(GenericMemoryRef, :ptr_or_offset)) ⊑ fld)
        return true
    end
    return false
end

# Whether field `name` of `obj` is immutable (see `Base.isconst`)
function is_const_field_argtype(@nospecialize(obj), @nospecialize(name))
    name isa Const || return false
    objt = widenconst(ignorelimited(obj))
    (objt isa DataType && !isabstracttype(objt) && objt !== Module) || return false
    fidx = _getfield_fieldindex(objt, name)
    return fidx !== nothing && isconst(objt, fidx)
end

function getfield_effects(𝕃::AbstractLattice, argtypes::Vector{Any}, @nospecialize(rt))
    length(argtypes) < 2 && return EFFECTS_THROWS
    obj = argtypes[1]
    if isvarargtype(obj)
        return Effects(EFFECTS_TOTAL;
            consistent=CONSISTENT_IF_INACCESSIBLEMEMONLY,
            nothrow=false,
            inaccessiblememonly=ALWAYS_FALSE,
            noub=ALWAYS_FALSE)
    end
    bcheck = getfield_boundscheck(argtypes)
    nothrow = getfield_nothrow(𝕃, argtypes, bcheck)
    if is_relocatable_ptr_field(argtypes[1], argtypes[2])
        if !ismutabletype(widenconst_split(obj)) || is_mutation_free_argtype(obj)
            # access to immutable / mutation-free types is not modelled by `inaccessiblememonly`
            # so immediately widen these to ALWAYS_FALSE
            consistent = ALWAYS_FALSE
        else
            consistent = CONSISTENT_IF_INACCESSIBLEMEMONLY
        end
    elseif is_immutable_argtype(obj) || is_const_field_argtype(obj, argtypes[2])
        # :consistent if the argtype is immutable or the field is const
        consistent = ALWAYS_TRUE
    elseif is_mutation_free_argtype(obj)
        # or if the object is mutation free, unless a lazily filled slot may throw now and succeed later
        consistent = nothrow || !is_lazy_datatype_field_argtype(obj, argtypes[2]) ?
            ALWAYS_TRUE : ALWAYS_FALSE
    else
        consistent = CONSISTENT_IF_INACCESSIBLEMEMONLY
    end
    noub = ALWAYS_TRUE
    if !nothrow
        if bcheck !== :on
            # If we cannot independently prove inboundsness, taint `:noub`.
            # The inbounds-ness assertion requires dynamic reachability,
            # while `:noub` needs to be true for all input values.
            # However, as a special exception, we do allow literal `:boundscheck`.
            # `:noub` will be tainted in any caller using `@inbounds`
            # based on the `:noinbounds` effect.
            # N.B. We do not taint for `--check-bounds=no` here.
            # That is handled in concrete evaluation.
            noub = ALWAYS_FALSE
        end
    end
    if hasintersect(widenconst_split(obj), Module)
        # Modeled more precisely in abstract_eval_getglobal
        inaccessiblememonly = ALWAYS_FALSE
    elseif is_relocatable_ptr_field(argtypes[1], argtypes[2])
        inaccessiblememonly = INACCESSIBLEMEM_OR_ARGMEMONLY
    elseif is_immutable_argtype(obj) || is_mutation_free_argtype(obj) || is_const_field_argtype(obj, argtypes[2])
        # a field that never changes is not mutable memory
        inaccessiblememonly = ALWAYS_TRUE
    else
        inaccessiblememonly = INACCESSIBLEMEM_OR_ARGMEMONLY
    end
    return Effects(EFFECTS_TOTAL; consistent, nothrow, inaccessiblememonly, noub)
end

# add a new builtin function to this list only after making sure that
# `builtin_effects` is properly implemented for it
const _EFFECTS_KNOWN_BUILTINS = Any[
    <:,
    ===,
    # Core._abstracttype,
    # _apply_iterate,
    # Core._call_in_world_total,
    # Core._compute_sparams,
    # Core._equiv_typedef,
    Core._expr,
    # Core._primitivetype,
    # Core._setsuper!,
    # Core._structtype,
    Core._svec_len,
    Core._svec_ref,
    Core._task,
    # Core._typebody!,
    Core._typevar,
    apply_type,
    compilerbarrier,
    Core.current_scope,
    Core.depwarn_binding,
    donotdelete,
    Core.finalizer,
    Core.get_binding_type,
    Core.getglobal_partition,
    Core.ifelse,
    # Core.invoke_in_world,
    # invokelatest,
    Core.memorynew,
    memoryref_isassigned,
    memoryrefget,
    const_memoryrefget,
    unsafe_memoryrefload,
    unsafe_memoryrefstore!,
    # Core.memoryrefmodify!,
    memoryrefnew,
    memoryrefoffset,
    # Core.memoryrefreplace!,
    memoryrefset!,
    # Core.memoryrefsetonce!,
    # Core.memoryrefswap!,
    memoryrefunset!,
    Core.bitsizeof,
    Core.sizeof,
    svec,
    Core.throw_methoderror,
    applicable,
    fieldtype,
    getfield,
    getglobal,
    has_free_typevars,
    # invoke,
    isa,
    isdefined,
    # isdefinedglobal,
    Core.isdefinedglobal_partition,
    modifyfield!,
    # modifyglobal!,
    # Core.modifyglobal_partition,
    nfields,
    replacefield!,
    # replaceglobal!,
    Core.replaceglobal_partition,
    setfield!,
    # setfieldonce!,
    # setglobal!,
    Core.setglobal_partition,
    # setglobalonce!,
    Core.setglobalonce_partition,
    swapfield!,
    # swapglobal!,
    Core.swapglobal_partition,
    Core.task_result_type,
    throw,
    tuple,
    typeassert,
    typeof
]

"""
    builtin_effects(𝕃::AbstractLattice, f::Builtin, argtypes::Vector{Any}, rt)::Effects

Compute the effects of a builtin function call. `argtypes` should not include `f` itself.
"""
function builtin_effects(𝕃::AbstractLattice, @nospecialize(f::Builtin), argtypes::Vector{Any}, @nospecialize(rt))
    if isa(f, IntrinsicFunction)
        return intrinsic_effects(f, argtypes)
    end

    if !contains_is(_EFFECTS_KNOWN_BUILTINS, f)
        return Effects()
    end

    if f === getfield
        return getfield_effects(𝕃, argtypes, rt)
    end

    # if this builtin call deterministically throws,
    # don't bother to taint the other effects other than :nothrow:
    # note this is safe only if we accounted for :noub already
    rt === Bottom && return EFFECTS_THROWS

    if f === isdefined
        return isdefined_effects(𝕃, argtypes)
    elseif f === getglobal
        2 ≤ length(argtypes) ≤ 3 || return EFFECTS_THROWS
        # Modeled more precisely in abstract_eval_getglobal
        return generic_getglobal_effects
    elseif f === Core.getglobal_partition
        length(argtypes) == 3 || return EFFECTS_THROWS
        partition = argtypes[2]
        if isa(partition, Const) && isa(partition.val, Core.BindingPartition)
            p = partition.val::Core.BindingPartition
            # Same effects as the read this partition encodes, but the explicit memory order
            # may be invalid or non-atomic, so it is not `nothrow`.
            return Effects(abstract_eval_partition_load(partition_owner(p), p, false).effects; nothrow=false)
        end
        return generic_getglobal_effects
    elseif f === Core.setglobal_partition
        return setglobal!_effects
    elseif f === Core.swapglobal_partition || f === Core.replaceglobal_partition ||
           f === Core.setglobalonce_partition
        # These also read the binding, so they are no more `:consistent` than a read is
        # (matching `abstract_eval_swapglobal!` and friends).
        return merge_effects(generic_getglobal_effects, setglobal!_effects)
    elseif f === Core.isdefinedglobal_partition
        length(argtypes) == 2 || return EFFECTS_THROWS
        return generic_isdefinedglobal_effects
    elseif f === Core.depwarn_binding
        length(argtypes) == 1 || return EFFECTS_THROWS
        # A deprecation warning is an observable side effect (printing to stderr, and
        # throwing under `--depwarn=error`), so this call must never be removed as unused.
        return Effects(EFFECTS_TOTAL; consistent=ALWAYS_FALSE, effect_free=ALWAYS_FALSE,
                       nothrow=false, inaccessiblememonly=ALWAYS_FALSE)
    elseif f === Core.get_binding_type
        length(argtypes) == 2 || return EFFECTS_THROWS
        # Modeled more precisely in abstract_eval_get_binding_type
        return Effects(EFFECTS_TOTAL; nothrow=get_binding_type_nothrow(𝕃, argtypes[1], argtypes[2]))
    elseif f === compilerbarrier
        length(argtypes) == 2 || return Effects(EFFECTS_THROWS; consistent=ALWAYS_FALSE)
        setting = argtypes[1]
        return Effects(EFFECTS_TOTAL;
            consistent = (isa(setting, Const) && setting.val === :conditional) ? ALWAYS_TRUE : ALWAYS_FALSE,
            nothrow = compilerbarrier_nothrow(setting, nothing))
    elseif f === Core.current_scope
        nothrow = true
        if length(argtypes) != 0
            if length(argtypes) != 1 || !isvarargtype(argtypes[1])
                return EFFECTS_THROWS
            end
            nothrow = false
        end
        return Effects(EFFECTS_TOTAL;
            consistent = ALWAYS_FALSE,
            notaskstate = false,
            # the scope of the task can refer to any mutable object
            inaccessiblememonly = ALWAYS_FALSE,
            nothrow)
    elseif f === Core._task
        return TASK_BUILTIN_EFFECTS
    else
        if contains_is(_CONSISTENT_BUILTINS, f)
            consistent = ALWAYS_TRUE
        elseif f === memoryrefget || f === const_memoryrefget || f === unsafe_memoryrefload || f === unsafe_memoryrefstore! || f === memoryrefset! || f === memoryrefunset! || f === memoryref_isassigned || f === Core._svec_len || f === Core._svec_ref
            consistent = CONSISTENT_IF_INACCESSIBLEMEMONLY
        elseif f === Core._typevar || f === Core.memorynew
            consistent = CONSISTENT_IF_NOTRETURNED
        else
            consistent = ALWAYS_FALSE
        end
        if f === setfield! || f === memoryrefset! || f === unsafe_memoryrefstore! || f === memoryrefunset!
            effect_free = EFFECT_FREE_IF_INACCESSIBLEMEMONLY
        elseif contains_is(_EFFECT_FREE_BUILTINS, f) || contains_is(_PURE_BUILTINS, f)
            effect_free = ALWAYS_TRUE
        else
            effect_free = ALWAYS_FALSE
        end
        nothrow = builtin_nothrow(𝕃, f, argtypes, rt)
        if contains_is(_INACCESSIBLEMEM_BUILTINS, f)
            inaccessiblememonly = ALWAYS_TRUE
        elseif contains_is(_ARGMEM_BUILTINS, f)
            inaccessiblememonly = INACCESSIBLEMEM_OR_ARGMEMONLY
        else
            inaccessiblememonly = ALWAYS_FALSE
        end
        if f === unsafe_memoryrefload || f === unsafe_memoryrefstore!
            noub = ALWAYS_FALSE
            if length(argtypes) == 4 && memoryop_noub(f, argtypes)
                # The requested type of a load, or the element type of a store: only its
                # instances matter, since a type without instances is never isbits, so an
                # access with it throws.
                ty = f === unsafe_memoryrefload ? argtypes[2] : _memoryref_elemtype(argtypes[1])
                T = instance_upper_bound(instanceof_tfunc(ty))
                isprimitivetype(T) && T !== Bool && (noub = ALWAYS_TRUE)
            end
        elseif f === memoryrefnew || f === memoryrefget || f === const_memoryrefget || f === memoryrefset! || f === memoryrefunset! || f === memoryref_isassigned
            noub = memoryop_noub(f, argtypes) ? ALWAYS_TRUE : ALWAYS_FALSE
        else
            noub = ALWAYS_TRUE
        end
        return Effects(EFFECTS_TOTAL; consistent, effect_free, nothrow, inaccessiblememonly, noub)
    end
end

function memoryop_noub(@nospecialize(f), argtypes::Vector{Any})
    nargs = length(argtypes)
    nargs == 0 && return true # must throw and noub
    lastargtype = argtypes[end]
    isva = isvarargtype(lastargtype)
    if f === memoryrefnew
        if nargs == 1 && !isva
            return true
        elseif nargs == 2 && !isva
            return true
        end
        expected_nargs = 3
    elseif f === memoryrefget || f === const_memoryrefget || f === memoryref_isassigned || f === memoryrefunset!
        expected_nargs = 3
    else
        @assert f === memoryrefset! || f === unsafe_memoryrefload || f === unsafe_memoryrefstore! "unexpected memoryop is given"
        expected_nargs = 4
    end
    if nargs == expected_nargs && !isva
        boundscheck = widenconditional(lastargtype)
        hasintersect(widenconst(boundscheck), Bool) || return true # must throw and noub
        boundscheck isa Const && boundscheck.val === true && return true
    elseif nargs > expected_nargs + 1
        return true # must throw and noub
    elseif !isva
        return true # must throw and noub
    end
    return false
end

function current_scope_tfunc(::AbstractInterpreter, sv::InferenceState)
    pc = sv.currpc
    while true
        pchandler = gethandler(sv, pc)
        if pchandler === nothing
            # No local scope available - inherited from the outside
            return Any
        end
        # Remember that we looked at this handler, so we get re-scheduled
        # if the scope information changes
        isdefined(pchandler, :scope_uses) || (pchandler.scope_uses = Int[])
        pcbb = block_for_inst(sv.cfg, pc)
        if findfirst(==(pcbb), pchandler.scope_uses) === nothing
            push!(pchandler.scope_uses, pcbb)
        end
        scope = pchandler.scopet
        if scope !== nothing
            # Found the scope - forward it
            return scope
        end
        pc = pchandler.enter_idx
    end
end
current_scope_tfunc(::AbstractInterpreter, ::Union{IRInterpretationState,Nothing}) = Any

hasvarargtype(argtypes::Vector{Any}) = !isempty(argtypes) && isvarargtype(argtypes[end])

"""
    builtin_nothrow(𝕃::AbstractLattice, f::Builtin, argtypes::Vector{Any}, rt)::Bool

Compute throw-ness of a builtin function call. `argtypes` should not include `f` itself.
"""
function builtin_nothrow(𝕃::AbstractLattice, @nospecialize(f), argtypes::Vector{Any}, @nospecialize(rt))
    rt === Bottom && return false
    if f === tuple || f === svec
        return true
    elseif hasvarargtype(argtypes)
        return false
    elseif contains_is(_PURE_BUILTINS, f)
        return true
    end
    return _builtin_nothrow(𝕃, f, argtypes, rt)
end

function builtin_tfunction(interp::AbstractInterpreter, @nospecialize(f), argtypes::Vector{Any},
                           sv::Union{AbsIntState, Nothing})
    𝕃ᵢ = typeinf_lattice(interp)
    # Early constant evaluation for foldable builtins with all const args
    if isa(f, IntrinsicFunction) ? is_pure_intrinsic_infer(f) : (contains_is(_PURE_BUILTINS, f) || (contains_is(_CONSISTENT_BUILTINS, f) && contains_is(_EFFECT_FREE_BUILTINS, f)))
        if is_all_const_arg(argtypes, 1)
            argvals = collect_const_args(argtypes, 1)
            try
                # unroll a few common cases for better codegen
                if length(argvals) == 1
                    return Const(f(argvals[1]))
                elseif length(argvals) == 2
                    return Const(f(argvals[1], argvals[2]))
                elseif length(argvals) == 3
                    return Const(f(argvals[1], argvals[2], argvals[3]))
                end
                return Const(f(argvals...))
            catch ex # expected ErrorException, TypeError, ConcurrencyViolationError, DivideError etc.
                ex isa InterruptException && rethrow()
                return Bottom
            end
        end
    end
    if isa(f, IntrinsicFunction)
        iidx = Int(reinterpret(Int32, f)) + 1
        if iidx < 0 || iidx > length(T_IFUNC)
            # unknown intrinsic
            return Any
        end
        tf = T_IFUNC[iidx]
    else
        if f === tuple
            return tuple_tfunc(𝕃ᵢ, argtypes)
        elseif f === Core.current_scope
            if length(argtypes) != 0
                if length(argtypes) != 1 || !isvarargtype(argtypes[1])
                    return Bottom
                end
            end
            return current_scope_tfunc(interp, sv)
        elseif f === Core.apply_type
            return apply_type_tfunc(𝕃ᵢ, argtypes; max_union_splitting=InferenceParams(interp).max_union_splitting)
        end
        fidx = find_tfunc(f)
        if fidx === nothing
            # unknown/unhandled builtin function
            return Any
        end
        tf = T_FFUNC_VAL[fidx]
    end

    if hasvarargtype(argtypes)
        if length(argtypes) - 1 > tf[2]
            # definitely too many arguments
            return Bottom
        end
        if length(argtypes) - 1 == tf[2]
            argtypes = argtypes[1:end-1]
        else
            vatype = argtypes[end]::TypeofVararg
            argtypes = argtypes[1:end-1]
            while length(argtypes) < tf[1]
                push!(argtypes, unwrapva(vatype))
            end
            if length(argtypes) < tf[2]
                push!(argtypes, unconstrain_vararg_length(vatype))
            end
        end
    elseif !(tf[1] <= length(argtypes) <= tf[2])
        # wrong # of args
        return Bottom
    end
    tfunc = tf[3]
    na = length(argtypes)
    na == 1 && return tfunc(𝕃ᵢ, argtypes[1])
    na == 2 && return tfunc(𝕃ᵢ, argtypes[1], argtypes[2])
    na == 3 && return tfunc(𝕃ᵢ, argtypes[1], argtypes[2], argtypes[3])
    na == 4 && return tfunc(𝕃ᵢ, argtypes[1], argtypes[2], argtypes[3], argtypes[4])
    return tfunc(𝕃ᵢ, argtypes...)
end

# Query whether the given intrinsic is nothrow

_iszero(@nospecialize x) = x === Intrinsics.xor_int(x, x)
_isneg1(@nospecialize x) = _iszero(Intrinsics.not_int(x))
_istypemin(@nospecialize x) = !_iszero(x) && Intrinsics.neg_int(x) === x

function builtin_exct(𝕃::AbstractLattice, @nospecialize(f::Builtin), argtypes::Vector{Any}, @nospecialize(rt))
    if isa(f, IntrinsicFunction)
        return intrinsic_exct(𝕃, f, argtypes)
    elseif f === Core._svec_ref
        return BoundsError
    end
    return Any
end

function div_nothrow(f::IntrinsicFunction, @nospecialize(arg1), @nospecialize(arg2))
    isa(arg2, Const) || return false
    den_val = arg2.val
    _iszero(den_val) && return false
    f !== Intrinsics.checked_sdiv_int && return true
    # Nothrow as long as we additionally don't do typemin(T)/-1
    return !_isneg1(den_val) || (isa(arg1, Const) && !_istypemin(arg1.val))
end

function known_is_valid_intrinsic_elptr(𝕃::AbstractLattice, @nospecialize(ptr))
    ptrT = typeof_tfunc(𝕃, ptr)
    isa(ptrT, Const) || return false
    return is_valid_intrinsic_elptr(ptrT.val)
end

function intrinsic_exct(𝕃::AbstractLattice, f::IntrinsicFunction, argtypes::Vector{Any})
    if hasvarargtype(argtypes)
        return Any
    end

    # First check that we have the correct number of arguments
    iidx = Int(reinterpret(Int32, f)) + 1
    if iidx < 1 || iidx > length(T_IFUNC)
        # invalid intrinsic (system will crash)
        return Any
    end
    tf = T_IFUNC[iidx]
    if !(tf[1] <= length(argtypes) <= tf[2])
        # wrong # of args
        return ArgumentError
    end

    # TODO: We could do better for cglobal
    f === Intrinsics.cglobal && return Any
    # TODO: We can't know for sure, but the user should have a way to assert
    # that it won't
    f === Intrinsics.llvmcall && return Any

    if (f === Intrinsics.checked_udiv_int || f === Intrinsics.checked_urem_int ||
        f === Intrinsics.checked_srem_int || f === Intrinsics.checked_sdiv_int)
        # Nothrow as long as the second argument is guaranteed not to be zero
        arg1 = argtypes[1]
        arg2 = argtypes[2]
        warg1 = widenconst(arg1)
        warg2 = widenconst(arg2)
        if !(warg1 === warg2 && isprimitivetype(warg1))
            return Union{TypeError, DivideError}
        end
        if !div_nothrow(f, arg1, arg2)
            return DivideError
        end
        return Union{}
    end

    if f === Intrinsics.pointerref
        # Nothrow as long as the types are ok. N.B.: dereferencability is not
        # modeled here, but can cause errors (e.g. ReadOnlyMemoryError). We follow LLVM here
        # in that it is legal to remove unused non-volatile loads.
        if !(argtypes[1] ⊑ Ptr && argtypes[2] ⊑ Int && argtypes[3] ⊑ Int)
            return Union{TypeError, ErrorException}
        end
        if !known_is_valid_intrinsic_elptr(𝕃, argtypes[1])
            return ErrorException
        end
        return Union{}
    end

    if f === Intrinsics.pointerset
        eT = pointer_eltype(argtypes[1])
        if !known_is_valid_intrinsic_elptr(𝕃, argtypes[1])
            return Union{TypeError, ErrorException}
        end
        if !(argtypes[2] ⊑ eT && argtypes[3] ⊑ Int && argtypes[4] ⊑ Int)
            return TypeError
        end
        return Union{}
    end

    if f === Intrinsics.bitcast
        ty = known_concrete_types(instanceof_tfunc(argtypes[1]))
        xty = widenconst(argtypes[2])
        if ty === nothing
            return Union{ErrorException, TypeError}
        end
        if !(isprimitivetype(ty) && isprimitivetype(xty) && primitive_bitsizeof(ty) === primitive_bitsizeof(xty))
            return ErrorException
        end
        return Union{}
    end

    if f in (Intrinsics.sext_int, Intrinsics.zext_int, Intrinsics.trunc_int,
             Intrinsics.fptoui, Intrinsics.fptosi, Intrinsics.uitofp,
             Intrinsics.sitofp, Intrinsics.fptrunc, Intrinsics.fpext)
        # Unless every possible value is known to be a concrete type, the value may be e.g.
        # `Union{}` or not a type at all at runtime even if we have isprimitivetype(ty).
        ty = known_concrete_types(instanceof_tfunc(argtypes[1]))
        if ty === nothing
            return Union{ErrorException, TypeError}
        end
        xty = widenconst(argtypes[2])
        if !(isprimitivetype(ty) && isprimitivetype(xty))
            return ErrorException
        end

        # fpext, sext_int, zext_int, fptrunc, trunc_int, fptoui, fptosi, uitofp, and sitofp
        # have further restrictions on the allowed types.
        if f === Intrinsics.fpext &&
            !(ty <: CORE_FLOAT_TYPES && xty <: CORE_FLOAT_TYPES && Core.sizeof(ty) > Core.sizeof(xty))
            return ErrorException
        end
        if (f === Intrinsics.sext_int || f === Intrinsics.zext_int) && !(primitive_bitsizeof(ty) > primitive_bitsizeof(xty))
            return ErrorException
        end
        if f === Intrinsics.fptrunc &&
            !(ty <: CORE_FLOAT_TYPES && xty <: CORE_FLOAT_TYPES && Core.sizeof(ty) < Core.sizeof(xty))
            return ErrorException
        end
        if f === Intrinsics.trunc_int && !(primitive_bitsizeof(ty) < primitive_bitsizeof(xty))
            return ErrorException
        end
        if (f === Intrinsics.fptoui || f === Intrinsics.fptosi) && !(xty <: CORE_FLOAT_TYPES)
            return ErrorException
        end
        if (f === Intrinsics.uitofp || f === Intrinsics.sitofp) && !(ty <: CORE_FLOAT_TYPES)
            return ErrorException
        end

        return Union{}
    end

    if f === Intrinsics.have_fma
        ty = known_concrete_types(instanceof_tfunc(argtypes[1]))
        if !(ty !== nothing && isprimitivetype(ty))
            return TypeError
        end
        return Union{}
    end

    if f === Intrinsics.cpu_supports
        argtypes[1] ⊑ Symbol || return TypeError
        return Union{}
    end

    if f === Intrinsics.add_ptr || f === Intrinsics.sub_ptr
        if !(argtypes[1] ⊑ Ptr && argtypes[2] ⊑ UInt)
            return TypeError
        end
        return Union{}
    end

    # The modify operation is an arbitrary user-provided function.
    f === Intrinsics.atomic_pointermodify && return Any

    if (f === Intrinsics.atomic_fence || f === Intrinsics.atomic_pointerref ||
        f === Intrinsics.atomic_pointerset || f === Intrinsics.atomic_pointerswap ||
        f === Intrinsics.atomic_pointerreplace)
        # Invalid orderings throw `ConcurrencyViolationError`, badly-typed arguments
        # `TypeError`, and unsupported element types or sizes, or an invalid syncscope,
        # `ErrorException`.
        return Union{ConcurrencyViolationError, TypeError, ErrorException}
    end

    # The remaining intrinsics are math/bits/comparison intrinsics.
    # All the non-floating point intrinsics work on primitive values of the same type.
    isshift = f === shl_int || f === lshr_int || f === ashr_int
    argtype1 = widenconst(argtypes[1])
    isprimitivetype(argtype1) || return ErrorException
    f === bswap_int && primitive_bitsizeof(argtype1) % 16 != 0 && return ErrorException
    if contains_is(_FLOAT_INTRINSICS, f)
        argtype1 <: CORE_FLOAT_TYPES || return ErrorException
    end

    for i = 2:length(argtypes)
        argtype = widenconst(argtypes[i])
        if isshift ? !isprimitivetype(argtype) : argtype !== argtype1
            return ErrorException
        end
    end
    return Union{}
end

function intrinsic_nothrow(f::IntrinsicFunction, argtypes::Vector{Any})
    return intrinsic_exct(SimpleInferenceLattice.instance, f, argtypes) === Union{}
end

function _is_effect_free_infer(f::IntrinsicFunction)
     return !(f === Intrinsics.pointerset ||
              f === Intrinsics.atomic_pointerref ||
              f === Intrinsics.atomic_pointerset ||
              f === Intrinsics.atomic_pointerswap ||
              # f === Intrinsics.atomic_pointermodify ||
              f === Intrinsics.atomic_pointerreplace ||
              f === Intrinsics.atomic_fence)
end

# whether `f` is pure for inference
function is_pure_intrinsic_infer(f::IntrinsicFunction, is_effect_free::Union{Nothing,Bool}=nothing)
    if is_effect_free === nothing
        is_effect_free = _is_effect_free_infer(f)
    end
    return is_effect_free && !(
            f === Intrinsics.llvmcall ||              # can do arbitrary things
            f === Intrinsics.atomic_pointermodify ||  # can do arbitrary things
            f === Intrinsics.pointerref ||            # this one is volatile
            f === Intrinsics.sqrt_llvm_fast ||        # this one may differ at runtime (by a few ulps)
            f === Intrinsics.have_fma ||              # this one depends on the runtime environment
            f === Intrinsics.cpu_supports ||          # this one depends on the runtime environment
            f === Intrinsics.cglobal)                 # cglobal lookup answer changes at runtime
end

function intrinsic_effects(f::IntrinsicFunction, argtypes::Vector{Any})
    if f === Intrinsics.llvmcall
        # llvmcall can do arbitrary things
        return Effects()
    elseif f === atomic_pointermodify
        # atomic_pointermodify has memory effects, plus any effects from the ModifyOpInfo
        return Effects()
    end
    is_effect_free = _is_effect_free_infer(f)
    effect_free = is_effect_free ? ALWAYS_TRUE : ALWAYS_FALSE
    if ((is_pure_intrinsic_infer(f, is_effect_free) && !contains_is(_INCONSISTENT_INTRINSICS, f)) ||
        f === Intrinsics.pointerset || f === Intrinsics.atomic_pointerset || f === Intrinsics.atomic_fence)
        consistent = ALWAYS_TRUE
    else
        consistent = ALWAYS_FALSE
    end
    nothrow = intrinsic_nothrow(f, argtypes)
    inaccessiblememonly = is_effect_free && !(f === Intrinsics.pointerref) ? ALWAYS_TRUE : ALWAYS_FALSE
    return Effects(EFFECTS_TOTAL; consistent, effect_free, nothrow, inaccessiblememonly)
end

# TODO: this function is a very buggy and poor model of the return_type function
# since abstract_call_gf_by_type is a very inaccurate model of _method and of typeinf_type,
# while this assumes that it is an absolutely precise and accurate and exact model of both
function return_type_tfunc(interp::AbstractInterpreter, argtypes::Vector{Any}, si::StmtInfo, sv::AbsIntState)
    UNKNOWN = CallMeta(Type, Any, Effects(EFFECTS_THROWS; nortcall=false), NoCallInfo())
    if !(2 <= length(argtypes) <= 3)
        return Future(UNKNOWN)
    end

    tt = widenslotwrapper(argtypes[end])
    if !isa(tt, Const) && !(isType(tt) && !has_free_typevars(tt))
        return Future(UNKNOWN)
    end

    af_argtype = isa(tt, Const) ? tt.val : type_parameter(tt)
    if !isa(af_argtype, DataType) || !(af_argtype <: Tuple)
        return Future(UNKNOWN)
    end

    if length(argtypes) == 3
        aft = widenslotwrapper(argtypes[2])
        argtypes_vec = Any[aft, af_argtype.parameters...]
    else
        argtypes_vec = Any[af_argtype.parameters...]
        isempty(argtypes_vec) && push!(argtypes_vec, Union{})
        aft = argtypes_vec[1]
        # e.g. `return_type(Tuple{Vararg{Any}})`: there is no function type to model
        isvarargtype(aft) && return Future(UNKNOWN)
    end
    # effects are not an issue if we know this statement will get removed, but if it does not get removed,
    # then this could be recursively re-entering inference (via concrete-eval), which will not terminate
    RT_CALL_EFFECTS = Effects(EFFECTS_TOTAL; nortcall=false)

    if isa(aft, PartialOpaque)
        argtypes_vec[1] = aft = widenconst(aft)
    end
    aftw = widenconst(aft)
    if hasintersect(aftw, Core.OpaqueClosure)
        # Match `return_type(::OpaqueClosure, ::DataType)`: observe the return type
        # declared by the OC type without inspecting the opaque closure source.
        uaft = unwrap_unionall(aftw)
        if isa(uaft, DataType) && aftw <: Core.OpaqueClosure
            ocargt = rewrap_unionall(uaft.parameters[1], aftw)
            if !hasintersect(af_argtype, ocargt)
                return Future(CallMeta(Const(Union{}), Union{}, RT_CALL_EFFECTS, NoCallInfo()))
            end
            ocrt = rewrap_unionall(uaft.parameters[2], aftw)
            if aftw isa DataType
                return Future(CallMeta(Const(ocrt), Union{}, RT_CALL_EFFECTS, NoCallInfo()))
            else
                return Future(CallMeta(Type{<:ocrt}, Union{}, RT_CALL_EFFECTS, NoCallInfo()))
            end
        end
    end
    if !(isa(aft, Const) || (isType(aft) && !has_free_typevars(aft)) ||
         (isconcretetype(aft) && !(aft <: Builtin) && !iskindtype(aft)))
        return Future(UNKNOWN)
    end

    if contains_is(argtypes_vec, Union{})
        return Future(CallMeta(Const(Union{}), Union{}, RT_CALL_EFFECTS, NoCallInfo()))
    end

    # Run the abstract_call without restricting abstract call
    # sites. Otherwise, our behavior model of abstract_call
    # below will be wrong.
    old_restrict = isa(sv, InferenceState) && sv.restrict_abstract_call_sites
    if isa(sv, InferenceState)
        sv.restrict_abstract_call_sites = false
    end
    # TODO: Could pass vtypes here to enable Conditional/MustAlias refinements
    # in return_type inference. Currently passing `nothing` which means any
    # slot-dependent refinements will be widened. This is conservative but
    # may miss some precision opportunities.
    call = abstract_call(interp, ArgInfo(nothing, argtypes_vec), si, nothing, sv, #=max_methods=#-1)
    input_known = isa(tt, Const) || isconstType(tt)
    return Future{CallMeta}(call, interp, sv) do call, _, sv
        if isa(sv, InferenceState)
            sv.restrict_abstract_call_sites = old_restrict
        end
        info = MethodResultPure(ReturnTypeCallInfo(call.info))
        rt = widenslotwrapper(call.rt)
        if isa(rt, Const)
            # output was computed to be constant
            return CallMeta(Const(typeof(rt.val)), Union{}, RT_CALL_EFFECTS, info)
        end
        rt = widenconst(rt)
        if rt === Bottom || (isconcretetype(rt) && !iskindtype(rt))
            # output cannot be improved so it is known for certain
            return CallMeta(Const(rt), Union{}, RT_CALL_EFFECTS, info)
        elseif isa(sv, InferenceState) && !isempty(sv.pclimitations)
            # conservatively express uncertainty of this result
            # in two ways: both as being a subtype of this, and
            # because of LimitedAccuracy causes
            return CallMeta(Type{<:rt}, Union{}, RT_CALL_EFFECTS, info)
        elseif input_known
            # input arguments were known for certain
            # XXX: this doesn't imply we know anything about rt
            return CallMeta(Const(rt), Union{}, RT_CALL_EFFECTS, info)
        elseif isTypeEq(rt)
            return CallMeta(Type{rt}, Union{}, RT_CALL_EFFECTS, info)
        else
            return CallMeta(Type{<:rt}, Union{}, RT_CALL_EFFECTS, info)
        end
    end
end

# a simplified model of abstract_call_gf_by_type for applicable
function abstract_applicable(interp::AbstractInterpreter, argtypes::Vector{Any}, sv::AbsIntState)
    length(argtypes) < 2 && return Future(CallMeta(Bottom, ArgumentError, EFFECTS_THROWS, NoCallInfo()))
    isvarargtype(argtypes[2]) && return Future(CallMeta(Bool, ArgumentError, EFFECTS_THROWS, NoCallInfo()))
    argtypes = argtypes[2:end]
    atype = argtypes_to_type(argtypes)
    info = NoCallInfo()
    if atype === Union{}
        rt = Union{} # accidentally unreachable code
    else
        max_methods = get_max_methods(interp, max_methods_callee(singleton_type(argtypes[1]), argtypes), sv)
        matches = find_method_matches(interp, argtypes, atype; max_methods)
        if isa(matches, FailedMethodMatch)
            rt = Bool # too many matches to analyze
        else
            (; valid_worlds, applicable) = matches
            update_valid_age!(sv, get_inference_world(interp), valid_worlds)
            napplicable = length(applicable)
            if napplicable == 0
                rt = Const(false) # never any matches
            elseif !fully_covering(matches) || any_ambig(matches)
                # Account for the fact that we may encounter a MethodError with a non-covered or ambiguous signature.
                rt = Bool
            else
                rt = Const(true) # has applicable matches
            end
            if rt !== Bool
                info = VirtualMethodMatchInfo(matches.info)
            end
        end
    end
    return Future(CallMeta(rt, Union{}, EFFECTS_TOTAL, info))
end
add_tfunc(applicable, 1, INT_INF, @nospecs((𝕃::AbstractLattice, f, args...)->Bool), 40)

# a simplified model of abstract_invoke for Core._hasmethod
function _hasmethod_tfunc(interp::AbstractInterpreter, argtypes::Vector{Any}, sv::AbsIntState)
    if length(argtypes) == 3 && !isvarargtype(argtypes[3])
        ft′ = argtype_by_index(argtypes, 2)
        ft = widenconst(ft′)
        ft === Bottom && return CallMeta(Bool, Any, EFFECTS_THROWS, NoCallInfo())
        typeidx = 3
    elseif length(argtypes) == 2 && !isvarargtype(argtypes[2])
        ft = nothing
        typeidx = 2
    else
        return CallMeta(Any, Any, Effects(), NoCallInfo())
    end
    typeargt = argtype_by_index(argtypes, typeidx)
    typeinfo = instanceof_tfunc(typeargt)
    candidates = typeinfo.types
    # never a type object (or unreachable)
    candidates === nothing && return CallMeta(Bool, Any, EFFECTS_THROWS, NoCallInfo())
    # The raw signature type (e.g. `Tuple{F, Box{Union{}}}` has no instances, but may have methods).
    # It must be exact unconditionally: a value that is not a type makes `Core._hasmethod(f, t)`
    # throw, but `Core._hasmethod(tt)` return `false`. The same holds for a value that does not have
    # the form of `types` checked below, which is known only if it is that object or a `DataType`:
    # e.g. a value of type `Type{Tuple{Int}}` may be a `Union` or `UnionAll` rep that is only `==`
    # to `Tuple{Int}` (#61323).
    types = known_exact_type(typeinfo)
    types === nothing && return CallMeta(Bool, Any, Effects(), NoCallInfo())
    (isa(typeargt, Const) || widenconst(typeargt) <: DataType) || return CallMeta(Bool, Any, Effects(), NoCallInfo())
    unwrapped = unwrap_unionall(types)
    if !(unwrapped isa DataType && unwrapped.name === Tuple.name)
        # `Core._hasmethod(tt)` returns `false`, and `Core._hasmethod(f, t)` throws, except for
        # another `DataType` `t`, with whose parameters it looks up a method
        ft !== nothing && unwrapped isa DataType && return CallMeta(Bool, Any, Effects(), NoCallInfo())
        return CallMeta(Bool, Any, EFFECTS_THROWS, NoCallInfo())
    end
    if ft !== nothing
        isdispatchelem(ft) || return CallMeta(Bool, Any, Effects(), NoCallInfo()) # check that we might not have a subtype of `ft` at runtime, before doing supertype lookup below
        types = rewrap_unionall(Tuple{ft, unwrapped.parameters...}, types)::Type
    end
    match, valid_worlds = findsup(types, method_table(interp))
    update_valid_age!(sv, get_inference_world(interp), valid_worlds)
    if match === nothing
        rt = Const(false)
        vresults = MethodLookupResult(Any[], valid_worlds, true)
        mt = Core.methodtable
        vinfo = MethodMatchInfo(vresults, mt, types, false) # XXX: this should actually be an info with invoke-type edge
    else
        rt = Const(true)
        vinfo = InvokeCallInfo(nothing, match, nothing, types)
    end
    info = VirtualMethodMatchInfo(vinfo)
    return CallMeta(rt, Union{}, EFFECTS_TOTAL, info)
end

# N.B.: typename maps type equivalence classes to a single value
function typename_static(@nospecialize(t))
    t isa Const && return _typename(t.val)
    t isa Conditional && return Bool.name
    t = unwrap_unionall(widenconst(t))
    return isType(t) ? _typename(type_parameter(t)) : Core.TypeName
end

function global_order_exct(@nospecialize(o), loading::Bool, storing::Bool)
    if !(o isa Const)
        if o === Symbol
            return ConcurrencyViolationError
        elseif !hasintersect(o, Symbol)
            return TypeError
        else
            return Union{ConcurrencyViolationError, TypeError}
        end
    end
    sym = o.val
    if sym isa Symbol
        order = get_atomic_order(sym, loading, storing)
        if order !== MEMORY_ORDER_INVALID && order !== MEMORY_ORDER_NOTATOMIC
            return Union{}
        else
            return ConcurrencyViolationError
        end
    else
        return TypeError
    end
end

@nospecs function get_binding_type_nothrow(𝕃::AbstractLattice, M, s)
    ⊑ = partialorder(𝕃)
    return M ⊑ Module && s ⊑ Symbol
end

add_tfunc(getglobal, 2, 3, @nospecs((𝕃::AbstractLattice, args...)->Any), 1)
add_tfunc(setglobal!, 3, 4, @nospecs((𝕃::AbstractLattice, args...)->Any), 3)
add_tfunc(swapglobal!, 3, 4, @nospecs((𝕃::AbstractLattice, args...)->Any), 3)
add_tfunc(modifyglobal!, 4, 5, @nospecs((𝕃::AbstractLattice, args...)->Any), 3)
add_tfunc(replaceglobal!, 4, 6, @nospecs((𝕃::AbstractLattice, args...)->Any), 3)
add_tfunc(setglobalonce!, 3, 5, @nospecs((𝕃::AbstractLattice, args...)->Bool), 3)
@nospecs function getglobal_partition_tfunc(𝕃::AbstractLattice, gr, partition, order)
    isa(partition, Const) || return Any
    p = partition.val
    isa(p, Core.BindingPartition) || return Any
    return partition_rt(p)
end
add_tfunc(Core.getglobal_partition, 3, 3, getglobal_partition_tfunc, 0)
# as for `modifyglobal!`, the result is modeled by `abstract_modifyop!` instead
add_tfunc(Core.modifyglobal_partition, 3, 4, @nospecs((𝕃::AbstractLattice, args...)->Any), 3)
add_tfunc(Core.setglobal_partition, 2, 3, @nospecs((𝕃::AbstractLattice, args...)->Any), 3)
add_tfunc(Core.swapglobal_partition, 2, 3, @nospecs((𝕃::AbstractLattice, args...)->Any), 3)
add_tfunc(Core.replaceglobal_partition, 3, 5, @nospecs((𝕃::AbstractLattice, args...)->Any), 3)
add_tfunc(Core.setglobalonce_partition, 2, 4, @nospecs((𝕃::AbstractLattice, args...)->Bool), 3)
add_tfunc(Core.isdefinedglobal_partition, 2, 2, @nospecs((𝕃::AbstractLattice, args...)->Bool), 1)
add_tfunc(Core.depwarn_binding, 1, 1, @nospecs((𝕃::AbstractLattice, args...)->Nothing), 1)
add_tfunc(Core.get_binding_type, 2, 2, @nospecs((𝕃::AbstractLattice, args...)->Type), 0)

@nospecs function task_result_type_tfunc(𝕃::AbstractLattice, T)
    hasintersect(widenconst(T), Task) || return Union{}
    if T isa PartialTask
        # fetch_type is widened at construction, but re-widen defensively since
        # PartialTask objects also arrive from cached (serialized) rettype_const
        # and from external AbstractInterpreters
        return Const(widenconst(T.fetch_type))
    end
    return Type
end
add_tfunc(Core.task_result_type, 1, 1, task_result_type_tfunc, 0)

# foreigncall
# ===========

# N.B. the `abstract_eval` callback below allows us to use these queries
# both during abstract interpret and optimization

function foreigncall_effects(@nospecialize(abstract_eval), ::Expr)
    # `:foreigncall` can potentially perform all sorts of operations, including calling
    # overlay methods, but the `:foreigncall` itself is not dispatched, and there is no
    # concern that the method calls that potentially occur within the `:foreigncall` will
    # be executed using the wrong method table due to concrete evaluation, so using
    # `EFFECTS_UNKNOWN` here and not tainting with `:nonoverlayed` is fine
    return EFFECTS_UNKNOWN
end
