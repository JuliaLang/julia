# This file is a part of Julia. License is MIT: https://julialang.org/license

#############
# constants #
#############

"""
    @nospecs def

Add `@nospecialize` annotation to non-annotated arguments of `def`.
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
const DATATYPE_FLAGS_FIELDINDEX = fieldindex(DataType, :flags)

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

# the inverse of typeof_tfunc
# returns (type, isexact, isconcrete, istype)
# if isexact is false, the actual runtime type may (will) be a subtype of t
# if isconcrete is true, the actual runtime type is definitely concrete (unreachable if not valid as a typeof)
# if istype is true, the actual runtime value will definitely be a type (e.g. this is false for Union{Type{Int}, Int})
function instanceof_tfunc(@nospecialize(t), astag::Bool=false, @nospecialize(troot = t))
    if isa(t, Const)
        if isa(t.val, Type) && valid_as_lattice(t.val, astag)
            return t.val, true, isconcretetype(t.val), true
        end
        return Bottom, true, false, false # runtime throws on non-Type
    end
    t = widenconst(t)
    troot = widenconst(troot)
    if t === Bottom
        return Bottom, true, true, false # runtime unreachable
    elseif t === typeof(Bottom) || !hasintersect(t, Type)
        return Bottom, true, false, false # literal Bottom or non-Type
    elseif isTypeEgal(t)
        # the value is exactly (`===`) the closed type `tp`
        tp = type_parameter(t)
        valid_as_lattice(tp, astag) || return Bottom, true, false, false # runtime unreachable / throws on non-Type
        return tp, true, isconcretetype(tp), true
    elseif isTypeEq(t)
        tp = type_parameter(t)
        valid_as_lattice(tp, astag) || return Bottom, true, false, false # runtime unreachable / throws on non-Type
        if troot isa UnionAll && has_free_typevars(tp)
            # The diagonal rule does not apply to the `TypeVar`s inside of `Type`: `t::Type{Tuple{T,T}}`
            # can be `Tuple{Any,Any}`. Replace them by their upper bounds, unless they also occur in
            # an invariant parameter of `tp`. The actual type can be any subtype of the result.
            tp′ = rewrap_argtype(tp, troot)
            if tp′ !== rewrap_unionall(tp, troot)
                # In a `Union` of `Type`s, a replaced variable can be in a lower bound in another part
                return has_typevar_in(troot, IN_LOWER_BOUND) ? Any : tp′, false, false, true
            end
        end
        return tp, !has_free_typevars(tp), isconcretetype(tp), true
    elseif isa(t, UnionAll)
        t′ = unwrap_unionall(t)
        t′′, isexact, isconcrete, istype = instanceof_tfunc(t′, astag, rewrap_unionall(t, troot))
        tr = rewrap_unionall(t′′, t)
        if t′′ isa DataType && t′′.name !== Tuple.name && !has_free_typevars(tr)
            # a real instance must be within the declared bounds of the type,
            # so we can intersect with the original wrapper.
            tr = typeintersect(tr, t′′.name.wrapper)
            isconcrete = !isabstracttype(t′′)
            if tr === Union{}
                # runtime unreachable (our inference Type{T} where S is
                # uninhabited with any runtime T that exists)
                isexact = true
            end
        end
        # If this is a NamedTuple type with known names but an unknown tuple type
        # parameter, use the length of the names to constrain the tuple type.
        if t′′ isa DataType && t′′.name === _NAMEDTUPLE_NAME && t′′.parameters[1] isa Tuple && has_free_typevars(t′′)
            names = t′′.parameters[1]::Tuple
            n = length(names)
            nt_bound = NamedTuple{names, T} where T<:NTuple{n, Any}
            tr = typeintersect(tr, nt_bound)
        end
        return tr, isexact, isconcrete, istype
    elseif isa(t, Union)
        ta, isexact_a, isconcrete_a, istype_a = instanceof_tfunc(unwraptv(t.a), astag, troot)
        tb, isexact_b, isconcrete_b, istype_b = instanceof_tfunc(unwraptv(t.b), astag, troot)
        isconcrete = isconcrete_a && isconcrete_b
        istype = istype_a && istype_b
        # most users already handle the Union case, so here we assume that
        # `isexact` only cares about the answers where there's actually a Type
        # (and assuming other cases causing runtime errors)
        ta === Union{} && return tb, isexact_b, isconcrete, istype
        tb === Union{} && return ta, isexact_a, isconcrete, istype
        return Union{ta, tb}, false, isconcrete, istype # at runtime, will be exactly one of these
    end
    return Any, false, false, false
end

# IntrinsicFunction
# =================

# conversion
# ----------

# The LLVM address space of the pointer type `t`, or -1 if `t` is not a pointer type, or
# `nothing` if the address space is not known
function bitcast_addrspace(@nospecialize(t))
    t <: Ptr && return Int64(0)
    t <: Core.LLVMPtr || return Int64(-1)
    as = (unwrap_unionall(t)::DataType).parameters[2]
    isa(as, TypeVar) && return nothing
    return isa(as, Union{Int32,Int64}) ? Int64(as) : Int64(-1)
end

# Whether the address spaces of the primitive types `to` and `from` allow a `bitcast`, or
# `nothing` if this is not known. A pointer in one of the address spaces of the GC (10 to 13)
# is not an integer in LLVM, and only a few address space casts are valid for it.
# Keep this in sync with `bitcast_addrspaces_valid` in src/julia_internal.h.
function bitcast_addrspaces_valid(@nospecialize(to), @nospecialize(from))
    (to <: Core.LLVMPtr || from <: Core.LLVMPtr) || return true # fast path
    to_as, from_as = bitcast_addrspace(to), bitcast_addrspace(from)
    (to_as === nothing || from_as === nothing) && return nothing
    to_gc, from_gc = 10 <= to_as <= 13, 10 <= from_as <= 13
    (to_as == from_as || !(to_gc || from_gc)) && return true
    return from_as == 0 || (from_as == 10 && (to_as == 11 || to_as == 12))
end

@nospecs bitcast_tfunc(𝕃::AbstractLattice, t, x) = bitcast_tfunc(widenlattice(𝕃), t, x)
@nospecs function bitcast_tfunc(::JLTypeLattice, t, x)
    ty = instanceof_tfunc(t, true)[1]
    xty = widenconst(x)
    if isprimitivetype(ty) && isprimitivetype(xty) && bitcast_addrspaces_valid(ty, xty) === false
        return Bottom
    end
    return ty
end
@nospecs conversion_tfunc(𝕃::AbstractLattice, t, x) = conversion_tfunc(widenlattice(𝕃), t, x)
@nospecs conversion_tfunc(::JLTypeLattice, t, x) = instanceof_tfunc(t, true)[1]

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
add_tfunc(fma_float, 3, 3, math_tfunc, 4)
add_tfunc(muladd_float, 3, 3, math_tfunc, 4)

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
    return instanceof_tfunc(rt)[1]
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
            elseif !isvatuple(a1) && isbitstype(fieldtype(a1, idx))
                return Const(true) # a field of bits type is always defined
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
    t, exact, isconcrete = instanceof_tfunc(x, false)
    if t === Bottom
        # x must be an instance (not a Type) or is the Bottom type object
        x = widenconst(x)
        return !hasintersect(x, Type)
    end
    xw = widenconst(x)
    isType(xw) && !isegalType(xw) && return false
    x = unwrap_unionall(t)
    # instances are variable-sized, so the type itself has no definite size
    x === Core.CancellationTokenSource && return false
    x === Core.WaitEntryN && return false
    if isconcrete
        if isa(x, DataType) && x.layout != C_NULL
            # there's just a few concrete types with an opaque layout
            (datatype_nfields(x) == 0 && !datatype_pointerfree(x)) && return false
        end
        return true # these must always have a size of these
    end
    exact || return false # Could always be the type Bottom at runtime, for example, which throws
    t === DataType && return true # DataType itself has a size
    if isa(x, Union)
        isinline = uniontype_layout(x)[1]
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
    t, exact = instanceof_tfunc(x, false)
    xw = widenconst(x)
    # x must be an instance (not a Type) or is the Bottom type object
    t === Bottom && return isprimitivetype(xw)
    isType(xw) && !isconstType(xw) && return false
    return exact && isa(t, DataType) && isprimitivetype(t)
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
    t, exact = instanceof_tfunc(x, false)
    if t !== Bottom
        # The value corresponding to `x` at runtime could be a type.
        # Normalize the query to ask about that type.
        x = unwrap_unionall(t)
        if exact && isa(x, Union)
            isinline = uniontype_layout(x)[1]
            return isinline ? Const(Int(Core.sizeof(x))) : Bottom
        end
        isa(x, DataType) || return Int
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
    t, exact = instanceof_tfunc(x, false)
    if t === Bottom
        x = widenconst(x)
    else
        # the argument is the type `t` itself, or a value that throws
        exact || return Int
        x = t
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
    if isegalType(t)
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
    t = instanceof_tfunc(t, true)[1]
    t === Any && return v
    return tmeet(𝕃, v, t)
end
add_tfunc(typeassert, 2, 2, typeassert_tfunc, 4)

@nospecs function typeassert_nothrow(𝕃::AbstractLattice, v, t)
    ⊑ = partialorder(𝕃)
    # ty, exact = instanceof_tfunc(t, true)
    # return exact && v ⊑ ty
    if (isType(t) && !has_free_typevars(t) && v ⊑ type_parameter(t)) ||
        (isa(t, Const) && isa(t.val, Type) && v ⊑ t.val)
        return true
    end
    return false
end

@nospecs function isa_tfunc(𝕃::AbstractLattice, v, tt)
    t, isexact = instanceof_tfunc(tt, true)
    if t === Bottom
        # check if t could be equivalent to typeof(Bottom), since that's valid in `isa`, but the set of `v` is empty
        # if `t` cannot have instances, it's also invalid on the RHS of isa
        hasintersect(widenconst(tt), Type) || return Union{}
        return Const(false)
    end
    if !has_free_typevars(t)
        if ⊑(𝕃, v, t)
            if isexact && isnotbrokensubtype(v, t)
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
    a′, isexact_a = instanceof_tfunc(a, false)
    b, isexact_b = instanceof_tfunc(b, false)
    if !has_free_typevars(a′) && !has_free_typevars(b)
        if a′ <: b
            if isexact_b || a′ === Bottom
                return Const(true)
            end
        elseif isexact_a || (b !== Bottom && !hasintersect(a′, b))
            # `a` may still be `Union{}`, which is a subtype of every `b`
            hasintersect(widenconst(a), Core.TypeofBottom) || return Const(false)
        end
    end
    return Bool
end
add_tfunc(<:, 2, 2, subtype_tfunc, 10)

@nospecs function subtype_nothrow(𝕃::AbstractLattice, lty, rty)
    ⊑ = partialorder(𝕃)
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

# whether the field of `s00` named by `name` may be `@atomic`
@nospecs function getfield_may_be_atomic(s00, name)
    s = unwrap_unionall(widenconst(s00))
    if isa(s, Union)
        return getfield_may_be_atomic(rewrap_unionall(s.a, s00), name) ||
               getfield_may_be_atomic(rewrap_unionall(s.b, s00), name)
    elseif isa(s, Core.TypeEgal)
        s = typeof(type_parameter(s)) # the only instance is the parameter
    end
    isa(s, DataType) && !isabstracttype(s) || return true
    s.name.atomicfields === C_NULL && return false
    isa(name, Const) || return true
    field = try_compute_fieldidx(s, name.val)
    return field !== nothing && isfieldatomic(s, field)
end

function getfield_nothrow(𝕃::AbstractLattice, argtypes::Vector{Any}, boundscheck::Symbol=getfield_boundscheck(argtypes))
    boundscheck === :unsafe && return false
    ordering = Const(:not_atomic)
    explicit_ordering = false
    if length(argtypes) == 3
        isvarargtype(argtypes[3]) && return false
        if widenconst(argtypes[3]) !== Bool
            ordering = argtypes[3]
            explicit_ordering = true
        end
    elseif length(argtypes) == 4
        ordering = argtypes[3]
        explicit_ordering = true
    elseif length(argtypes) ≠ 2
        return false
    end
    isa(ordering, Const) || return false
    ordering = ordering.val
    isa(ordering, Symbol) || return false
    if ordering !== :not_atomic # TODO: this is assuming not atomic
        return false
    end
    # an explicit `:not_atomic` order throws for an `@atomic` field
    explicit_ordering && getfield_may_be_atomic(argtypes[1], argtypes[2]) && return false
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
    elseif isa(s, Core.TypeEgal)
        s = typeof(type_parameter(s)) # the only instance is the parameter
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
        field <= datatype_min_ninitialized(s) && return true
        # `try_compute_fieldidx` already check for field index bound.
        # N.B. `fieldtype(s0, field)` can be the upper bound of a type variable that is `Union{}` at runtime
        !isvatuple(s) && isbitstype(fieldtype(s, field)) && return true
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
            # the current value of a field says nothing about whether it may be written, or
            # with which values, so `setfield!` is left to the type-level checks
            if !setfield
                r = _getfield_tfunc_const(sv, name)
                r !== nothing && return r
            end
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
        if setfield
            # of all kinds of type objects, only `DataType` is mutable, so a write throws
            # unless the type object may be a `DataType`, and is otherwise checked against
            # the declared field types of `DataType`, not against the current field values
            # that the refinements below are derived from
            hasintersect(s00, DataType) || return Bottom
            return _getfield_tfunc(𝕃, DataType, name, setfield)
        end
        if isconstType(s)
            sv = type_parameter(s)
            if isa(name, Const)
                r = _getfield_tfunc_const(sv, name)
                r !== nothing && return r
            end
            s = typeof(sv)
        else
            # the value may be any type that is `==` to `sv`, which includes types of other
            # kinds (#61323), so merge the fields of all kinds that are possible
            # (cf. `typeeq_kind_mask`), except for `Bottom === Union{}`, which has no fields
            sv = type_parameter(s)
            nv = isa(sv, DataType) && isa(name, Const) ? _getfield_fieldindex(DataType, name) : nothing
            if nv === DATATYPE_NAME_FIELDINDEX
                # `DataType`s that are `==` have the same name.
                # N.B. This only works for fields that do not depend on type
                # parameters (which we do not know here).
                rt = Const((sv::DataType).name)
            elseif nv === DATATYPE_SUPER_FIELDINDEX &&
                   # read without forcing: on a deferred instantiation whose slot
                   # is still unset the modeled `getfield` throws, so no precision
                   # is lost by falling through (see issue #61347)
                   isdefined(sv, :super) &&
                   (svsuper = getfield(sv::DataType, :super); !has_free_typevars(svsuper))
                # the `.super`s of `==`-equal `DataType`s are `==`-equal (if not egal)
                rt = Type{svsuper}
            else
                rt = _getfield_tfunc(𝕃, DataType, name, setfield)
            end
            rt = tmerge(rt, _getfield_tfunc(𝕃, UnionAll, name, setfield))
            if !isa(sv, DataType)
                # conservatively assume that all kinds are possible
                rt = tmerge(rt, _getfield_tfunc(𝕃, Union, name, setfield))
                rt = tmerge(rt, _getfield_tfunc(𝕃, TypeEq, name, setfield))
                rt = tmerge(rt, _getfield_tfunc(𝕃, Core.TypeEgal, name, setfield))
            elseif sv.name === Tuple.name
                # of all `DataType`s, only tuples may be `==` to a `Union`, since they are
                # covariant
                rt = tmerge(rt, _getfield_tfunc(𝕃, Union, name, setfield))
            elseif sv === Core.TypeofBottom
                # `Type{TypeofBottom} == Type{Type{Union{}}}` (and the latter is normalized
                # to the former), so the value may also be the `TypeEq` `Type{Union{}}`.
                # (N.B. this is one more layer than the `Type{Union{}}` that `isconstType`
                # handles above.)
                rt = tmerge(rt, _getfield_tfunc(𝕃, Core.TypeEgal{Type{Union{}}}, name, setfield))
            end
            return rt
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
                t = tmerge(t, rewrap_fieldtype(_ft, s00))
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
        valid_as_lattice(R, true) || return Bottom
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
    return rewrap_fieldtype(R, s00)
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
        v_expected = fieldtype(s, field)
        has_free_typevars(v_expected) && return false # only bounds of the type are known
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
    return instanceof_tfunc(apply_type_tfunc(𝕃, Any[PT, T, T]), true)[1]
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
    return instanceof_tfunc(apply_type_tfunc(𝕃, Any[PT, T]), true)[1]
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

# The result for an argument that is known up to `===`, or `Bottom` if `fieldtype` throws
function fieldtype_const(@nospecialize(s), name::Const)
    try
        return Const(fieldtype(s, name.val))
    catch ex
        ex isa InterruptException && rethrow()
        return Bottom
    end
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

    s, exact = instanceof_tfunc(s0, false)
    s === Bottom && return false # always
    egal = isa(s0, Const) || fieldtype_egal_lattice(s0)
    return exact && egal && fieldtype_const(s, name) !== Bottom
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

    s, exact = instanceof_tfunc(s0, false)
    s === Bottom && return Bottom
    # `exact` from a `Type{X}` element still admits `==`-equal but non-egal reps
    # of `X`, whose `fieldtype` results are only `==`-equal to the stored type;
    # the `Const` folds below additionally require a constant argument value (#61323)
    egal = isa(s0, Const) || isconstType(widenconst(s0))
    exact && egal && isa(name, Const) && return fieldtype_const(s, name)
    return _fieldtype_tfunc(𝕃, s, name, exact, egal)
end

# A variable of `s` can be diagonal in the type `ft` of a field, e.g. `Tuple{T,T}`, although it is
# not in `s`. Other types that are `==` to `s` or a subtype of it can then have a field type that
# is not a subtype of the rewrapped `ft`, e.g. `Tuple{Any,Any}`.
function widen_diagonal_fieldtype(@nospecialize(ft), @nospecialize(s))
    return isa(s, UnionAll) && has_free_typevars(ft) ? widen_diagonal(ft, s) : ft
end

# `egal` must be true only if `s` is the type of a runtime value (a canonical
# tag, whose stored field types are interned) or the constant value of a
# `fieldtype` argument; a merely `==`-certain `fieldtype` argument yields field
# types that are `==` but not necessarily `===` the stored ones (#61323), and a
# `===`-certain one can yield field types with other `TypeVar`s (see `isconstType`).
@nospecs function _fieldtype_tfunc(𝕃::AbstractLattice, s, name, exact::Bool, egal::Bool)
    exact = exact && !has_free_typevars(s)
    u = unwrap_unionall(s)
    if isa(u, Union)
        # `fieldtype` simplifies and rewraps the `Union` of the members' field types, not each of
        # them as done here, so the results are only `==`.
        ta0 = _fieldtype_tfunc(𝕃, rewrap_unionall(u.a, s), name, exact, false)
        tb0 = _fieldtype_tfunc(𝕃, rewrap_unionall(u.b, s), name, exact, false)
        ta0 === Bottom && return tb0
        tb0 === Bottom && return ta0
        ta, exacta, _, istypea = instanceof_tfunc(ta0, false)
        tb, exactb, _, istypeb = instanceof_tfunc(tb0, false)
        # Unless `name` is constant, `ta0` and `tb0` merge the types of all fields. They may
        # then be for different fields, and a member may not have the field at all.
        samefield = isa(name, Const)
        if samefield || (exacta && exactb)
            ta0 ⊑ tb0 && return tb0
            tb0 ⊑ ta0 && return ta0
        end
        if samefield && exact && exacta && exactb
            return Type{Union{ta, tb}}
        end
        if istypea && istypeb
            return Type{<:Union{ta, tb}}
        end
        return Any
    end
    # the sole instance of `TypeEgal{T}` is `T`, a value whose type is a canonical tag
    isTypeEgal(u) && return _fieldtype_tfunc(𝕃, typeof(type_parameter(u)), name, true, true)
    isType(u) && return Bottom # type objects have no fields
    u isa DataType || return Any
    if isabstracttype(u)
        # Abstract types have no fields
        exact && return Bottom
        # Type{...} without free typevars has no subtypes, so it is actually
        # exact, even if `exact` is false.
        isType(u) && !has_free_typevars(type_parameter(u)) && return Bottom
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
            if !egal
                wft1 = widen_diagonal_fieldtype(ft1, s)
                exactft1 &= wft1 === ft1
                ft1 = wft1
            end
            ft1 = rewrap_unionall(ft1, s)
            if exactft1
                # `fieldtype` returns exactly (`===`) the stored type, but only
                # a constant argument pins which stored rep is returned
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
    if !egal
        wft = widen_diagonal_fieldtype(ft, s)
        exactft &= wft === ft
        ft = wft
    end
    ft = rewrap_unionall(ft, s)
    if exactft
        # only a constant argument pins the stored rep (see above)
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
    isTypeEgal(ai) && return Core.TypeEgal{TypeEq{type_parameter(ai)}}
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

# like `TypeEq`, but only type values (open or closed) are valid parameters
function typeegal_apply_type_nothrow(𝕃::AbstractLattice, argtypes::Vector{Any})
    length(argtypes) == 2 || return false
    ai = widenslotwrapper(widenconditional(argtypes[2]))
    if isa(ai, Const)
        return isa(ai.val, Type)
    end
    isTypeEgal(ai) && return true
    # for any other parameter we cannot rule out non-types
    return false
end

function typeegal_apply_type_tfunc(𝕃::AbstractLattice, argtypes::Vector{Any})
    length(argtypes) == 2 || return Bottom
    ai = widenslotwrapper(argtypes[2])
    if isa(ai, Const)
        v = ai.val
        isa(v, Type) || return Bottom
        return Const(Core.apply_type(Core.TypeEgal, v))
    end
    isTypeEgal(ai) && return Core.TypeEgal{ai}
    return Core.TypeEgal
end

# is the type parameter `ai` known up to `==`
function is_known_tparam(@nospecialize(ai))
    ai = widenslotwrapper(ai)
    return isa(ai, Const) || (isTypeEq(ai) && !has_free_typevars(type_parameter(ai)))
end

# Given a valid argument type, can this field rule out a concrete Tuple?
# A nonconcrete type object alone is insufficient: e.g. Tuple{T} where T<:Int
# normalizes to Tuple{Int} when used as a parameter.
function tuple_field_nonconcrete(@nospecialize(t))
    isa(t, Union) && return tuple_field_nonconcrete(t.a) && tuple_field_nonconcrete(t.b)
    isa(t, DataType) && return true # valid_typeof_tparam accepted a non-type value
    isType(t) || return false
    u = unwrap_unionall(type_parameter(t))
    return isa(u, DataType) && isabstracttype(u)
end

# A `Tuple` takes any valid parameter as a field, save `Union{}`; only the last may be a `Vararg`.
function tuple_apply_type_nothrow(argtypes::Vector{Any})
    # `apply_type_tfunc` has already made this type if every parameter is known
    all(i::Int -> is_known_tparam(argtypes[i]), 2:length(argtypes)) && return true
    nonconcrete = false
    for i = 2:length(argtypes)
        ai = widenconditional(argtypes[i])
        if isa(ai, Const) && isvarargtype(ai.val)
            i == length(argtypes) && unwrapva(ai.val) !== Union{} || return false
            # A fixed-length Vararg expands to fields and may disappear entirely.
            nonconcrete |= !isdefined(ai.val, :N)
            continue
        end
        ai = widenconst(ai)
        valid_tparam_type(ai) && !(Union{} isa ai) || return false
        nonconcrete |= tuple_field_nonconcrete(ai)
    end
    # Computing a concrete tuple's field offsets or vector alignment can throw.
    return nonconcrete
end

# Besides checking a parameter against the bounds of the type variable that it replaces,
# `apply_type` checks it wherever the variable occurs in the body of the `UnionAll` type, e.g.
# the length of a `Vararg` must be a non-negative `Int`. These are the classes of parameters
# that it accepts there, as a bitmask (see `accepted_tparams`). A type variable is accepted
# unless the bitmask is `0x00`.
const TPARAM_BOTTOM     = 0x01 # `Union{}`
const TPARAM_TYPE       = 0x02 # types other than `Union{}`
const TPARAM_LENGTH     = 0x04 # non-negative `Int`s
const TPARAM_SYMBOL     = 0x08 # `Symbol`s
const TPARAM_ADDRSPACE  = 0x10 # `Core.AddrSpace`s
const TPARAM_NAMES      = 0x20 # tuples of distinct `Symbol`s
const TPARAM_NONTYPE    = 0x40 # other valid parameters that are not types
const TPARAM_ANY        = 0x7f
# only tuple types with as many fields as the names of the `NamedTuple` whose field types they
# are (see `namedtuple_fieldtypes_nothrow`)
const TPARAM_FIELDTYPES = 0x80
const TPARAM_UNUSED     = 0xff # the type variable does not occur

# The classes of parameters for the type variable `v` that `apply_type` accepts where `v`
# occurs in `t`, a part of the body of a `UnionAll` type. This is `0x00` if they are not
# known, e.g. for an alias whose bounds are looser than those of the type that it names.
# `seen` are the types that were already visited for `v`. `inner` collects the `UnionAll` types
# in `t` whose variable must be checked as well.
function accepted_tparams(@nospecialize(t), v::TypeVar, seen::IdSet{Any}, inner::Vector{UnionAll})
    if isa(t, Union)
        # members of a `Union`, and bounds of a type variable, must be types
        return accepted_tparams_in(t.a, v, TPARAM_BOTTOM | TPARAM_TYPE, seen, inner) &
               accepted_tparams_in(t.b, v, TPARAM_BOTTOM | TPARAM_TYPE, seen, inner)
    elseif isa(t, UnionAll)
        # New bounds can remove `t.var`: equal bounds replace it, the upper bound can replace it
        # if it occurs once, and `Union{Int,S}` is `Int` for `S<:Union{}`. The result may not be
        # valid. Assume that if the lower bound contains `v`. If the upper bound does, check
        # where `t.var` occurs.
        has_typevar(t.var.lb, v) && return 0x00
        has_typevar(t.var.ub, v) && !contains_is(inner, t) && push!(inner, t)
        return accepted_tparams_in(t.var.ub, v, TPARAM_BOTTOM | TPARAM_TYPE, seen, inner) &
               accepted_tparams_in(t.body, v, 0x00, seen, inner)
    elseif isTypeEq(t)
        return accepted_tparams_in(type_parameter(t), v, TPARAM_ANY, seen, inner)
    elseif !isa(t, DataType)
        # e.g. `Core.TypeEgal{T}` takes no type variable
        return 0x00
    elseif t in seen
        # The result for the first occurrence of `t` is part of the final result, too. `t` can
        # also occur in its own supertype, e.g. `struct Tree{T} <: AbstractTree{Tree{T}} end`.
        return TPARAM_UNUSED
    end
    push!(seen, t)
    tn = t.name
    accepted = TPARAM_UNUSED
    if tn === Tuple.name
        for p in t.parameters
            # the fields of a tuple type must not be `Union{}`, unless they are an empty `Vararg`
            direct = TPARAM_ANY & ~TPARAM_BOTTOM
            if isvarargtype(p)
                if isdefined(p, :N)
                    # only a type variable that is the whole length (not e.g. in a `Union`)
                    N = p.N
                    # `Vararg{Union{}, N}` in a tuple type is only valid for `N == 0`
                    N === v && isdefined(p, :T) && p.T === Bottom && return 0x00
                    accepted &= (N !== v && has_typevar(N, v)) ? 0x00 :
                        accepted_tparams_in(N, v, TPARAM_LENGTH, seen, inner)
                else
                    direct = TPARAM_ANY
                end
                isdefined(p, :T) || continue
                p = p.T
            end
            k = accepted_tparams_in(p, v, direct, seen, inner)
            # a `Union` of type variables is `Union{}` if all of them are
            if direct & TPARAM_BOTTOM == 0x00 && isa(p, Union) &&
               all(@nospecialize(x) -> isa(x, TypeVar), uniontypes(p))
                k &= ~TPARAM_BOTTOM
            end
            accepted &= k
        end
        return accepted
    elseif tn === _NAMEDTUPLE_NAME
        # the names are checked only once the field types have no free type variables, so if
        # those are a type variable, `apply_type_nothrow` checks the names together with them
        # (otherwise the number of names must match them, which is not known here)
        names, types = t.parameters[1], t.parameters[2]
        if has_typevar(names, v)
            # a type that contains `v` is not a tuple of names
            names === v && isa(types, TypeVar) || return 0x00
            accepted &= TPARAM_ANY
        end
        if has_typevar(types, v)
            if types === v
                accepted &= TPARAM_FIELDTYPES
            elseif tparam_class(names) == TPARAM_NAMES && isa(types, DataType) &&
                   types.name === Tuple.name && !isvatuple(types) &&
                   length(types.parameters) == length(names)
                accepted &= accepted_tparams(types, v, seen, inner)
            else
                return 0x00
            end
        end
        return accepted
    end
    ismemory = tn === GenericMemory.body.body.body.name ||
               tn === GenericMemoryRef.body.body.body.name
    wparams = (unwrap_unionall(tn.wrapper)::DataType).parameters
    for i = 1:length(t.parameters)
        p = t.parameters[i]
        has_typevar(p, v) || continue
        if ismemory && i != 2
            # the `kind` and the `addrspace` of a `GenericMemory`
            accepted &= p === v ? (i == 1 ? TPARAM_SYMBOL : TPARAM_ADDRSPACE) : 0x00
            continue
        end
        # the declared bounds of the type are checked as well, which are those of `v` itself
        # when `t` is the type or a partial application of it
        wv = wparams[i]::TypeVar
        if !(wv.lb === Bottom && wv.ub === Any) && wv !== v
            p === v || return 0x00
            (has_free_typevars(wv.lb) || has_free_typevars(wv.ub)) && return 0x00
            (has_free_typevars(v.lb) || has_free_typevars(v.ub)) && return 0x00
            (wv.lb <: v.lb && v.ub <: wv.ub) || return 0x00
        end
        # and so are the other parameters against bounds that depend on this one
        for j = 1:length(wparams)
            wj = wparams[j]::TypeVar
            if j != i && (has_typevar(wj.lb, wv) || has_typevar(wj.ub, wv))
                t.parameters[j] === wj || return 0x00
            end
        end
        accepted &= accepted_tparams_in(p, v, TPARAM_ANY, seen, inner)
    end
    # The supertype is instantiated with these parameters as well. `t.super` can be unset, e.g. in
    # the bound of a type variable that was loaded from a package image.
    return accepted & accepted_tparams_in(supertype(t), v, 0x00, seen, inner)
end
# the classes of parameters for `v` that are valid in `p`, a part of a type where the classes
# `direct` are valid
accepted_tparams_in(@nospecialize(p), v::TypeVar, direct::UInt8, seen::IdSet{Any},
                    inner::Vector{UnionAll}) =
    p === v ? direct : has_typevar(p, v) ? accepted_tparams(p, v, seen, inner) : TPARAM_UNUSED

# the class of the parameter `x` (see `accepted_tparams`), or `0x00` if it is not valid
function tparam_class(@nospecialize x)
    x === Bottom && return TPARAM_BOTTOM
    isa(x, Type) && return TPARAM_TYPE
    isa(x, Int) && return x >= 0 ? TPARAM_LENGTH : TPARAM_NONTYPE
    isa(x, Symbol) && return TPARAM_SYMBOL
    isa(x, Core.AddrSpace) && return TPARAM_ADDRSPACE
    valid_tparam(x) || return 0x00
    if isa(x, Tuple)
        for i = 1:nfields(x)
            xi = getfield(x, i)
            isa(xi, Symbol) || return TPARAM_NONTYPE
            for j = 1:(i-1)
                xi === getfield(x, j) && return TPARAM_NONTYPE
            end
        end
        return TPARAM_NAMES
    end
    return TPARAM_NONTYPE
end

# the classes of the parameters of type `t` that are not types (see `accepted_tparams`)
function tparam_nontype_classes(@nospecialize t)
    classes = 0x00
    hasintersect(t, Int) && (classes |= TPARAM_LENGTH | TPARAM_NONTYPE)
    hasintersect(t, Symbol) && (classes |= TPARAM_SYMBOL)
    hasintersect(t, Core.AddrSpace) && (classes |= TPARAM_ADDRSPACE)
    hasintersect(t, Tuple) && (classes |= TPARAM_NAMES | TPARAM_NONTYPE)
    t <: Union{Type, Int, Symbol, Core.AddrSpace, Tuple} || (classes |= TPARAM_NONTYPE)
    return classes
end

# Whether the parameter `ai` is valid as the field types of a `NamedTuple` with `n` names, i.e.
# it is a tuple `DataType` with `n` fields (or `Union{}` if `n > 0`). A `Type{T}` value may be
# any type `== T`, e.g. a `Union` of tuple types, unless it is the result of `typeof`.
function namedtuple_fieldtypes_nothrow(@nospecialize(ai), n::Int, istypeof::Bool)
    if isa(ai, Const) || isTypeEgal(ai)
        T = isa(ai, Const) ? ai.val : type_parameter(ai)
        T === Bottom && return n > 0
        return isa(T, DataType) && T.name === Tuple.name && !isvatuple(T) &&
               length(T.parameters) == n
    elseif isa(ai, Union)
        return namedtuple_fieldtypes_nothrow(ai.a, n, istypeof) &&
               namedtuple_fieldtypes_nothrow(ai.b, n, istypeof)
    end
    istypeof || return false
    T = instanceof_tfunc(ai, false)[1]
    return T !== Bottom && T <: NTuple{n, Any}
end

"""
    apply_type_nothrow(𝕃::AbstractLattice, argtypes::Vector{Any}, rt, istypeof=nothing)::Bool

Whether `Core.apply_type` with `argtypes` (and the result `rt`) is known not to throw. If
`istypeof(i)` is `true`, the `i`-th argument is known to be the result of `typeof`, i.e. a
concrete `DataType`.
"""
function apply_type_nothrow(𝕃::AbstractLattice, argtypes::Vector{Any}, @nospecialize(rt),
                            @nospecialize(istypeof=nothing))
    (rt === Bottom || rt === Type) && return false
    length(argtypes) >= 1 || return false
    headtypetype = argtypes[1]
    if isa(headtypetype, Const)
        headtype = headtypetype.val
    elseif isegalType(headtypetype)
        headtype = type_parameter(headtypetype)
    else
        return false
    end
    # We know the apply_type is well formed. Otherwise our rt would have been
    # Bottom (or Type).
    if headtype === Union
        # `Union{T}` is `T` itself, which must still be a type or a type variable
        return length(argtypes) != 2 || ⊑(𝕃, widenconst(argtypes[2]), Union{Type,TypeVar})
    end
    headtype === TypeEq && return typeeq_apply_type_nothrow(𝕃, argtypes)
    headtype === Core.TypeEgal && return typeegal_apply_type_nothrow(𝕃, argtypes)
    # before looking at `rt`, which is also a `Const` if one arm of a union split throws
    headtype === Tuple && return tuple_apply_type_nothrow(argtypes)
    # If every parameter is known (or known up to `==`), `apply_type_tfunc` instantiated the
    # type with them, so that `rt` would have been `Bottom` if that had thrown. (This is not exact
    # for the length of a `Vararg`: it can be a `Union`, but not a tuple type that is `==` to it.)
    allexact = true
    for i = 2:length(argtypes)
        ai = widenslotwrapper(argtypes[i])
        if isa(ai, Const)
            v = ai.val
            allexact &= isa(v, Type) || isa(v, TypeVar) || valid_tparam(v)
        else
            allexact &= isa(ai, PartialTypeVar) || (isType(ai) && !has_free_typevars(ai))
        end
    end
    # (a `Const` result of union splitting does not mean that every split succeeded)
    isa(rt, Const) && allexact && return true
    # TODO: implement optimization for isvarargtype(headtype) (which is valid but is not a UnionAll)
    isa(headtype, UnionAll) || return false
    allexact && return true
    uw = unwrap_unionall(headtype)
    u = headtype
    for i = 2:length(argtypes)
        isa(u, UnionAll) || return false
        ai = widenconditional(argtypes[i])
        v = u.var
        # the classes of parameters that `apply_type` accepts where `v` occurs, including the
        # bounds of the type variables that follow it
        inner = UnionAll[]
        accepted = accepted_tparams_in(u.body, v, 0x00, IdSet{Any}(), inner)
        for t in inner # this can add to `inner`
            accepted &= accepted_tparams_in(t.body, t.var, 0x00, IdSet{Any}(), inner)
        end
        accepted == 0x00 && return false
        unconstrained = v.lb === Bottom && v.ub === Any
        if ⊑(𝕃, ai, TypeVar)
            # We don't know anything about the bounds of this typevar, but as
            # long as the UnionAll is not constrained, that's ok.
            unconstrained || return false
        elseif accepted == TPARAM_FIELDTYPES
            names = isa(uw, DataType) && uw.name === _NAMEDTUPLE_NAME && uw.parameters[2] === v ?
                uw.parameters[1] : nothing
            if i == 3 && names === headtype.var
                # `NamedTuple{names, T}`
                names = argtypes[2]
                names = isa(names, Const) ? names.val : nothing
            end
            tparam_class(names) == TPARAM_NAMES || return false
            namedtuple_fieldtypes_nothrow(ai, length(names),
                istypeof !== nothing && istypeof(i)::Bool) || return false
            if isa(ai, Const) || isTypeEgal(ai)
                (has_free_typevars(v.lb) || has_free_typevars(v.ub)) && return false
                T = isa(ai, Const) ? ai.val : type_parameter(ai)
                v.lb <: T <: v.ub || return false
            else
                isa(v.ub, Type) && !has_free_typevars(v.ub) && v.lb === Bottom || return false
                instanceof_tfunc(ai, false)[1] <: v.ub || return false
            end
        elseif ai === DataType
            accepted & TPARAM_TYPE == 0x00 && return false
            unconstrained || return false
        elseif (isa(ai, Const) && isa(ai.val, Type)) || isconstType(ai)
            ai = isa(ai, Const) ? ai.val : type_parameter(ai)
            accepted & tparam_class(ai) == 0x00 && return false
            if has_free_typevars(v.lb) || has_free_typevars(v.ub)
                return false
            end
            if !(v.lb <: ai <: v.ub)
                return false
            end
        elseif isa(ai, Const)
            # a value that is not a type is valid only for an unconstrained type variable
            accepted & tparam_class(ai.val) == 0x00 && return false
            unconstrained || return false
        else
            t = widenconst(ai)
            T, exact, _, istype = instanceof_tfunc(ai, false)
            if T === Bottom
                # `ai` is not a type with instances, but it may be `Union{}` or e.g. `Type{1}`
                classes = tparam_nontype_classes(t)
                isa(Bottom, t) && (classes |= TPARAM_BOTTOM)
                hasintersect(t, Type) && (classes |= TPARAM_TYPE)
                classes & ~accepted == 0x00 || return false
                unconstrained || return false
                if !valid_tparam_type(t)
                    return false
                end
            else
                istype || return false
                # `Type{T}` includes `Union{}` for any `T >: Union{}`, but `typeof` never
                # returns it
                if isa(Bottom, t) && !(istypeof !== nothing && istypeof(i)::Bool)
                    classes = TPARAM_BOTTOM | TPARAM_TYPE
                else
                    classes = TPARAM_TYPE
                end
                classes & ~accepted == 0x00 || return false
                if isa(v.ub, TypeVar) || has_free_typevars(v.lb) || has_free_typevars(v.ub)
                    return false
                end
                Tub = T
                while isa(Tub, TypeVar)
                    Tub = Tub.ub
                end
                if !(Tub <: v.ub)
                    return false
                end
                if exact ? !(v.lb <: T) : !(v.lb === Bottom)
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
    elseif isegalType(headtypetype)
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
                allconst &= isconstType(ai)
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
    anyeq = !(isa(headtypetype, Const) || isconstType(headtypetype))
    if 1 < unionsplitcost(𝕃, argtypes) ≤ max_union_splitting
        rt = Bottom
        for split_argtypes = switchtupleunion(𝕃, argtypes)
            this_rt = widenconst(_apply_type_tfunc(𝕃, headtype, split_argtypes, anyeq))
            rt = Union{rt, this_rt}
        end
        return rt
    end
    return _apply_type_tfunc(𝕃, headtype, argtypes, anyeq)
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

# `anyeq`: the head, or some argument (see below), is only known up to type equality (`==`),
# or up to the `TypeVar`s that it holds
@nospecs function _apply_type_tfunc(𝕃::AbstractLattice, headtype, argtypes::Vector{Any}, anyeq::Bool)
    largs = length(argtypes)
    istuple = headtype === Tuple
    if !istuple && !isa(headtype, UnionAll) && !isvarargtype(headtype)
        return Union{}
    end
    uw = unwrap_unionall(headtype)
    uncertain = false
    canconst = true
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
            anyeq |= !isconstType(ai)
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
                # if we didn't have isType to compute ub directly, try to use instanceof_tfunc to refine this guess
                ai_w = widenconst(ai)
                ub = ai_w isa Type && ai_w <: Type ? instanceof_tfunc(ai, false)[1] : Any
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
    memt = tmeet(𝕃, instanceof_tfunc(memtype, true)[1], GenericMemory)
    memt == Union{} && return memt
    # PartialStruct so that loads of Const `length` get inferred
    return PartialStruct(𝕃, memt, Union{Nothing,Bool}[false,false], Any[widenslotwrapper(memlen), Ptr{Nothing}])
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
    return instanceof_tfunc(apply_type_tfunc(𝕃, Any[PT, T, T]), true)[1]
end
@nospecs function memoryrefreplace!_tfunc(𝕃::AbstractLattice, mem, x, v, success_order, failure_order, boundscheck)
    memoryrefset!_tfunc(𝕃, mem, v, success_order, boundscheck) === Bottom && return Bottom
    hasintersect(widenconst(failure_order), Symbol) || return Bottom
    T = _memoryref_elemtype(mem)
    T === Bottom && return Bottom
    PT = Const(ccall(:jl_apply_cmpswap_type, Any, (Any,), T) where T)
    return instanceof_tfunc(apply_type_tfunc(𝕃, Any[PT, T]), true)[1]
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
    T, exact = instanceof_tfunc(typ, true)
    egal = typ isa Const || isTypeEgal(widenconst(typ))
    exact && (egal || isconcretetype(T)) && !isbitstype(T) && return Bottom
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
            return rewrap_fieldtype(T, m0)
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

# Mirrors `jl_is_valid_oc_argtype`: whether the arity of the tuple type `argt` is compatible
# with the opaque closure method `source` (`new_opaque_closure` throws otherwise).
function is_valid_oc_argtype(argt::DataType, source::Method)
    nparams = length(argt.parameters)
    isva = isvatuple(argt)
    if !source.isva
        isva && return false
        nparams + 1 > source.nargs && return false
    end
    return nparams + 1 - isva >= source.nargs - source.isva
end

@nospecs function opaque_closure_tfunc(𝕃::AbstractLattice, arg, lb, ub, source, env::Vector{Any}, mi::MethodInstance)
    argt, argt_exact = instanceof_tfunc(arg)
    lbt, lb_exact = instanceof_tfunc(lb)
    ubt, ub_exact = instanceof_tfunc(ub)
    # `new_opaque_closure` throws on free type variables in the argument type or the bounds.
    # An exact type with free type variables is the value itself, not just a type `==` to it.
    if ((argt_exact && has_free_typevars(argt)) || (lb_exact && has_free_typevars(lbt)) ||
        (ub_exact && has_free_typevars(ubt)))
        return Bottom
    end
    if !lb_exact
        lbt = Union{}
    end

    t = (argt_exact ? Core.OpaqueClosure{argt, T} : Core.OpaqueClosure{<:argt, T}) where T
    t = lbt == ubt ? t{ubt} : (t{T} where lbt <: T <: ubt)

    (isa(source, Const) && isa(source.val, Method)) || return t
    if argt_exact && isa(argt, DataType) && argt.name === Tuple.name &&
       !is_valid_oc_argtype(argt, source.val)
        return Bottom
    end

    # A call checks the arguments and the return value against the declared types, so it can
    # only be inferred from the source if these types are known exactly.
    (argt_exact && ub_exact) || return t

    return PartialOpaque(t, tuple_tfunc(𝕃, env), mi, source.val)
end

# Whether a memory element of type `T` may be `#undef`, so that reading it throws
# `UndefRefError`. This is never the case for isbits elements, which are stored inline.
# Isbits unions are stored inline too, except in atomic memory, which boxes them.
@nospecs function element_undefable(T, maybe_atomic::Bool)
    isbitstype(T) && return false
    return maybe_atomic || !(T isa Union && isbitsunion(T))
end

# whether getindex for the elements can potentially throw UndefRef
@nospecs function array_type_undefable(arytype)
    arytype = unwrap_unionall(arytype)
    if isa(arytype, Union)
        return array_type_undefable(arytype.a) || array_type_undefable(arytype.b)
    elseif arytype isa DataType
        elmtype = memoryref_elemtype(arytype)
        # TODO: use arraytype layout instead to derive this
        return element_undefable(elmtype, !(arytype <: GenericMemoryRef{:not_atomic}))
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
    memoryref_order_nothrow(memtype, order, #=storing=#ismemoryset || f === memoryrefunset!) || return false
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
    isbitstype(S) && Core.sizeof(S) > 0 || return false
    widenconst(argtypes[3]) <: Int || return false
    if isget
        typ = argtypes[2]
        typ isa Const || isconstType(typ) || return false
        T, exact, _, istype = instanceof_tfunc(typ, true)
        exact && istype || return false
    else
        T = widenconst(argtypes[2])
    end
    return isbitstype(T)
end

@nospecs function memoryref_builtin_common_typecheck(𝕃::AbstractLattice, boundscheck, memtype, order)
    ⊑ = partialorder(𝕃)
    return boundscheck ⊑ Bool && memtype ⊑ GenericMemoryRef && order ⊑ Symbol
end

# The order has to fit the memory, also if the bounds check is disabled.
@nospecs function memoryref_order_nothrow(memtype, order, storing::Bool)
    isa(order, Const) || return false
    order = get_atomic_order(order.val::Symbol, #=loading=#!storing, storing)
    if memtype <: GenericMemoryRef{:not_atomic}
        return order === MEMORY_ORDER_NOTATOMIC
    elseif memtype <: GenericMemoryRef{:atomic}
        return order !== MEMORY_ORDER_NOTATOMIC && order !== MEMORY_ORDER_INVALID
    end
    return false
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
# it is not `:consistent` even though `DataType` is otherwise mutation free. Some of
# the bits in `DataType.flags` are computed together with the layout, which can
# happen when the type is already in use, so its value is not `:consistent`, either.
# (`isset`: whether the field is known to be set)
function is_lazy_datatype_field_argtype(@nospecialize(obj), @nospecialize(name), isset::Bool)
    hasintersect(widenconst(ignorelimited(obj)), DataType) || return false
    name isa Const || return true
    fidx = _getfield_fieldindex(DataType, name)
    return fidx == DATATYPE_FLAGS_FIELDINDEX ||
        (!isset && (fidx == DATATYPE_SUPER_FIELDINDEX || fidx == DATATYPE_TYPES_FIELDINDEX))
end

# Whether `argtypes` (an object and a field name) may access a field of a `Core.TypeName` that is not `const`,
# such as `max_methods`. Every value leads to its `TypeName` (`typeof(x).name`), including types and functions,
# which are mutation free. So these fields are global state, although `TypeName` is marked as mutation free
# too, and `:inaccessiblememonly` must not be refined to ignore an access to them.
function is_typename_state_access(argtypes::Vector{Any})
    isempty(argtypes) && return false
    obj = unwrapva(argtypes[1])
    hasintersect(widenconst_split(ignorelimited(obj)), Core.TypeName) || return false
    name = length(argtypes) < 2 ? nothing : argtypes[2]
    name isa Const || return true
    fidx = _getfield_fieldindex(Core.TypeName, name)
    return fidx !== nothing && !isconst(Core.TypeName, fidx)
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
    elseif is_mutation_free_argtype(wobj) && is_lazy_datatype_field_argtype(wobj, sym, false)
        # mutation free makes it `:consistent` below (`inaccessiblememonly`), but a
        # lazily filled slot is not
        consistent = ALWAYS_FALSE
    end
    nothrow = isdefined_nothrow(𝕃, argtypes)
    if hasintersect(widenconst(wobj), Module) || is_typename_state_access(argtypes)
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

# whether the field of `s00` named by `name` is known to exist (it may still be undefined)
@nospecs function getfield_inbounds(s00, name)
    widenconst(s00) <: Module && return true # a global is looked up, and checked
    isa(name, Const) || return false
    if isa(s00, Const)
        return try_compute_fieldidx(typeof(s00.val), name.val) !== nothing
    elseif isconstType(s00)
        return try_compute_fieldidx(typeof(type_parameter(s00)), name.val) !== nothing
    end
    s0 = widenconst_split(s00)
    s = unwrap_unionall(s0)
    if isa(s, Union)
        return getfield_inbounds(rewrap_unionall(s.a, s00), name) &&
               getfield_inbounds(rewrap_unionall(s.b, s00), name)
    elseif isa(s, Core.TypeEgal)
        s = s0 = typeof(type_parameter(s)) # the only instance is the parameter
    end
    isa(s, DataType) && !isabstracttype(s) || return false
    if isvatuple(s)
        # only the fields before the `Vararg` are known to exist
        return isa(name.val, Int) && 1 <= name.val <= datatype_min_ninitialized(s)
    end
    return try_compute_fieldidx(s0, name.val) !== nothing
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
    # `singletonname` is only set while the type is being created, so reading it is `:consistent`
    typename_state = is_typename_state_access(argtypes) && argtypes[2] !== Const(:singletonname)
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
    elseif typename_state
        consistent = ALWAYS_FALSE
    elseif is_mutation_free_argtype(obj)
        # or if the object is mutation free, unless the field is set lazily
        consistent = is_lazy_datatype_field_argtype(obj, argtypes[2], nothrow) ? ALWAYS_FALSE : ALWAYS_TRUE
    else
        consistent = CONSISTENT_IF_INACCESSIBLEMEMONLY
    end
    # Without a bounds check, accessing a field not known to exist, by index or by name, is
    # undefined behavior (a field that may be undefined is still checked), and `:noub` needs
    # to hold for all input values. Post-optimization analysis refines this to
    # `NOUB_IF_NOINBOUNDS` for a literal `:boundscheck` (see `is_conditional_noub`).
    # N.B. We do not taint for `--check-bounds=no` here.
    # That is handled in concrete evaluation.
    if bcheck === :unsafe ? !nothrow : bcheck !== :on && !getfield_inbounds(argtypes[1], argtypes[2])
        noub = ALWAYS_FALSE
    else
        noub = ALWAYS_TRUE
    end
    if hasintersect(widenconst_split(obj), Module)
        # Modeled more precisely in abstract_eval_getglobal
        inaccessiblememonly = ALWAYS_FALSE
    elseif is_relocatable_ptr_field(argtypes[1], argtypes[2])
        inaccessiblememonly = INACCESSIBLEMEM_OR_ARGMEMONLY
    elseif typename_state
        inaccessiblememonly = ALWAYS_FALSE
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
    # don't bother to taint the other effects other than :nothrow and :noub
    if rt === Bottom
        # the runtime always checks bounds, so this may be an unchecked out-of-bounds access,
        # which compiled code does not check: it cannot return, but it is undefined behavior
        is_memoryop(f) && !memoryop_noub(f, argtypes) && return Effects(EFFECTS_THROWS; noub=ALWAYS_FALSE)
        return EFFECTS_THROWS
    end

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
        elseif (f === setfield! || f === swapfield! || f === modifyfield! || f === replacefield!) &&
               is_typename_state_access(argtypes)
            inaccessiblememonly = ALWAYS_FALSE
        elseif contains_is(_ARGMEM_BUILTINS, f)
            inaccessiblememonly = INACCESSIBLEMEM_OR_ARGMEMONLY
        else
            inaccessiblememonly = ALWAYS_FALSE
        end
        if f === unsafe_memoryrefload || f === unsafe_memoryrefstore!
            noub = ALWAYS_FALSE
            if length(argtypes) == 4 && memoryop_noub(f, argtypes)
                T = f === unsafe_memoryrefload ? instanceof_tfunc(argtypes[2], true)[1] :
                    instanceof_tfunc(_memoryref_elemtype(argtypes[1]), true)[1]
                isprimitivetype(T) && T !== Bool && (noub = ALWAYS_TRUE)
            end
        elseif is_memoryop(f)
            noub = memoryop_noub(f, argtypes) ? ALWAYS_TRUE : ALWAYS_FALSE
        else
            noub = ALWAYS_TRUE
        end
        return Effects(EFFECTS_TOTAL; consistent, effect_free, nothrow, inaccessiblememonly, noub)
    end
end

is_memoryop(@nospecialize f) = f === memoryrefnew || f === memoryrefget || f === const_memoryrefget ||
    f === memoryrefset! || f === memoryrefunset! || f === memoryref_isassigned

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
    if isa(f, IntrinsicFunction) ? (is_pure_intrinsic_infer(f) && intrinsic_noub(f, argtypes)) : (contains_is(_PURE_BUILTINS, f) || (contains_is(_CONSISTENT_BUILTINS, f) && contains_is(_EFFECT_FREE_BUILTINS, f)))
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

# Whether the builtin `f` writes to the memory of an array or to a pointer. That memory can be
# read-only, such as a file mapped with `Mmap`, and then the write throws a `ReadOnlyMemoryError`.
# The builtins that are missing here, such as `memoryrefswap!`, have the exception type `Any`.
function may_write_readonly_memory(@nospecialize(f))
    return f === memoryrefset! || f === memoryrefunset! || f === unsafe_memoryrefstore! ||
        f === Intrinsics.pointerset || f === Intrinsics.atomic_pointerset ||
        f === Intrinsics.atomic_pointerswap || f === Intrinsics.atomic_pointerreplace ||
        # an atomic load of 16 bytes can be a `cmpxchg16b`, which needs write access
        f === Intrinsics.atomic_pointerref
end

function builtin_exct(𝕃::AbstractLattice, @nospecialize(f::Builtin), argtypes::Vector{Any}, @nospecialize(rt))
    if isa(f, IntrinsicFunction)
        return intrinsic_exct(𝕃, f, argtypes)
    elseif f === Core._svec_ref
        ⊑ = partialorder(𝕃)
        if length(argtypes) == 2 && !isvarargtype(argtypes[2]) &&
                argtypes[1] ⊑ SimpleVector && argtypes[2] ⊑ Int
            return BoundsError
        end
    end
    return Any
end

# Whether the operands are known to be valid for the division `f`. If they are not,
# `checked_*` intrinsics throw, and the others have undefined behavior.
function div_nothrow(f::IntrinsicFunction, @nospecialize(arg1), @nospecialize(arg2))
    isa(arg2, Const) || return false
    den_val = arg2.val
    _iszero(den_val) && return false
    # Only `checked_srem_int` defines the remainder of typemin(T)/-1
    (f === Intrinsics.checked_sdiv_int || f === Intrinsics.sdiv_int ||
     f === Intrinsics.srem_int) || return true
    # Nothrow as long as we additionally don't do typemin(T)/-1
    return !_isneg1(den_val) || (isa(arg1, Const) && !_istypemin(arg1.val))
end

function known_is_valid_intrinsic_elptr(𝕃::AbstractLattice, @nospecialize(ptr))
    ptrT = typeof_tfunc(𝕃, ptr)
    isa(ptrT, Const) && ptrT.val <: Ptr || return false
    return is_valid_intrinsic_elptr(pointer_eltype(ptr))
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
            return Union{ErrorException, DivideError}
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
        ty, _, isconcrete, _ = instanceof_tfunc(argtypes[1], true)
        xty = widenconst(argtypes[2])
        if !isconcrete
            return Union{ErrorException, TypeError}
        end
        if !(isprimitivetype(ty) && isprimitivetype(xty))
            return ErrorException
        end
        nbits, xnbits = primitive_bitsizeof(ty), primitive_bitsizeof(xty)
        # a `Bool` can also be cast from and to 8 bits
        if !(nbits === xnbits || (ty === Bool && xnbits === 8) || (xty === Bool && nbits === 8))
            return ErrorException
        end
        bitcast_addrspaces_valid(ty, xty) === true || return ErrorException
        return Union{}
    end

    if f in (Intrinsics.sext_int, Intrinsics.zext_int, Intrinsics.trunc_int,
             Intrinsics.fptoui, Intrinsics.fptosi, Intrinsics.uitofp,
             Intrinsics.sitofp, Intrinsics.fptrunc, Intrinsics.fpext)
        # If !isconcrete, `ty` may be Union{} at runtime even if we have
        # isprimitivetype(ty).
        ty, _, isconcrete, _ = instanceof_tfunc(argtypes[1], true)
        if !isconcrete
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
        ty, _, isconcrete, _ = instanceof_tfunc(argtypes[1], true)
        if !(isconcrete && isprimitivetype(ty))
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

# Query whether the given intrinsic is free of undefined behavior. This only models division.
function intrinsic_noub(f::IntrinsicFunction, argtypes::Vector{Any})
    (f === Intrinsics.sdiv_int || f === Intrinsics.udiv_int ||
     f === Intrinsics.srem_int || f === Intrinsics.urem_int) || return true
    (length(argtypes) == 2 && !hasvarargtype(argtypes)) || return false
    arg1, arg2 = argtypes[1], argtypes[2]
    isa(arg2, Const) || return false
    T = typeof(arg2.val)
    if !(isprimitivetype(T) && hasintersect(widenconst(arg1), T))
        return true # must throw and noub
    end
    return div_nothrow(f, arg1, arg2)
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
    noub = intrinsic_noub(f, argtypes) ? ALWAYS_TRUE : ALWAYS_FALSE
    return Effects(EFFECTS_TOTAL; consistent, effect_free, nothrow, inaccessiblememonly, noub)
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
            ocargt = rewrap_fieldtype(uaft.parameters[1], aftw)
            if !hasintersect(af_argtype, ocargt)
                return Future(CallMeta(Const(Union{}), Union{}, RT_CALL_EFFECTS, NoCallInfo()))
            end
            ocrt = rewrap_fieldtype(uaft.parameters[2], aftw)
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
    # If the answer isn't known, no edge is added. So nothing would invalidate the answer of a concrete
    # evaluation when a method is added or deleted, and this must not be `:foldable`.
    unknown_effects = Effects(EFFECTS_TOTAL; consistent=ALWAYS_FALSE)
    if isvarargtype(argtypes[2])
        return Future(CallMeta(Bool, ArgumentError, Effects(unknown_effects; nothrow=false), NoCallInfo()))
    end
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
    return Future(CallMeta(rt, Union{}, rt === Bool ? unknown_effects : EFFECTS_TOTAL, info))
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
    (types, isexact, _, _) = instanceof_tfunc(argtype_by_index(argtypes, typeidx), false)
    isexact || return CallMeta(Bool, Any, Effects(), NoCallInfo())
    unwrapped = unwrap_unionall(types)
    if types === Bottom || !(unwrapped isa DataType) || unwrapped.name !== Tuple.name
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
        o = widenconst(o)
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

# the same for the two orders of an operation that stores only on success
function global_order_exct(@nospecialize(success), @nospecialize(failure))
    exct = Union{global_order_exct(success, #=loading=#true, #=storing=#true),
                 global_order_exct(failure, #=loading=#true, #=storing=#false)}
    if exct === Union{}
        # each is valid, but the one for failure must not be stronger than the one for success
        success_order = get_atomic_order((success::Const).val::Symbol, #=loading=#true, #=storing=#true)
        failure_order = get_atomic_order((failure::Const).val::Symbol, #=loading=#true, #=storing=#false)
        failure_order.x > success_order.x && return ConcurrencyViolationError
    end
    return exct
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
