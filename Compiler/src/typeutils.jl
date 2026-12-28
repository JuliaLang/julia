# This file is a part of Julia. License is MIT: https://julialang.org/license

#####################
# lattice utilities #
#####################

# true if a value of this type is known to be exactly (`===`) the type `T`.
# A general `Type{T}` is not: it also matches
# `S == T` with `S !== T` reps, e.g. `Union{U,V} where {U<:T,V<:T}` (#61323).
# Use `Core.TypeEgal{T}` when that exactness is required; `Type{Union{}}` is the
# exception, since the bottom object is unique.
isegalType(@nospecialize t) = isTypeEgal(t) || (isTypeEq(t) && type_parameter(t) === Union{})

# whether a type that is `===` to `t` may hold other `TypeVar`s than `t` (#53593)
has_unionall(@nospecialize t) = ccall(:jl_has_unionall, Cint, (Any,), t) != 0

# true if a value of this type is also known to hold the same `TypeVar`s as `T`, so it is
# inlineable as the constant `T`
isconstType(@nospecialize t) = isegalType(t) && !has_unionall(type_parameter(t))

has_extended_info(@nospecialize x) = (!isa(x, Type) && !isvarargtype(x)) || isType(x)

# Subtyping currently intentionally answers certain queries incorrectly for kind types. For
# some of these queries, this check can be used to somewhat protect against making incorrect
# decisions based on incorrect subtyping. Note that this check, itself, is broken for
# certain combinations of `a` and `b` where one/both isa/are `Union`/`UnionAll` type(s)s.
isnotbrokensubtype(@nospecialize(a), @nospecialize(b)) = (!iskindtype(b) || !isType(a) || b <: a)

function argtypes_to_type(argtypes::Vector{Any})
    n = length(argtypes)
    types = Vector{Any}(undef, n)
    nt = 0
    vararg_at = 0 # where the first `Vararg` is in `types`
    for i = 1:n
        a = argtypes[i]
        if isvarargtype(a)
            valid_as_lattice(unwrapva(a), true) || continue
            vararg_at == 0 && (vararg_at = nt + 1)
        else
            a = widenconst_split(a)
            valid_as_lattice(a, true) || return Bottom
        end
        types[nt += 1] = a
    end
    if vararg_at != 0 && vararg_at != nt
        # a `Vararg` that is not last is an error, which `apply_type` throws
        return Tuple{resize!(types, nt)...}
    end
    # every parameter was checked above, so skip the checks and the splat of `apply_type`
    return ccall(:jl_apply_tuple_type_v, Any, (Ptr{Any}, Csize_t), types, nt)
end

function isknownlength(t::DataType)
    isvatuple(t) || return true
    va = t.parameters[end]
    return isdefined(va, :N) && va.N isa Int
end

has_concrete_subtype(d::DataType) = d.flags & 0x0020 == 0x0020 # n.b. often computed only after setting the type and layout fields

# determine whether x is a valid lattice element
# For example, Type{v} is not valid if v is a value
# Accepts TypeVars and has_free_typevar also, since it assumes the user will rewrap it correctly
# If astag is true, then also requires that it be a possible type tag for a valid object
function valid_as_lattice(@nospecialize(x), astag::Bool=false)
    x === Bottom && return false
    x isa TypeVar && return valid_as_lattice(x.ub, astag)
    x isa UnionAll && (x = unwrap_unionall(x))
    if x isa Union
        # the Union constructor ensures this (and we'll recheck after
        # operations that might remove the Union itself)
        return true
    end
    if isType(x)
        p = type_parameter(x)
        p isa Type || p isa TypeVar || return false
        return true
    end
    if x isa DataType
        if astag && isstructtype(x)
            datatype_fieldtypes(x) # force computation of has_concrete_subtype to be updated now
            return has_concrete_subtype(x)
        end
        return true
    end
    return false
end

# A parameter of a `Tuple` type is not always the type of an element: it can be a value, as in
# `Tuple{Int, 1}`, or a type without instances. Then no tuple has the type `t`, unless it is the
# parameter of the last `Vararg`, which can be empty.
has_valid_elements(t::DataType) =
    all(@nospecialize(p) -> isvarargtype(p) || valid_as_lattice(p, true), t.parameters)

function valid_typeof_tparam(@nospecialize(t))
    if t === Symbol || t === Module || isbitstype(t)
        return true
    end
    isconcretetype(t) || return false
    if t <: NamedTuple
        t = t.parameters[2]::DataType
    end
    if t <: Tuple
        for p in t.parameters
            valid_typeof_tparam(p) || return false
        end
        return true
    end
    return false
end

# The kinds of positions of a type variable in a type (see `typevar_positions`)
const IN_TUPLE = 0x01       # in an element of a tuple
const IN_INVARIANT = 0x02   # in an invariant parameter: the diagonal rule does not apply to the variable
const IN_LOWER_BOUND = 0x04 # in the lower bound of another variable
const REPEATED = 0x08       # more than once in elements of tuples: the diagonal rule can apply

# all kinds of positions in which `var` occurs in `t`, which itself is in a position of kind `pos`
function typevar_positions(var::TypeVar, @nospecialize(t), pos::UInt8=0x00)
    if t === var
        return pos
    elseif isa(t, Union)
        return typevar_positions(var, t.a, pos) | typevar_positions(var, t.b, pos)
    elseif isa(t, UnionAll)
        positions = typevar_positions(var, t.var.ub, pos)
        has_typevar(t.var.lb, var) && (positions |= IN_LOWER_BOUND)
        t.var === var || (positions |= typevar_positions(var, t.body, pos))
        return positions
    elseif isvarargtype(t)
        positions = isdefined(t, :T) ? typevar_positions(var, t.T, pos) : 0x00
        positions & IN_TUPLE == 0 || (positions |= REPEATED)
        isdefined(t, :N) && has_typevar(t.N, var) && (positions |= IN_INVARIANT)
        return positions
    elseif isa(t, DataType) && t.name === Tuple.name
        positions = 0x00
        for p in t.parameters
            in_p = typevar_positions(var, p, pos | IN_TUPLE)
            positions & in_p & IN_TUPLE == 0 || (positions |= REPEATED)
            positions |= in_p
        end
        return positions
    end
    return !isa(t, TypeVar) && has_typevar(t, var) ? IN_INVARIANT : 0x00
end

# whether one of the outermost type variables of `t` occurs in a position of kind `pos` in `t`
function has_typevar_in(@nospecialize(t), pos::UInt8)
    while isa(t, UnionAll)
        typevar_positions(t.var, t.body) & pos == 0 || return true
        t = t.body
    end
    return false
end

# `fieldtype(t, i)`, but widened such that all values of the field are instances of the result even
# if `t` is a `UnionAll` (see `rewrap_fieldtype`)
function widened_fieldtype(@nospecialize(t), i::Int)
    isa(t, UnionAll) || return fieldtype(t, i)
    return rewrap_fieldtype(fieldtype(unwrap_unionall(t), i), t)
end

# Wrap `t`, the type of a field or element of objects of type `u`, in the type variables of `u`,
# so that all values that it can have are instances of the result.
#
# For `t = Tuple{T,T}`, `rewrap_unionall` does not do that. The `T` of the object can be any type,
# so the field of an `S{Any}` can be `(1, 2.0)`, but `T` is diagonal in `Tuple{T,T} where T`, and so
# has to be concrete. This function replaces such variables by their upper bounds.
function rewrap_fieldtype(@nospecialize(t), @nospecialize(u))
    (isa(u, UnionAll) && has_free_typevars(t)) || return t
    wrapped = rewrap_unionall(t, u)
    has_typevar_in(wrapped, IN_TUPLE) || return wrapped # most types
    return rewrap_widened(t, u, TypeVar[])
end

# Wrap `t`, the type of an argument in the signature `sig`, in the type variables of `sig`,
# so that all arguments that the signature allows are instances of the result.
#
# The `T` of `Tuple{Tuple{T,T},Vector{T}} where T` can be any type, because it occurs in the
# invariant `Vector{T}`. So this replaces it by its upper bound in the first argument, as
# `rewrap_fieldtype` does. But unlike that function, it keeps the variables that are diagonal in
# `sig` too, such as the `T` of `Tuple{Tuple{T,T},Int} where T`.
function rewrap_argtype(@nospecialize(t), @nospecialize(sig))
    (isa(sig, UnionAll) && has_free_typevars(t)) || return t
    wrapped = rewrap_unionall(t, sig)
    has_typevar_in(wrapped, IN_TUPLE) || return wrapped # most types
    t = unwraptv(t)
    keep = TypeVar[] # the variables that are diagonal in `sig` if they are in `t`
    u = sig
    while isa(u, UnionAll)
        var = u.var
        if typevar_positions(var, u.body) & (IN_INVARIANT | IN_LOWER_BOUND) == 0 && !occurs_apart(var, u.body)
            # If `var` is in `t` only once, its upper bound means the same. Type intersection can mix
            # up two variables that are left, as in `Tuple{Any,V,Union{Int,Pair{S,S}}} where {S,V}`.
            once = typevar_positions(var, t) == IN_TUPLE && !has_free_typevars(var.lb) && !has_free_typevars(var.ub)
            once || push!(keep, var)
        end
        u = u.body
    end
    return rewrap_widened(t, sig, keep)
end

# Whether `var` occurs in more than one of the body of `t` and the upper bounds of its variables.
# These occurrences do not make `var` diagonal: `Tuple{Int,Float64} <: Tuple{S,T} where {T,S<:T}`.
# But as a parameter of another type, that is simplified to `Tuple{T,T} where T`.
function occurs_apart(var::TypeVar, @nospecialize(t))
    n = 0
    while isa(t, UnionAll)
        n += has_typevar(t.var.ub, var)
        t = t.body
    end
    return n + has_typevar(t, var) > 1
end

# the type of argument `i` in the signature `sig` (see `rewrap_argtype`)
function signature_argtype(@nospecialize(sig), i::Int)
    isa(sig, UnionAll) || return fieldtype(sig, i)
    return rewrap_argtype(fieldtype(unwrap_unionall(sig), i), sig)
end

# Wrap `t` in the type variables of `u`, but replace those that occur only in tuples by their upper
# bounds, except for those in `keep`
function rewrap_widened(@nospecialize(t), @nospecialize(u), keep::Vector{TypeVar})
    t = unwraptv(t)
    has_free_typevars(t) || return t
    wrapped = rewrap_unionall(t, u)
    body = unwrap_unionall(t)
    if isa(body, Union)
        # Do each part on its own. `T` is not diagonal in `Union{Tuple{T,T},Vector{T}} where T`, but it
        # is in the part `Tuple{T,T} where T`, which is left if this is intersected with `Tuple`.
        a, b = rewrap_widened(body.a, wrapped, keep), rewrap_widened(body.b, wrapped, keep)
        if a === rewrap_unionall(body.a, wrapped) && b === rewrap_unionall(body.b, wrapped)
            return wrapped
        end
        widened = Union{a,b}
    else
        widened = widen_tuple_typevars(t, u, copy(keep))
        widened === wrapped && return wrapped
    end
    # If a variable is now left only in a lower bound, as in `Vector{S} where {T,S>:T}`, `widened`
    # would become narrower as a parameter of another type.
    has_typevar_in(wrapped, IN_LOWER_BOUND) && return Any
    while isa(wrapped, UnionAll)
        var = wrapped.var
        if !(has_free_typevars(var.lb) || has_free_typevars(var.ub) || var.lb <: var.ub)
            # Type intersection can return bounds that exclude each other, such as `Int<:T<:Tuple`.
            # Then the upper bound does not include all values of the variable.
            return Any
        end
        wrapped = wrapped.body
    end
    return widened
end

# The main part of `rewrap_widened`. The result is wrong if a variable that it replaces is in the
# lower bound of another one, so `rewrap_widened` does not use it then. This changes `keep`.
function widen_tuple_typevars(@nospecialize(t), @nospecialize(u), keep::Vector{TypeVar})
    # First only in `t` itself. There, replace a variable even if it is in an invariant parameter in
    # the bound of another one: `Tuple{T,T,Vector{S}}` with `S<:Vector{T}` becomes `Tuple{Any,Any,Vector{S}}`.
    v = u
    while isa(v, UnionAll)
        if typevar_positions(v.var, t) & (IN_TUPLE | IN_INVARIANT) == IN_TUPLE
            widened = replace_typevar(t, v.var, keep)
            # Start again, since this can remove the invariant occurrence of another variable: with
            # `T` replaced by `Any`, `Tuple{Union{T,Vector{S}},T,S,S}` is `Tuple{Any,Any,S,S}`
            widened === t || return widen_tuple_typevars(widened, u, keep)
        end
        v = v.body
    end
    return rewrap_widened_bounds(t, u, keep)
end

# Wrap `t` in the type variables of `u`, but replace those that are now only in the bounds of others
function rewrap_widened_bounds(@nospecialize(t), @nospecialize(u), keep::Vector{TypeVar})
    isa(u, UnionAll) || return t
    t = rewrap_widened_bounds(t, u.body, keep)
    if has_typevar(t, u.var) && typevar_positions(u.var, t) & IN_INVARIANT == 0
        widened = replace_typevar(t, u.var, keep)
        widened === t || return widen_tuple_typevars(unwrap_unionall(widened), widened, keep)
    end
    return UnionAll(u.var, t)
end

# Replace `var` in `t` by its upper bound, unless it is in `keep`
function replace_typevar(@nospecialize(t), var::TypeVar, keep::Vector{TypeVar})
    var in keep && return t
    ub = widened_upper_bound(var)
    ub === Union{} && return t # has no other value, and `Tuple{Union{}}` is an error
    # The variables in the bound of `var` have to allow all of its values too, and so on
    has_free_typevars(var.ub) && empty!(keep)
    # This is `UnionAll(var, t){ub}`, but without an error if `var.lb` is not within `ub`
    return ccall(:jl_instantiate_unionall, Any, (Any, Any), UnionAll(var, t), ub)
end

# The upper bound of `var`, widened such that no other variable is left in it, except for those that
# are only in invariant parameters. With `S<:Tuple{T}`, the bound `Tuple{T}` itself would make
# `Tuple{Tuple{T},T,Vector{T}}` of `Tuple{S,T,Vector{T}}`. If a type check then excludes the
# `Vector{T}`, `T` would be diagonal.
function widened_upper_bound(var::TypeVar)
    ub = unwraptv(var.ub)
    while has_free_typevars(ub)
        invariant = let ub = ub # avoid a `Box`
            filter!(v -> typevar_positions(v::TypeVar, ub, IN_TUPLE) & IN_TUPLE == 0, find_free_typevars(ub))
        end
        widened = rewrap_fieldtype(ub, rewrap_free_typevars(ub, invariant))
        widened === ub && break
        # Look again, since a variable can come out of the bound of a replaced one:
        # with `S<:Tuple{T,T}`, `Union{S,Vector{T}}` is now `Union{Tuple{T,T},Vector{T}}`
        ub = widened
    end
    return ub
end

# test if non-Type, non-TypeVar `x` can be used to parameterize a type
valid_tparam(@nospecialize(x)) = valid_typeof_tparam(typeof(x))

function compatible_vatuple(a::DataType, b::DataType)
    vaa = a.parameters[end]
    vab = b.parameters[end]
    if !(isvarargtype(vaa) && isvarargtype(vab))
        return isvarargtype(vaa) == isvarargtype(vab)
    end
    isdefined(vaa, :N) || return !isdefined(vab, :N)
    isdefined(vab, :N) || return false
    return vaa.N === vab.N
end

# return an upper-bound on type `a` with type `b` removed
# and also any contents that are not valid type tags on any objects
# such that `return <: a` && `Union{return, b} == Union{a, b}`
function typesubtract(@nospecialize(a), @nospecialize(b), max_union_splitting::Int)
    if a <: b && isnotbrokensubtype(a, b)
        return Bottom
    end
    ua = unwrap_unionall(a)
    if isa(ua, Union)
        uua = typesubtract(rewrap_unionall(ua.a, a), b, max_union_splitting)
        uub = typesubtract(rewrap_unionall(ua.b, a), b, max_union_splitting)
        ret = Union{valid_as_lattice(uua, true) ? uua : Union{},
                    valid_as_lattice(uub, true) ? uub : Union{}}
        # wrapping each member on its own can make a variable diagonal and lose values
        ua !== a && !(a <: Union{ret, b}) && return a
        return ret
    elseif a isa DataType
        ub = unwrap_unionall(b)
        if ub isa DataType
            if a.name === ub.name === Tuple.name && length(a.parameters) == length(ub.parameters)
                if 1 < unionsplitcost(JLTypeLattice(), a.parameters) <= max_union_splitting
                    ta = switchtupleunion(a)
                    return typesubtract(Union{ta...}, b, 0)
                elseif b isa DataType
                    if !compatible_vatuple(a, b)
                        return a
                    end
                    # if exactly one element is not bottom after calling typesubtract
                    # then the result is all of the elements as normal except that one
                    notbottom = fill(false, length(a.parameters))
                    for i = 1:length(notbottom)
                        ap = unwrapva(a.parameters[i])
                        bp = unwrapva(b.parameters[i])
                        notbottom[i] = !(ap <: bp && isnotbrokensubtype(ap, bp))
                    end
                    let i = findfirst(notbottom)
                        if i !== nothing && findnext(notbottom, i + 1) === nothing
                            ta = collect(a.parameters)
                            ap = a.parameters[i]
                            bp = b.parameters[i]
                            (isvarargtype(ap) || isvarargtype(bp)) && return a
                            ta[i] = typesubtract(ap, bp, min(2, max_union_splitting))
                            ta[i] === Union{} && return Union{}
                            return Tuple{ta...}
                        end
                    end
                end
            end
        end
    end
    return a # TODO: improve this bound?
end

_typename(@nospecialize a) = Union{}
_typename(::TypeVar) = Core.TypeName
function _typename(a::Union)
    ta = _typename(a.a)
    tb = _typename(a.b)
    ta === tb && return ta # same type-name
    (ta === Union{} || tb === Union{}) && return Union{} # threw an error
    (ta isa Const && tb isa Const) && return Union{} # will throw an error (different type-names)
    return Core.TypeName # uncertain result
end
_typename(union::UnionAll) = _typename(union.body)
_typename(a::DataType) = Const(a.name)
_typename(a::Union{TypeEq,Core.TypeEgal}) = Core.TypeName # Base adds methods for these

function tuple_tail_elem(𝕃::AbstractLattice, @nospecialize(init), ct::Vector{Any})
    t = init
    for x in ct
        # FIXME: this is broken: it violates subtyping relations and creates invalid types with free typevars
        t = tmerge(𝕃, t, unwraptv(unwrapva(x)))
    end
    return Vararg{widenconst(t)}
end

# Given `fargs` from `ArgInfo` and optionally `argtypes`, compute alias groups
# for argument positions. Returns `nothing` when no aliasing is possible (both
# callers treat this as the identity grouping), otherwise a `Vector{Int}` where
# `groups[i]` is the index of the leader for position `i`. `groups[i] == i` means
# leader (or non-aliased); `groups[i] < i` means follower.
#
# Aliasing is detected from two sources:
# 1. IR identity: same `SlotNumber`/`SSAValue` in `fargs`
# 2. `MustAlias` in `argtypes`: same `(slot, ssadef, fldidx)` means same value
function compute_alias_groups(
        na::Int,
        fargs::Union{Nothing,Vector{Any}},
        argtypes::Union{Nothing,Vector{Any}}
    )
    # Fast path: skip the allocation when no aliasing is possible (the common
    # case on the inference hot path).
    any_alias_candidate(na, fargs, argtypes) || return nothing
    groups = Vector{Int}(undef, na)
    for i = 1:na
        groups[i] = i
    end
    fargs !== nothing && merge_fargs_alias_groups!(groups, fargs)
    argtypes !== nothing && merge_mustalias_groups!(groups, argtypes)
    return groups
end

# Cheap, non-allocating necessary condition for a non-identity grouping: a shared
# `SlotNumber`/`SSAValue` in `fargs`, or at least two `MustAlias` in `argtypes`.
# Over-approximating only costs a needless allocation, never correctness.
function any_alias_candidate(
        na::Int,
        fargs::Union{Nothing,Vector{Any}},
        argtypes::Union{Nothing,Vector{Any}}
    )
    if fargs !== nothing
        for i = 1:na
            arg_i = fargs[i]
            if arg_i isa SlotNumber || arg_i isa SSAValue
                for j in 1:i-1
                    fargs[j] === arg_i && return true
                end
            end
        end
    end
    if argtypes !== nothing
        nmustalias = 0
        for i = 1:na
            if argtypes[i] isa MustAlias
                nmustalias += 1
                nmustalias == 2 && return true
            end
        end
    end
    return false
end

# Detect aliasing from IR identity: same `SlotNumber`/`SSAValue` in `fargs`.
function merge_fargs_alias_groups!(groups::Vector{Int}, fargs::Vector{Any})
    for i = 1:length(groups)
        arg_i = fargs[i]
        if arg_i isa SlotNumber || arg_i isa SSAValue
            for j in 1:i-1
                if fargs[j] === arg_i
                    groups[i] = groups[j]
                    break
                end
            end
        end
    end
    return groups
end

# Detect additional aliasing from `MustAlias` lattice elements in `argtypes`:
# two positions with the same `(slot, ssadef, fldidx)` must refer to the same value.
function merge_mustalias_groups!(groups::Vector{Int}, argtypes::Vector{Any})
    for i = 1:length(groups)
        groups[i] == i || continue # already a follower
        ti = argtypes[i]
        ti isa MustAlias || continue
        for j in 1:i-1
            groups[j] == j || continue # only match against leaders
            tj = argtypes[j]
            tj isa MustAlias || continue
            if ti.slot == tj.slot && ti.ssadef == tj.ssadef && ti.fldidx == tj.fldidx
                # Merge: make j the leader for i, and re-point any
                # existing followers of i to j as well
                for k in i:length(groups)
                    if groups[k] == i
                        groups[k] = j
                    end
                end
                break
            end
        end
    end
    return groups
end

# Gives a cost function over the effort to switch a tuple-union representation
# as a cartesian product, relative to the size of the original representation.
# Thus, we count the longest element as being roughly invariant to being inside
# or outside of the Tuple/Union nesting, though somewhat more expensive to be
# outside than inside because the representation is larger (because it
# informs the callee whether any splitting is possible).
function unionsplitcost(𝕃::AbstractLattice, argtypes::Union{SimpleVector,Vector{Any}};
                        fargs::Union{Nothing,Vector{Any}}=nothing)
    na = length(argtypes)
    groups = compute_alias_groups(na, fargs, argtypes isa Vector{Any} ? argtypes : nothing)
    nu = 1
    max = 2
    for i in 1:na
        # skip followers: their type is constrained by their leader
        if groups !== nothing && groups[i] != i
            continue
        end
        ti = argtypes[i]
        if has_extended_unionsplit(𝕃) && !isvarargtype(ti)
            ti = widenconst_split(ti)
        end
        if isa(ti, Union)
            nti = unionlen(ti)
            if nti > max
                max, nti = nti, max
            end
            nu, ovf = Core.Intrinsics.checked_smul_int(nu, nti)
            ovf && return typemax(Int)
        end
    end
    return nu
end

# take a Tuple where one or more parameters are Unions
# and return an array such that those Unions are removed
# and `Union{return...} == ty`
function switchtupleunion(@nospecialize(ty))
    tparams = (unwrap_unionall(ty)::DataType).parameters
    return _switchtupleunion(JLTypeLattice(), Any[tparams...], length(tparams), [], ty)
end

function switchtupleunion(𝕃::AbstractLattice, argtypes::Vector{Any};
                          fargs::Union{Nothing,Vector{Any}}=nothing)
    na = length(argtypes)
    groups = compute_alias_groups(na, fargs, argtypes)
    return _switchtupleunion(𝕃, argtypes, na, [], nothing, groups)
end

function _switchtupleunion(𝕃::AbstractLattice, t::Vector{Any}, i::Int, tunion::Vector{Any},
                           @nospecialize(origt), groups::Union{Nothing,Vector{Int}}=nothing)
    if i == 0
        if origt === nothing
            push!(tunion, copy(t))
        else
            tpl = rewrap_unionall(Tuple{t...}, origt)
            push!(tunion, tpl)
        end
        return tunion
    end

    if groups !== nothing && groups[i] != i
        # If this position is a follower (aliased to an earlier position),
        # its type is already set by the leader — just recurse without iterating.
        _switchtupleunion(𝕃, t, i - 1, tunion, origt, groups)
    else
        origti = ti = t[i]
        followers = Int[]
        if groups !== nothing
            for j in 1:length(t)
                if groups[j] == i # Collect follower indices for this leader
                    push!(followers, j)
                end
            end
        end
        # TODO Generalize this to allow callsite union-splitting of MustAlias
        if isa(ti, Union)
            origtypes = Any[t[j] for j in followers]
            for ty in uniontypes(ti)
                t[i] = ty
                for j in followers
                    t[j] = ty
                end
                _switchtupleunion(𝕃, t, i - 1, tunion, origt, groups)
            end
            t[i] = origti
            for (k, j) in enumerate(followers)
                t[j] = origtypes[k]
            end
        elseif (has_extended_unionsplit(𝕃) && !isa(ti, Const) && !isvarargtype(ti) &&
            (wty = widenconst(ti); isa(wty, Union)))
            origtypes = Any[t[j] for j in followers]
            for ty in uniontypes(wty)
                t[i] = ty
                for j in followers
                    t[j] = ty
                end
                _switchtupleunion(𝕃, t, i - 1, tunion, origt, groups)
            end
            t[i] = origti
            for (k, j) in enumerate(followers)
                t[j] = origtypes[k]
            end
        else
            _switchtupleunion(𝕃, t, i - 1, tunion, origt, groups)
        end
    end
    return tunion
end

# unioncomplexity estimates the number of calls to `tmerge` to obtain the given type by
# counting the Union instances, taking also into account those hidden in a Tuple or UnionAll
unioncomplexity(@nospecialize x) = _unioncomplexity(x)::Int
function _unioncomplexity(@nospecialize x)
    if isa(x, DataType)
        x.name === Tuple.name || return 0
        c = 0
        for ti in x.parameters
            c = max(c, unioncomplexity(ti))
        end
        return c
    elseif isa(x, Union)
        return unioncomplexity(x.a) + unioncomplexity(x.b) + 1
    elseif isa(x, UnionAll)
        return max(unioncomplexity(x.body), unioncomplexity(x.var.ub))
    elseif isa(x, TypeofVararg)
        return isdefined(x, :T) ? unioncomplexity(x.T) + 1 : 1
    else
        return 0
    end
end

function unionall_depth(@nospecialize ua) # aka subtype_env_size
    depth = 0
    while ua isa UnionAll
        depth += 1
        ua = ua.body
    end
    return depth
end

function unwraptv_ub(@nospecialize t)
    while isa(t, TypeVar)
        t = t.ub
    end
    return t
end
const unwraptv = unwraptv_ub

"""
    is_identity_free_argtype(argtype)::Bool

Return `true` if the `argtype` object is identity free in the sense that this type or any
reachable through its fields has non-content-based identity (see `Base.isidentityfree`).
This query is specifically designed for `adjust_effects`, enabling it to refine the
`:consistent` effect property tainted by mutable allocation(s) within the analyzed call
graph when the return value type is `is_identity_free_argtype`, ensuring that the allocated
mutable objects are never returned.
"""
is_identity_free_argtype(@nospecialize ty) = is_identity_free_type(widenconst_split(ignorelimited(ty)))
is_identity_free_type(@nospecialize ty) = isidentityfree(ty)

"""
    is_immutable_argtype(argtype)::Bool

Return `true` if the `argtype` object is known to be immutable.
This query is specifically designed for `getfield_effects` and `isdefined_effects`, allowing
them to prove `:consistent`-cy of `getfield` / `isdefined` calls when applied to immutable
objects. Otherwise, we need to additionally prove that the non-immutable object is not a
global object to prove the `:consistent`-cy.
"""
is_immutable_argtype(@nospecialize argtype) = is_immutable_type(widenconst_split(ignorelimited(argtype)))
is_immutable_type(@nospecialize ty) = _is_immutable_type(unwrap_unionall(ty))
function _is_immutable_type(@nospecialize ty)
    if isa(ty, Union)
        return _is_immutable_type(ty.a) && _is_immutable_type(ty.b)
    end
    isa(ty, TypeVar) && return is_immutable_type(ty.ub)
    isType(ty) && return false
    return !isabstracttype(ty) && !ismutabletype(ty)
end

"""
    is_mutation_free_argtype(argtype)::Bool

Return `true` if `argtype` object is mutation free in the sense that no mutable memory
is reachable from this type (either in the type itself) or through any fields
(see `Base.ismutationfree`).
This query is specifically written for analyzing the `:inaccessiblememonly` effect property
and is supposed to improve the analysis accuracy by not tainting the `:inaccessiblememonly`
property when there is access to mutation-free global object.
"""
is_mutation_free_argtype(@nospecialize(argtype)) =
    is_mutation_free_type(widenconst_split(ignorelimited(argtype)))
is_mutation_free_type(@nospecialize ty) = ismutationfree(ty)
