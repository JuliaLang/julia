# This file is a part of Julia. License is MIT: https://julialang.org/license

#####################
# structs/constants #
#####################

# N.B.: Const/PartialStruct/InterConditional/InterMustAlias/PartialTask are defined in Core,
# to allow them to be used inside the global code cache.
import Core: Const, InterConditional, PartialStruct, InterMustAlias, PartialTask


# Narrow `x` by the `LimitedAccuracy` of `y`. If `y` is limited, return `x` limited by the
# causes of `y` (and of `x`, if any). Otherwise return `x` unchanged.
@nospecializeinfer function narrow_limited_typ(@nospecialize(x), @nospecialize(y))
    y isa LimitedAccuracy || return x
    x isa LimitedAccuracy && return LimitedAccuracy(x.typ, union!(copy(x.causes), y.causes))
    return LimitedAccuracy(x, copy(y.causes))
end

"""
    cnd::Conditional

The type of this value might be `Bool`.
However, to enable a limited amount of back-propagation,
we also keep some information about how this `Bool` value was created.
In particular, if you branch on this value, then may assume that in the true branch,
the type of `SlotNumber(cnd.slot)` will be limited by `cnd.thentype`
and in the false branch, it will be limited by `cnd.elsetype`.
Example:
```julia
let cond = isa(x::Union{Int, Float}, Int)::Conditional(x, _, Int, Float)
    if cond
       # May assume x is `Int` now
    else
       # May assume x is `Float` now
    end
end
```
"""
struct Conditional
    slot::Int
    ssadef::Int
    thentype
    elsetype
    # `isdefined` indicates this `Conditional` is from `@isdefined slot`, implying that
    # the `undef` information of `slot` can be improved in the then branch.
    # Since this is only beneficial for local inference, it is not translated into `InterConditional`.
    isdefined::Bool
    function Conditional(slot::Int, ssadef::Int, @nospecialize(thentype), @nospecialize(elsetype);
                         isdefined::Bool=false)
        assert_nested_slotwrapper(thentype)
        assert_nested_slotwrapper(elsetype)
        limited = narrow_limited_typ(narrow_limited_typ(Bool, elsetype), thentype)
        limited isa LimitedAccuracy && return limited
        return new(slot, ssadef, thentype, elsetype, isdefined)
    end
end
Conditional(var::SlotNumber, ssadef::Int, @nospecialize(thentype), @nospecialize(elsetype); isdefined::Bool=false) =
    Conditional(slot_id(var), ssadef, thentype, elsetype; isdefined)

const AnyConditional = Union{Conditional,InterConditional}
function InterConditional(cnd::Conditional)
    @assert cnd.ssadef == 0
    InterConditional(cnd.slot, cnd.thentype, cnd.elsetype)
end

"""
    alias::MustAlias

This lattice element wraps a reference to object field while recording the identity of the
parent object. It allows certain constraints that can be imposed on the object field type
by built-in functions like `isa` and `===` to be propagated to another reference to the
same object field.
One important note is that this lattice element assumes the invariant that the field of
wrapped slot object never changes until the slot object is re-assigned. This means, the
wrapped object field should be constant as inference currently doesn't track any memory
effects on per-object basis. Particularly `maybe_const_fldidx` has the task of checking if
a given lattice element is eligible to be wrapped by `MustAlias`. Example:
```julia
let alias = getfield(x::Some{Union{Nothing,String}}, :value)::MustAlias(x, Some{Union{Nothing,String}}, 1, Union{Nothing,String})
    if alias === nothing
        # May assume `getfield(x, :value)` is `nothing` now
    else
        # May assume `getfield(x, :value)` is `::String` now
    end
end
```
N.B. currently this lattice element is only used in abstractinterpret, not in optimization
"""
struct MustAlias
    slot::Int
    ssadef::Int
    vartyp::Any
    fldidx::Int
    fldtyp::Any
    function MustAlias(slot::Int, ssadef::Int, @nospecialize(vartyp), fldidx::Int, @nospecialize(fldtyp))
        assert_nested_slotwrapper(vartyp)
        assert_nested_slotwrapper(fldtyp)
        # @assert !isalreadyconst(vartyp) "vartyp is already const"
        # @assert !isalreadyconst(fldtyp) "fldtyp is already const"
        limited = narrow_limited_typ(fldtyp, vartyp)
        limited isa LimitedAccuracy && return limited
        return new(slot, ssadef, vartyp, fldidx, fldtyp)
    end
end
MustAlias(var::SlotNumber, ssadef::Int, @nospecialize(vartyp), fldidx::Int, @nospecialize(fldtyp)) =
    MustAlias(slot_id(var), ssadef, vartyp, fldidx, fldtyp)

const AnyMustAlias = Union{MustAlias,InterMustAlias}
function InterMustAlias(alias::MustAlias)
    @assert alias.ssadef == 0
    limited = narrow_limited_typ(alias.fldtyp, alias.vartyp)
    limited isa LimitedAccuracy && return limited
    InterMustAlias(alias.slot, alias.vartyp, alias.fldidx, alias.fldtyp)
end

# Return an alias of the same field as `alias`, with `vartyp` and `fldtyp` replaced.
# Not a constructor method: `InterMustAlias` is a `Core` type shared by all `Compiler`s.
update_mustalias(alias::MustAlias;
    @nospecialize(vartyp = alias.vartyp), @nospecialize(fldtyp = alias.fldtyp)) =
    MustAlias(alias.slot, alias.ssadef, vartyp, alias.fldidx, fldtyp)
update_mustalias(alias::InterMustAlias;
    @nospecialize(vartyp = alias.vartyp), @nospecialize(fldtyp = alias.fldtyp)) =
    InterMustAlias(alias.slot, vartyp, alias.fldidx, fldtyp)

struct PartialTypeVar
    tv::TypeVar
    # N.B.: Currently unused, but would allow turning something back
    # into Const, if the bounds are pulled out of this TypeVar
    lb_certain::Bool
    ub_certain::Bool
    PartialTypeVar(tv::TypeVar, lb_certain::Bool, ub_certain::Bool) = new(tv, lb_certain, ub_certain)
end

struct StateUpdate
    var::SlotNumber
    vtype::VarState
end

"""
Similar to `StateUpdate`, except with the additional guarantee that object identity
is preserved by the update (i.e. `x (before) === x (after)`).
"""
struct StateRefinement
    slot::Int
    # XXX: This should be an intersection of the old type with the new
    #      (i.e. newtyp ⊑ oldtyp)
    newtyp
    undef::Bool

    StateRefinement(slot::Int, @nospecialize(newtyp), undef::Bool) = new(slot, newtyp, undef)
end

"""
    struct LimitedAccuracy

A `LimitedAccuracy` lattice element is used to indicate that the true inference
result was approximate due to heuristic termination of a recursion. For example,
consider two call stacks starting from `A` and `B` that look like:

    A -> C -> A -> D
    B -> C -> A -> D

In the first case, inference may have decided that `A->C->A` constitutes a cycle,
widening the result it obtained for `C`, even if it might otherwise have been
able to obtain a result. In this case, the result inferred for `C` will be
annotated with this lattice type to indicate that the obtained result is an
upper bound for the non-limited inference. In particular, this means that the
call stack originating at `B` will re-perform inference without being poisoned
by the potentially inaccurate result obtained during the inference of `A`.

N.B.: We do *not* take any efforts to ensure the reverse. For example, if `B`
is inferred first, then we may cache a precise result for `C` and re-use this
result while inferring `A`, even if inference of `A` would have not been able
to obtain this result due to limiting. This is undesirable, because it makes
some inference results order dependent, but there it is unclear how this situation
could be avoided.

A `LimitedAccuracy` element wraps another lattice element (let's call it `T`)
and additionally tracks the `causes` due to which limitation occurred. As a
lattice element, `LimitedAccuracy(T)` is considered ε smaller than the
corresponding lattice element `T`, but in particular, all lattice elements that
are `⊑ T` (but not equal `T`) are also `⊑ LimitedAccuracy(T)`.

The `causes` list is used to determine whether a particular cause of limitation is
inevitable and if so, widening `LimitedAccuracy(T)` back to `T`. For example,
in the call stacks above, if any call to `A` always leads back to `A`, then
it does not matter whether we start at `A` or reach it via `B`: Any inference
that reaches `A` will always hit the same limitation and the result may thus
be cached.
"""
struct LimitedAccuracy
    typ
    causes::IdSet{InferenceState}
    function LimitedAccuracy(@nospecialize(typ), causes::IdSet{InferenceState})
        @assert !isa(typ, LimitedAccuracy) "found nested LimitedAccuracy"
        return new(typ, causes)
    end
end
LimitedAccuracy(@nospecialize(T), ::Nothing) = T

"""
    struct NotFound end
    const NOT_FOUND = NotFound()

A special singleton that represents a variable has not been analyzed yet.
Particularly, all SSA value types are initialized as `NOT_FOUND` when creating a new `InferenceState`.
Note that this is only used for `smerge`, which updates abstract state `VarTable`,
and thus we don't define the lattice for this.
"""
struct NotFound end

const NOT_FOUND = NotFound()

#################
# lattice logic #
#################

# slot wrappers
# =============

@nospecializeinfer function assert_nested_slotwrapper(@nospecialize t)
    @assert !(t isa Conditional)      "found nested Conditional"
    @assert !(t isa InterConditional) "found nested InterConditional"
    @assert !(t isa MustAlias)        "found nested MustAlias"
    @assert !(t isa InterMustAlias)   "found nested InterMustAlias"
    return t
end

@nospecializeinfer function widenslotwrapper(@nospecialize typ)
    if isa(typ, AnyConditional)
        return widenconditional(typ)
    elseif isa(typ, AnyMustAlias)
        return widenmustalias(typ)
    end
    return typ
end

# Conditional
# ===========

@nospecializeinfer function widenconditional(@nospecialize typ)
    if isa(typ, AnyConditional)
        if typ.thentype === Union{}
            return Const(false)
        elseif typ.elsetype === Union{}
            return Const(true)
        else
            return Bool
        end
    elseif isa(typ, LimitedAccuracy)
        error("unhandled LimitedAccuracy")
    end
    return typ
end
@nospecializeinfer function widenwrappedconditional(@nospecialize typ)
    if isa(typ, LimitedAccuracy)
        return LimitedAccuracy(widenconditional(typ.typ), typ.causes)
    end
    return widenconditional(typ)
end

# `Conditional` and `InterConditional` are valid in opposite contexts
# (i.e. local inference and inter-procedural call), as such they will never be compared
@nospecializeinfer issubconditional(𝕃::AbstractLattice, a::Conditional, b::Conditional) =
    _issubconditional(𝕃, a, b, #=check_isdefined=#true)
@nospecializeinfer issubconditional(𝕃::AbstractLattice, a::InterConditional, b::InterConditional) =
    _issubconditional(𝕃, a, b, #=check_isdefined=#false)
@nospecializeinfer function _issubconditional(𝕃::AbstractLattice, a::C, b::C, check_isdefined::Bool) where C<:AnyConditional
    if is_same_conditionals(a, b)
        if ⊑(𝕃, a.thentype, b.thentype)
            if ⊑(𝕃, a.elsetype, b.elsetype)
                if !check_isdefined || a.isdefined ≥ b.isdefined
                    return true
                end
            end
        end
    end
    return false
end

is_same_conditionals(a::Conditional, b::Conditional) = a.slot == b.slot && a.ssadef == b.ssadef
is_same_conditionals(a::C, b::C) where C<:AnyConditional = a.slot == b.slot

@nospecializeinfer is_lattice_bool(lattice::AbstractLattice, @nospecialize(typ)) = typ !== Bottom && ⊑(lattice, typ, Bool)

maybe_extract_const_bool(c::Const) = (val = c.val; isa(val, Bool)) ? val : nothing
function maybe_extract_const_bool(c::AnyConditional)
    (c.thentype === Bottom && !(c.elsetype === Bottom)) && return false
    (c.elsetype === Bottom && !(c.thentype === Bottom)) && return true
    nothing
end
@nospecializeinfer maybe_extract_const_bool(@nospecialize c) = nothing

# MustAlias
# =========

@nospecializeinfer function widenmustalias(@nospecialize typ)
    if isa(typ, AnyMustAlias)
        return typ.fldtyp
    elseif isa(typ, LimitedAccuracy)
        error("unhandled LimitedAccuracy")
    end
    return typ
end
@nospecializeinfer function widenwrappedmustalias(@nospecialize typ)
    if isa(typ, LimitedAccuracy)
        return LimitedAccuracy(widenmustalias(typ.typ), typ.causes)
    end
    return widenmustalias(typ)
end

@nospecializeinfer function isalreadyconst(@nospecialize t)
    isa(t, Const) && return true
    issingletontype(t) && return true
    return isconstType(t)
end

@nospecializeinfer function maybe_const_fldidx(@nospecialize(objtyp), @nospecialize(fldval))
    t = widenconst(objtyp)
    if isa(fldval, Int)
        fldidx = fldval
    elseif isa(fldval, Symbol)
        isa(t, DataType) || isa(t, UnionAll) || return nothing
        fldidx = fieldindex(t, fldval, false)
    else
        return nothing
    end
    fldidx == 0 && return nothing
    isconst(t, fldidx) || return nothing
    fldcnt = fieldcount_noerror(t)
    (fldcnt === nothing || fldcnt == 0) && return nothing
    return fldidx
end

@nospecializeinfer function form_mustalias_refinement(alias::MustAlias, @nospecialize(newtyp))
    newtyp === Union{} && return nothing
    (; vartyp, fldidx) = alias
    if isa(vartyp, PartialStruct)
        fields = copy(vartyp.fields)
        undefs = copy(_getundefs(vartyp))
        if 1 ≤ fldidx ≤ length(fields)
            fields[fldidx] = newtyp
            undefs[fldidx] = false
        end
        return PartialStruct(fallback_lattice, vartyp.typ, undefs, fields)
    else
        vartyp_widened = widenconst(vartyp)
        fields = Any[]
        for i in 1:fieldcount(vartyp_widened)
            push!(fields, i == fldidx ? newtyp : fieldtype(vartyp_widened, i))
        end
        undefs = partialstruct_init_undefs(vartyp_widened, fields)
        undefs === nothing && return nothing
        return PartialStruct(fallback_lattice, vartyp_widened, undefs, fields)
    end
end

@nospecializeinfer function form_mustalias_conditional(alias::MustAlias, @nospecialize(thentype), @nospecialize(elsetype))
    thentype_r = thentype === Bottom ? Bottom : form_mustalias_refinement(alias, thentype)
    elsetype_r = elsetype === Bottom ? Bottom : form_mustalias_refinement(alias, elsetype)
    thentype_r === nothing && (thentype_r = Bottom)
    elsetype_r === nothing && (elsetype_r = Bottom)
    return Conditional(alias.slot, alias.ssadef, thentype_r, elsetype_r)
end

function issubalias(a::AnyMustAlias, b::AnyMustAlias)
    return is_same_alias(a, b) &&
        a.vartyp ⊑ b.vartyp && a.fldtyp ⊑ b.fldtyp
end

is_same_alias(a::MustAlias, b::MustAlias) =
    a.slot == b.slot && a.ssadef == b.ssadef && a.fldidx == b.fldidx
is_same_alias(a::InterMustAlias, b::InterMustAlias) = a.slot == b.slot && a.fldidx == b.fldidx
is_same_alias(@nospecialize(a), @nospecialize(b)) = false

# Narrow `x` by the must-alias information of `y`, if possible.
# Otherwise return x unchanged.
@nospecializeinfer function narrow_mustalias(𝕃::AbstractLattice, @nospecialize(x), @nospecialize(y))
    alias = ignorelimited(y)
    !isa(alias, AnyMustAlias) && return x
    typ = ignorelimited(x)
    typ === Bottom && return x # Union{} is maximally narrow
    isa(typ, AnyMustAlias) && return x # do not attempt to intersect alias information
    isa(typ, AnyConditional) && return x # ... or other wrappers
    # keep a known value as is, like the `getfield` case of `abstract_call_builtin`
    isalreadyconst(typ) && return x
    # this is an intersection with `y`, so keep the limitations of both
    return narrow_limited_typ(narrow_limited_typ(update_mustalias(alias; fldtyp = typ), x), y)
end

# LimitedAccuracy
# ===============

ignorelimited(@nospecialize typ) = typ
ignorelimited(typ::LimitedAccuracy) = typ.typ

# lattice order
# =============

@nospecializeinfer function ⊑(lattice::InferenceLattice, @nospecialize(a), @nospecialize(b))
    ⊑(widenlattice(lattice), ignorelimited(a), ignorelimited(b)) || return false

    isa(b, LimitedAccuracy) || return true

    # We've found that ignorelimited(a) ⊑ ignorelimited(b).
    # Now perform the reverse query to check for equality.
    ab_eq = ⊑(widenlattice(lattice), b.typ, ignorelimited(a))

    if !ab_eq
        # a's unlimited type is strictly smaller than b's
        return true
    end

    # a and b's unlimited types are equal.
    isa(a, LimitedAccuracy) || return false # b is limited, so ε smaller
    return b.causes ⊆ a.causes
end

@nospecializeinfer function ⊑(lattice::AnyConditionalsLattice, @nospecialize(a), @nospecialize(b))
    # Fast paths for common cases
    b === Any && return true
    a === Any && return false
    a === Union{} && return true
    b === Union{} && return false
    ConditionalT = isa(lattice, ConditionalsLattice) ? Conditional : InterConditional
    if isa(a, ConditionalT)
        if isa(b, ConditionalT)
            return issubconditional(lattice, a, b)
        elseif isa(b, Const) && isa(b.val, Bool)
            return maybe_extract_const_bool(a) === b.val
        end
        a = Bool
    elseif isa(b, ConditionalT)
        if isa(a, Const) && isa(a.val, Bool)
            thentype, elsetype = a.val ? (Any, Bottom) : (Bottom, Any)
            a = isa(b, Conditional) ? Conditional(b.slot, b.ssadef, thentype, elsetype) :
                                      InterConditional(b.slot, thentype, elsetype)
            return issubconditional(lattice, a, b)
        end
        return false
    end
    return ⊑(widenlattice(lattice), a, b)
end

@nospecializeinfer function ⊑(𝕃::AnyMustAliasesLattice, @nospecialize(a), @nospecialize(b))
    MustAliasT = isa(𝕃, MustAliasesLattice) ? MustAlias : InterMustAlias
    if isa(a, MustAliasT)
        if isa(b, MustAliasT)
            return issubalias(a, b)
        end
        a = widenmustalias(a)
    elseif isa(b, MustAliasT)
        return a === Union{}
    end
    return ⊑(widenlattice(𝕃), a, b)
end

@nospecializeinfer function ⊑(lattice::PartialsLattice, @nospecialize(a), @nospecialize(b))
    if isa(a, PartialStruct)
        if isa(b, PartialStruct)
            a.typ <: b.typ || return false
            nflds = length(a.fields)
            nflds == length(b.fields) || return false
            for i in 1:nflds
                if !(_getundefs(b)[i] === nothing || _getundefs(a)[i] === _getundefs(b)[i])
                    return false
                end
                af = a.fields[i]
                bf = b.fields[i]
                if i == nflds
                    if isvarargtype(af)
                        # If `af` is vararg, so must bf by the <: above
                        @assert isvarargtype(bf)
                        continue
                    elseif isvarargtype(bf)
                        # If `bf` is vararg, it must match the information
                        # in the type, so there's nothing to check here.
                        continue
                    end
                end
                ⊑(lattice, af, bf) || return false
            end
            return true
        end
        return isa(b, Type) && a.typ <: b
    elseif isa(b, PartialStruct)
        if isa(a, Const)
            widea = widenconst(a)
            isa(widea, DataType) || return false
            wideb = widenconst(b)
            wideb′ = unwrap_unionall(wideb)::DataType
            widea.name === wideb′.name || return false
            if wideb′.name === Tuple.name
                # We can skip the subtype check if b is a Tuple, since in that
                # case, the ⊑ of the elements is sufficient.
                # But for tuple comparisons, we need their lengths to be the same for now.
                # TODO improve accuracy for cases when `b` contains vararg element
                nfields(a.val) == length(b.fields) || return false
            else
                widea <: wideb || return false
            end
            nf = nfields(a.val)
            for i in 1:nf
                bundefᵢ = _getundefs(b)[i]
                bundefᵢ === nothing || field_undef(a, i) === bundefᵢ || return false
                isdefined(a.val, i) || continue # since ∀ T Union{} ⊑ T
                bfᵢ = b.fields[i]
                if i == nf
                    bfᵢ = unwrapva(bfᵢ)
                end
                ⊑(lattice, Const(getfield(a.val, i)), bfᵢ) || return false
            end
            return true
        end
        return a === Union{}
    end
    if isa(b, PartialBox)
        isa(a, PartialBox) || return a === Union{}
        return a.site === b.site && a.contents <: b.contents
    elseif isa(a, PartialBox)
        a = Core.Box
    end
    if isa(a, PartialOpaque)
        if isa(b, PartialOpaque)
            (a.parent === b.parent && a.source === b.source) || return false
            return (widenconst(a) <: widenconst(b)) &&
                ⊑(lattice, a.env, b.env)
        end
        return ⊑(widenlattice(lattice), widenconst(a), b)
    elseif isa(b, PartialOpaque)
        return a === Union{}
    end
    if isa(a, PartialTask)
        if isa(b, PartialTask)
            return ⊑(lattice, a.fetch_type, b.fetch_type)
        end
        return ⊑(widenlattice(lattice), Task, b)
    elseif isa(b, PartialTask)
        return a === Union{}
    end
    return ⊑(widenlattice(lattice), a, b)
end

@nospecializeinfer function ⊑(lattice::ConstsLattice, @nospecialize(a), @nospecialize(b))
    if isa(a, Const)
        if isa(b, Const)
            return a.val === b.val
        end
        # TODO: `b` could potentially be a `PartialTypeVar` here, in which case we might be
        # able to return `true` in more cases; in the meantime, just returning this is the
        # most conservative option.
        return isa(b, Type) && isa(a.val, b)
    elseif isa(b, Const)
        if issingletontype(a)
            return a.instance === b.val
        end
        return a === Union{}
    elseif isa(a, PartialTypeVar)
        isa(b, PartialTypeVar) && return a === b
        return ⊑(widenlattice(lattice), TypeVar, b)
    elseif isa(b, PartialTypeVar)
        return a === Union{}
    end
    return ⊑(widenlattice(lattice), a, b)
end

@nospecializeinfer function is_lattice_equal(lattice::InferenceLattice, @nospecialize(a), @nospecialize(b))
    if isa(a, LimitedAccuracy)
        isa(b, LimitedAccuracy) || return false
        a.causes == b.causes || return false
        a = a.typ
        b = b.typ
    elseif isa(b, LimitedAccuracy)
        return false
    end
    return is_lattice_equal(widenlattice(lattice), a, b)
end

@nospecializeinfer function is_lattice_equal(lattice::AnyConditionalsLattice, @nospecialize(a), @nospecialize(b))
    ConditionalT = isa(lattice, ConditionalsLattice) ? Conditional : InterConditional
    if isa(a, ConditionalT) || isa(b, ConditionalT)
        # TODO: Unwrap these and recurse to is_lattice_equal
        return ⊑(lattice, a, b) && ⊑(lattice, b, a)
    end
    return is_lattice_equal(widenlattice(lattice), a, b)
end

@nospecializeinfer function is_lattice_equal(lattice::PartialsLattice, @nospecialize(a), @nospecialize(b))
    if isa(a, PartialStruct)
        isa(b, PartialStruct) || return false
        length(a.fields) == length(b.fields) || return false
        _getundefs(a) == _getundefs(b) || return false
        widenconst(a) == widenconst(b) || return false
        a.fields === b.fields && return true # fast path
        for i in 1:length(a.fields)
            is_lattice_equal(lattice, a.fields[i], b.fields[i]) || return false
        end
        return true
    end
    isa(b, PartialStruct) && return false
    if isa(a, PartialBox)
        return isa(b, PartialBox) && a.site === b.site && a.contents == b.contents
    end
    isa(b, PartialBox) && return false
    if isa(a, PartialOpaque)
        isa(b, PartialOpaque) || return false
        widenconst(a) == widenconst(b) || return false
        a.source === b.source || return false
        a.parent === b.parent || return false
        return is_lattice_equal(lattice, a.env, b.env)
    end
    isa(b, PartialOpaque) && return false
    if isa(a, PartialTask)
        isa(b, PartialTask) || return false
        return is_lattice_equal(lattice, a.fetch_type, b.fetch_type)
    end
    isa(b, PartialTask) && return false
    return is_lattice_equal(widenlattice(lattice), a, b)
end

@nospecializeinfer function is_lattice_equal(lattice::ConstsLattice, @nospecialize(a), @nospecialize(b))
    a === b && return true
    if a isa Const
        if issingletontype(b)
            return a.val === b.instance
        end
        # N.B. Assumes a === b checked above
        return false
    end
    if b isa Const
        if issingletontype(a)
            return a.instance === b.val
        end
        # N.B. Assumes a === b checked above
        return false
    end
    if isa(a, PartialTypeVar) || isa(b, PartialTypeVar)
        return false
    end
    return is_lattice_equal(widenlattice(lattice), a, b)
end

# lattice operations
# ==================

@nospecializeinfer function tmeet(lattice::PartialsLattice, @nospecialize(v), @nospecialize(t::AnyType))
    if isa(v, PartialStruct)
        has_free_typevars(t) && return v
        widev = widenconst(v)
        ti = typeintersect(widev, t)
        if ti === widev
            return v
        end
        valid_as_lattice(ti, true) || return Bottom
        if widev <: Tuple
            new_fields = Vector{Any}(undef, length(v.fields))
            for i = 1:length(new_fields)
                vfi = v.fields[i]
                if isvarargtype(vfi)
                    new_fields[i] = vfi
                else
                    nfi = new_fields[i] = tmeet(lattice, vfi, widenconst(getfield_tfunc(lattice, t, Const(i))))
                    if nfi === Bottom
                        return Bottom
                    end
                end
            end
            return tuple_tfunc(lattice, new_fields)
        end
        v = widev
    elseif isa(v, PartialOpaque)
        has_free_typevars(t) && return v
        widev = widenconst(v)
        if widev <: t
            return v
        end
        ti = typeintersect(widev, t)
        valid_as_lattice(ti, true) || return Bottom
        return PartialOpaque(ti, v.env, v.parent, v.source)
    elseif isa(v, PartialTask)
        has_free_typevars(t) && return v
        return Task <: t ? v : Bottom
    elseif isa(v, PartialBox)
        has_free_typevars(t) && return v
        return Core.Box <: t ? v : Bottom
    end
    return tmeet(widenlattice(lattice), v, t)
end

@nospecializeinfer function tmeet(lattice::ConstsLattice, @nospecialize(v), @nospecialize(t::AnyType))
    if isa(v, Const)
        if !has_free_typevars(t) && !isa(v.val, t)
            return Bottom
        end
        return v
    end
    tmeet(widenlattice(lattice), widenconst_split(v), t)
end

@nospecializeinfer function tmeet(lattice::ConditionalsLattice, @nospecialize(v), @nospecialize(t::AnyType))
    if isa(v, Conditional)
        if !(Bool <: t)
            return Bottom
        end
        return v
    end
    tmeet(widenlattice(lattice), v, t)
end

@nospecializeinfer function tmeet(𝕃::AnyMustAliasesLattice, @nospecialize(v), @nospecialize(t::AnyType))
    if is_valid_lattice_norec(𝕃, v)
        # The value still is the aliased field, so meet the field type and keep the alias,
        # unless the field value is now known
        fldtyp = tmeet(widenlattice(𝕃), v.fldtyp, t)
        fldtyp === Bottom && return Bottom
        isalreadyconst(fldtyp) && return fldtyp
        return update_mustalias(v; fldtyp)
    end
    return tmeet(widenlattice(𝕃), v, t)
end

@nospecializeinfer function tmeet(lattice::InferenceLattice, @nospecialize(v), @nospecialize(t::AnyType))
    # TODO: This can probably happen and should be handled
    @assert !isa(v, LimitedAccuracy)
    tmeet(widenlattice(lattice), v, t)
end

@nospecializeinfer function tmeet(lattice::InterConditionalsLattice, @nospecialize(v), @nospecialize(t::AnyType))
    # TODO: This can probably happen and should be handled
    @assert !isa(v, AnyConditional)
    tmeet(widenlattice(lattice), v, t)
end


"""
    widenconst(x) -> t::Type

Widens extended lattice element `x` to native `Type` representation.
"""
widenconst(::AnyConditional) = Bool
widenconst(a::AnyMustAlias) = widenconst_split(widenmustalias(a))
# a type value widens to the egality kind, mirroring how `jl_inst_arg_tuple_type`
# keys runtime dispatch (`Const(v) ⊑ TypeEgal{v} ⊑ Type{v}`)
widenconst(c::Const) = (v = c.val; isa(v, Type) ? Core.TypeEgal{v} : typeof(v))
widenconst(::PartialTypeVar) = TypeVar
widenconst(t::Core.PartialStruct) = t.typ
widenconst(t::PartialOpaque) = t.typ
widenconst(t::PartialTask) = Task
widenconst(::PartialBox) = Core.Box
@nospecializeinfer widenconst(@nospecialize t::AnyType) = t
widenconst(::TypeVar) = error("unhandled TypeVar")
widenconst(::TypeofVararg) = error("unhandled Vararg")
widenconst(::LimitedAccuracy) = error("unhandled LimitedAccuracy")

"""
    widenconst_split(x) -> t::Type

`widenconst(x)` for an `x` whose lattice element type is not known statically.
Checks for the common lattice elements first, so that the call avoids a dynamic dispatch
in the common case.
"""
function widenconst_split(@nospecialize x)
    isa(x, AnyType) && return x
    isa(x, Const) && return widenconst(x)
    isa(x, PartialStruct) && return widenconst(x)
    isa(x, AnyConditional) && return Bool
    isa(x, MustAlias) && return widenconst(x)
    return widenconst(x)
end

################
# box tracking #
################

function collect_box_sites!(sites::Vector{BoxSite}, @nospecialize(t))
    t = ignorelimited(t)
    if isa(t, MustAlias) || isa(t, InterMustAlias)
        t = t.fldtyp
    end
    if isa(t, PartialBox)
        contains_is(sites, t.site) || push!(sites, t.site)
    elseif isa(t, PartialStruct)
        for i = 1:length(t.fields)
            collect_box_sites!(sites, t.fields[i])
        end
    end
    return sites
end

# called for almost every value, so avoid allocating
function has_box(@nospecialize(t))
    isa(t, Type) && return false
    isa(t, Const) && return false
    isa(t, PartialBox) && return true
    if isa(t, PartialStruct)
        for i = 1:length(t.fields)
            has_box(t.fields[i]) && return true
        end
        return false
    end
    isa(t, LimitedAccuracy) && return has_box(t.typ)
    (isa(t, MustAlias) || isa(t, InterMustAlias)) && return has_box(t.fldtyp)
    return false
end
function has_box(argtypes::Vector{Any})
    for i = 1:length(argtypes)
        has_box(argtypes[i]) && return true
    end
    return false
end

box_sites(@nospecialize(t)) = has_box(t) ? collect_box_sites!(BoxSite[], t) : nothing

function box_sites(argtypes::Vector{Any})
    has_box(argtypes) || return nothing
    sites = BoxSite[]
    for i = 1:length(argtypes)
        collect_box_sites!(sites, argtypes[i])
    end
    return sites
end

# Give up on the boxes for which a reference is lost when a value of type `from` is given the
# type `to`. Another reference to the same box doesn't make up for it.
function check_box_flow!(@nospecialize(from), @nospecialize(to))
    has_box(from) || return nothing
    from, to = ignorelimited(widenslotwrapper(from)), ignorelimited(widenslotwrapper(to))
    if isa(from, PartialBox) && isa(to, PartialBox)
        from.site === to.site && return nothing
    elseif isa(from, PartialStruct) && isa(to, PartialStruct) && length(from.fields) == length(to.fields)
        for i = 1:length(from.fields)
            check_box_flow!(from.fields[i], to.fields[i])
        end
        return nothing
    end
    return escape_boxes!(box_sites(from))
end

# how many calls to follow a box into before giving up on it
const MAX_BOX_CALLS = 200

function raise_box!(site::BoxSite, @nospecialize(t))
    t <: site.contents && return nothing
    contents = tmerge(JLTypeLattice(), site.contents, t)
    # each new type makes inference revisit the allocation, so limit how many there can be
    site.contents = unionlen(contents) > MAX_TYPEUNION_LENGTH ? Any : contents
    revisit_box_owner!(site)
    return nothing
end
escape_box!(site::BoxSite) = raise_box!(site, Any)
escape_boxes!(::Nothing) = nothing
escape_boxes!(sites::Vector{BoxSite}) = foreach(escape_box!, sites)

function map_boxes(f, @nospecialize(t))
    if isa(t, PartialBox)
        return f(t)
    elseif isa(t, PartialStruct) && has_box(t)
        fields = Any[ map_boxes(f, t.fields[i]) for i = 1:length(t.fields) ]
        return PartialStruct(fallback_lattice, t.typ, copy(_getundefs(t)), fields)
    elseif isa(t, LimitedAccuracy) && has_box(t)
        return LimitedAccuracy(map_boxes(f, t.typ), t.causes)
    end
    return t
end
widenbox(@nospecialize(t)) = map_boxes(::PartialBox -> Core.Box, t)
current_boxes(@nospecialize(t)) = map_boxes(box::PartialBox -> PartialBox(box.site, box.site.contents), t)

####################
# state management #
####################

# If the referenced `ssadef` lost dominance, renumber to the effective phi node
# where sound or otherwise drop the wrapper. This effectively checks the slotwrapper
# validity at the CFG join point, where dominance was lost.
@nospecializeinfer function renumber_slotwrapper(@nospecialize(typ), from::VarTable, to::VarTable, join_pc::Int)
    w = ignorelimited(typ)
    (isa(w, Conditional) || isa(w, MustAlias)) || return typ
    w.ssadef == 0 && return typ # the initial value of an argument is never redefined
    ssadef = from[w.slot].ssadef
    w.ssadef == ssadef == to[w.slot].ssadef && return typ
    if w.ssadef != ssadef
        w = widenslotwrapper(w)
    elseif isa(w, Conditional)
        w = Conditional(w.slot, join_pc, w.thentype, w.elsetype; w.isdefined)
    else
        w = MustAlias(w.slot, join_pc, w.vartyp, w.fldidx, w.fldtyp)
    end
    return isa(typ, LimitedAccuracy) ? LimitedAccuracy(w, typ.causes) : w
end

function smerge(lattice::AbstractLattice, sa::Union{NotFound,VarState}, sb::Union{NotFound,VarState}, join_pc::Int)
    sa === sb && return sa
    sa === NOT_FOUND && return sb
    sb === NOT_FOUND && return sa
    return VarState(tmerge(lattice, sa.typ, sb.typ), sa.ssadef == sb.ssadef ? sa.ssadef : join_pc, sa.undef | sb.undef)
end

@nospecializeinfer @inline function schanged(lattice::AbstractLattice, @nospecialize(n), @nospecialize(o), join_pc::Int)
    n === o && return false
    o === NOT_FOUND && return true
    n === NOT_FOUND && return false
    nv, ov = n::VarState, o::VarState
    return !(nv.undef <= ov.undef && (nv.ssadef === ov.ssadef || ov.ssadef === join_pc) && ⊑(lattice, nv.typ, ov.typ))
end

function stupdate!(lattice::AbstractLattice, state::VarTable, changes::VarTable, join_pc::Int)
    changed = false
    for i = 1:length(state) # before any `ssadef` in `state` is merged
        oldtype = state[i]
        oldtyp = renumber_slotwrapper(oldtype.typ, state, changes, join_pc)
        if oldtyp !== oldtype.typ
            state[i] = VarState(oldtyp, oldtype.ssadef, oldtype.undef)
            changed = true
        end
    end
    for i = 1:length(state)
        newtype = changes[i]
        oldtype = state[i]
        # In addition to computing the type, the merge here computes the "reaching definition"
        # for a slot. The provided `join_pc` is a "virtual" PC, which corresponds to the ϕ-block
        # that would exist at the beginning of the BasicBlock.
        #
        # This effectively applies the "path-convergence criterion" for SSA construction.
        #
        # A slot wrapper follows the definition of its slot through the merge.
        newtyp = renumber_slotwrapper(newtype.typ, changes, state, join_pc)
        newtyp === newtype.typ || (newtype = VarState(newtyp, newtype.ssadef, newtype.undef))
        if schanged(lattice, newtype, oldtype, join_pc)
            state[i] = smerge(lattice, oldtype, newtype, join_pc)
            changed = true
        end
    end
    return changed
end

function stoverwrite!(state::VarTable, newstate::VarTable)
    for i = 1:length(state)
        state[i] = newstate[i]
    end
    return state
end

function stoverwrite1!(state::VarTable, change::StateUpdate)
    # Note: We no longer need to invalidate Conditional/MustAlias in other slots
    # that reference this slot. The ssadef tracking handles this: when a slot is
    # reassigned, its ssadef changes, and any Conditional/MustAlias referencing
    # the old ssadef will be detected as stale by conditional_valid().
    state[slot_id(change.var)] = change.vtype
    return state
end

function strefine1!(state::VarTable, refinement::StateRefinement)
    (; newtyp, undef, slot) = refinement
    state[slot] = VarState(newtyp, state[slot].ssadef, undef)
    return state
end

# The ::AbstractLattice argument is unused and simply serves to disambiguate
# different instances of the compiler that may share the `Core.PartialStruct`
# type.

# Legacy constructor
function Core.PartialStruct(𝕃::AbstractLattice, @nospecialize(typ::Type), fields::Vector{Any})
    undefs = partialstruct_init_undefs(typ, fields)
    undefs === nothing && error("This object never exists at runtime")
    return PartialStruct(𝕃, typ, undefs, fields)
end

function Core.PartialStruct(::AbstractLattice, @nospecialize(typ::Type), undefs::Vector{Union{Nothing,Bool}}, fields::Vector{Any})
    for i = 1:length(fields)
        assert_nested_slotwrapper(fields[i])
    end
    return PartialStruct(typ, undefs, fields)
end

# a special getter for `PartialStruct` to achieve better type stability:
# `(x::PartialStruct).undefs` will be lowered to `getfield(x, :undefs)::Any` otherwise
_getundefs(p::PartialStruct) = Base.getproperty(p, :undefs)

# What is known about whether the `i`-th field is defined, encoded as in `undefs`
field_undef(p::PartialStruct, i::Int) = _getundefs(p)[i]
function field_undef(c::Const, i::Int)
    t = typeof(c.val)
    isconst(t, i) && return !isdefined(c.val, i)
    # Any other field can be assigned later, and precompiled code can run in a process where an
    # earlier assignment didn't happen. So only its type counts, not whether it is defined now.
    i ≤ datatype_min_ninitialized(t) && return false
    ft = fieldtype(t, i)
    return ft === Union{} ? true : isbitstype(ft) ? false : nothing
end
