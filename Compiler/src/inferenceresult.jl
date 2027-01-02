# This file is a part of Julia. License is MIT: https://julialang.org/license

function matching_cache_argtypes(::AbstractLattice, mi::MethodInstance)
    (; def, specTypes) = mi
    return most_general_argtypes(isa(def, Method) ? def : nothing, specTypes)
end

# For `@nospecializeinfer` methods, widen the `@nospecialize`'d argument positions back to
# `cache_argtypes` values to respect the `@nospecializeinfer` semantics.
# Preserve the call-site arity unless the vararg itself is `@nospecialize`'d.
function get_nospecializeinfer_argtypes(argtypes::Vector{Any}, cache_argtypes::Vector{Any},
                                        method::Method)
    is_nospecializeinfer(method) || return argtypes
    nargs = Int(method.nargs)
    new_argtypes = copy(argtypes)
    for i = 1:length(cache_argtypes)
        i_arg = min(i - 1, nargs - 1) # 0-indexed, 0 is the function slot
        if i_arg > 0 && !iszero(method.nospecialize & (1 << (i_arg - 1)))
            if isvarargtype(cache_argtypes[i])
                resize!(new_argtypes, i)
            end
            new_argtypes[i] = cache_argtypes[i]
        end
    end
    return new_argtypes
end

struct SimpleArgtypes
    argtypes::Vector{Any}
end

# Like `SimpleArgtypes`, but allows the argtypes to be wider than the current call.
# As a result, it is not legal to refine the cache result with information more
# precise than what was deducible from the `WidenedSimpleArgtypes`.
struct WidenedArgtypes
    argtypes::Vector{Any}
end

function matching_cache_argtypes(𝕃::AbstractLattice, ::MethodInstance,
                                 simple_argtypes::Union{SimpleArgtypes, WidenedArgtypes},
                                 cache_argtypes::Vector{Any})
    (; argtypes) = simple_argtypes
    given_argtypes = Vector{Any}(undef, length(argtypes))
    for i = 1:length(argtypes)
        given_argtypes[i] = widenslotwrapper(argtypes[i])
    end
    return pick_const_args!(𝕃, given_argtypes, cache_argtypes)
end

function pick_const_arg(𝕃::AbstractLattice, @nospecialize(given_argtype), @nospecialize(cache_argtype))
    if !is_argtype_match(𝕃, given_argtype, cache_argtype, false)
        # prefer the argtype we were given over the one computed from `mi`
        if (isa(given_argtype, PartialStruct) && isa(cache_argtype, Type) &&
            !⊏(𝕃, given_argtype, cache_argtype))
            # if the type information of this `PartialStruct` is less strict than
            # declared method signature, narrow it down using `tmeet`
            given_argtype = tmeet(𝕃, given_argtype, cache_argtype)
        end
        return given_argtype
    else
        return cache_argtype
    end
end

function pick_const_args!(𝕃::AbstractLattice, given_argtypes::Vector{Any}, cache_argtypes::Vector{Any})
    ngiven = length(given_argtypes)
    ncache = length(cache_argtypes)
    if ngiven == 0 || ncache == 0
        return Any[]
    end
    given_va = given_argtypes[end]
    cache_va = cache_argtypes[end]
    if isvarargtype(given_va)
        va = unwrapva(given_va)
        if isvarargtype(cache_va)
            # Process the common prefix, then join
            nprocessargs = max(ngiven-1, ncache-1)
            resize!(given_argtypes, nprocessargs+1)
            given_argtypes[end] = Vararg{pick_const_arg(𝕃, va, unwrapva(cache_va))}
        else
            nprocessargs = ncache
            resize!(given_argtypes, nprocessargs)
        end
        for i = ngiven:nprocessargs
            given_argtypes[i] = va
        end
    elseif isvarargtype(cache_va)
        nprocessargs = ngiven
    else
        @assert ngiven == ncache
        nprocessargs = ngiven
    end
    for i = 1:nprocessargs
        given_argtype = given_argtypes[i]
        cache_argtype = argtype_by_index(cache_argtypes, i)
        given_argtypes[i] = pick_const_arg(𝕃, given_argtype, cache_argtype)
    end
    return given_argtypes
end

function is_argtype_match(𝕃::AbstractLattice,
                          @nospecialize(given_argtype),
                          @nospecialize(cache_argtype),
                          overridden_by_const::Bool)
    if is_forwardable_argtype(𝕃, given_argtype)
        return is_lattice_equal(𝕃, given_argtype, cache_argtype)
    else
        return !overridden_by_const
    end
end

function va_process_argtypes(𝕃::AbstractLattice, given_argtypes::Vector{Any}, nargs::UInt, isva::Bool, mi::MethodInstance)
    nargs = Int(nargs)
    if isva || (!isempty(given_argtypes) && isvarargtype(given_argtypes[end]))
        isva_given_argtypes = Vector{Any}(undef, nargs)
        for i = 1:(nargs-isva)
            newarg = argtype_by_index(given_argtypes, i)
            if isva && has_conditional(𝕃) && isa(newarg, Conditional)
                if newarg.slot > (nargs-isva)
                    newarg = widenconditional(newarg)
                end
            end
            if isva && has_mustalias(𝕃) && isa(newarg, MustAlias)
                if newarg.slot > (nargs-isva)
                    newarg = widenmustalias(newarg)
                end
            end
            isva_given_argtypes[i] = newarg
        end
        if isva
            if length(given_argtypes) < nargs && isvarargtype(given_argtypes[end])
                last = length(given_argtypes)
            else
                last = nargs
                if has_conditional(𝕃)
                    for i = last:length(given_argtypes)
                        newarg = given_argtypes[i]
                        if isa(newarg, Conditional) && newarg.slot > (nargs-isva)
                            given_argtypes[i] = widenconditional(newarg)
                        end
                    end
                end
                if has_mustalias(𝕃)
                    for i = last:length(given_argtypes)
                        newarg = given_argtypes[i]
                        if isa(newarg, MustAlias) && newarg.slot > (nargs-isva)
                            given_argtypes[i] = widenmustalias(newarg)
                        end
                    end
                end
            end
            isva_given_argtypes[nargs] = tuple_tfunc(𝕃, given_argtypes[last:end])
        end
        return isva_given_argtypes
    end
    if length(given_argtypes) != nargs
        println(given_argtypes, " != ", nargs, " for ", mi)
        throw(AssertionError("invalid `given_argtypes` for `mi`"))
    end
    return given_argtypes
end

function most_general_argtypes(method::Union{Method,Nothing}, @nospecialize(specTypes))
    params = (unwrap_unionall(specTypes)::DataType).parameters
    mi_argtypes = Any[params[i] for i = 1:length(params)]
    nargtypes = length(mi_argtypes)
    nargs = isa(method, Method) ? Int(method.nargs) : 0
    if length(mi_argtypes) < nargs && isvarargtype(mi_argtypes[end])
        resize!(mi_argtypes, nargs)
    end
    # Now, we propagate type info from `mi_argtypes` into `cache_argtypes`, improving some
    # type info as we go (where possible). Note that if we're dealing with a varargs method,
    # we already handled the last element of `cache_argtypes` (and decremented `nargs` so that
    # we don't overwrite the result of that work here).
    tail_index = min(nargtypes, nargs)
    for i = 1:nargtypes
        atyp = mi_argtypes[i]
        wasva = false
        if i == nargtypes && isvarargtype(atyp)
            wasva = true
            atyp = unwrapva(atyp)
        end
        atyp = unwraptv(atyp)
        if issingletontype(atyp)
            # replace singleton types with their equivalent Const object
            atyp = Const(atyp.instance)
        elseif isconstType(atyp)
            atyp = Const(type_parameter(atyp))
        else
            atyp = elim_free_typevars(rewrap_unionall(atyp, specTypes))
        end
        mi_argtypes[i] = atyp
        if wasva
            # the vararg also covers the positional arguments after it
            for j = (tail_index+1):(nargs-1)
                mi_argtypes[j] = atyp
            end
            mi_argtypes[end] = Vararg{widenconst(atyp)}
        end
    end
    return mi_argtypes
end

# eliminate free `TypeVar`s in order to make the life much easier down the road:
# at runtime only `Type{...}::DataType` can contain invalid type parameters, and other
# malformed types here are user-constructed type arguments given at an inference entry
# so this function will replace only the malformed `Type{...}::DataType` with `Type`
# and simply replace other possibilities with `Any`
function elim_free_typevars(@nospecialize t)
    if has_free_typevars(t)
        return isType(t) ? Type : Any
    else
        return t
    end
end

# `Base.hash` is not available while bootstrapping the compiler
constprop_hash_mix(x::UInt, h::UInt) =
    h ⊻ (x + (0x9e3779b97f4a7c15 % UInt) + (h << 6) + (h >> 2))

# The maximum number of lattice elements visited to hash argtypes, so that it stays cheap even
# for a large partial struct whose fields share a deeply nested element
const CONSTPROP_HASH_MAX_NODES = 64

"""
    constprop_argtypes_hash(argtypes::Vector{Any}, overridden_by_const::BitVector) -> UInt

Hash `argtypes` at the positions overridden by constant information. This is the key of a
constant propagation result in the buckets of its [`ConstPropCacheGroup`](@ref).
"""
function constprop_argtypes_hash(argtypes::Vector{Any}, overridden_by_const::BitVector)
    h = zero(UInt)
    budget = CONSTPROP_HASH_MAX_NODES
    for i = 1:length(argtypes)
        overridden_by_const[i] || continue
        h, budget = constprop_argtype_hash(argtypes[i], h, budget)
    end
    return h
end

"""
    constprop_argtype_hash(argtype, h::UInt, budget::Int) -> (h::UInt, budget::Int)

Hash `argtype` for bucketing constant propagation results in [`InferenceCache`](@ref).
Lattice elements that are equal in the native lattices must have the same hash, while it is
fine for different elements to collide. So this only distinguishes partial structs by their
fields and constants by their `objectid` when that is consistent with `is_lattice_equal`
(see [`is_constprop_hashable_const`](@ref)), and hashes any other element to the same value.
`budget` is the number of elements that can still be visited. Since lattice-equal elements
have the same shape here, they run out of the budget at the same point.
"""
function constprop_argtype_hash(@nospecialize(argtype), h::UInt, budget::Int)
    budget ≤ 0 && return h, budget
    budget -= 1
    if isa(argtype, Const)
        val = argtype.val
        is_constprop_hashable_const(val) && return constprop_hash_mix(objectid(val), h), budget
    elseif isa(argtype, PartialStruct)
        fields = argtype.fields
        h = constprop_hash_mix(length(fields) % UInt, h)
        for i = 1:length(fields)
            h, budget = constprop_argtype_hash(fields[i], h, budget)
        end
        return h, budget
    end
    return constprop_hash_mix(zero(UInt), h), budget
end

"""
    is_constprop_hashable_const(val) -> Bool

Whether `Const(val)` can be hashed by `objectid(val)` in [`constprop_argtype_hash`](@ref),
i.e. `Const(val)` is lattice-equal only to `Const`s of values that are `===` to `val`, and
`objectid(val)` is consistent with `===`.
"""
function is_constprop_hashable_const(@nospecialize val)
    # `Const(::Bool)` may be lattice-equal to a `Conditional`, and the `Const` of a singleton
    # to its type
    isa(val, Bool) && return false
    T = typeof(val)
    issingletontype(T) && return false
    # `objectid` is consistent with `===` for these values, but may not be for types with
    # type variables, which are mutable objects compared structurally
    isa(val, Type) && return false
    return isbitstype(T) || isa(val, Symbol) || isa(val, String) ||
        (ismutabletype(T) && !isa(val, SimpleVector))
end

"""
    is_constprop_hashable_lattice(𝕃::AbstractLattice) -> Bool

Whether [`constprop_argtype_hash`](@ref) is consistent with `is_lattice_equal` of `𝕃`.
A custom lattice may introduce elements that are equal to native ones, so it needs to opt
in by overloading this, otherwise `constprop_cache_lookup` falls back to a linear search.
"""
is_constprop_hashable_lattice(::AbstractLattice) = false
is_constprop_hashable_lattice(𝕃::Union{InferenceLattice,ConditionalsLattice,MustAliasesLattice,PartialsLattice,ConstsLattice}) =
    is_constprop_hashable_lattice(widenlattice(𝕃))
is_constprop_hashable_lattice(::JLTypeLattice) = true

# Check whether the cached entry `cached` can be used for constant propagation with
# `given_argtypes`: returns `0x00` if not, `0x01` if so, and `0x02` if it matches but is a
# tombstone. Tombstoned entries are not returned as cache items, since they represent
# rejected work (due to LimitedAccuracy), but finding one lets the caller avoid
# re-attempting the same const-prop that would hit the same limit.
function constprop_cache_match(𝕃::AbstractLattice, mi::MethodInstance, cached::InferenceCacheEntry,
                               given_argtypes::Vector{Any}, world::UInt)
    cached_result = cached isa LocalInferenceResult ? cached.result : cached
    cached_result.cache_world == world || return 0x00
    valid_worlds = cached isa LocalInferenceResult ?
        proof_worlds(cached.proof) : cached_result.valid_worlds
    world in valid_worlds || return 0x00
    cache_argtypes = cached_result.argtypes
    nargtypes = length(given_argtypes)
    if length(cache_argtypes) != nargtypes
        # A `MethodInstance` whose `specTypes` ends in an unbounded `Vararg` (i.e. its
        # trailing varargs are not specialized to a fixed arity) can be
        # const-propagated at multiple arities, producing cached results whose
        # `argtypes` differ in length (e.g. one ending in a `Vararg` element, another
        # expanded to concrete arguments). Such entries describe distinct argument
        # refinements, and a query of a different arity cannot reuse them, so skip.
        # Any other length mismatch would indicate a genuine bug.
        @assert isvarargtype((unwrap_unionall(mi.specTypes)::DataType).parameters[end]) "invalid `cache_argtypes` for `mi`"
        return 0x00
    end
    cache_overridden_by_const = cached_result.overridden_by_const
    cache_overridden_by_const === nothing && return 0x00
    cache_overridden_by_const = cache_overridden_by_const::BitVector
    for i in 1:nargtypes
        if !is_argtype_match(𝕃, given_argtypes[i], cache_argtypes[i], cache_overridden_by_const[i])
            return 0x00
        end
    end
    return cached_result.tombstone ? 0x02 : 0x01
end

"""
    constprop_cache_lookup(𝕃::AbstractLattice, mi::MethodInstance, given_argtypes::Vector{Any},
                           cache::InferenceCache, world::UInt)

Look up the first constant propagation result for `mi` in `cache` that can be used for
`given_argtypes`. Returns `missing` if there is no such result but a matching tombstone,
which tells the caller to avoid re-attempting the same const-prop that would hit the same
limit, and `nothing` otherwise.

A cached result matches only if, at each of its positions overridden by constant
information, the given argtype is forwardable and lattice-equal to the cached one (see
`is_argtype_match`), and thus has the same [`constprop_argtype_hash`](@ref). So this only
needs to check the results in the bucket of that hash in each [`ConstPropCacheGroup`](@ref)
of `mi`, and still finds the same result as a linear search over the cache.
"""
function constprop_cache_lookup(𝕃::AbstractLattice, mi::MethodInstance,
                                given_argtypes::Vector{Any}, cache::InferenceCache,
                                world::UInt)
    is_constprop_hashable_lattice(𝕃) ||
        return constprop_cache_lookup_linear(𝕃, mi, given_argtypes, cache, world)
    groups = get(cache.constprop_index, mi, nothing)
    groups === nothing && return nothing
    nargtypes = length(given_argtypes)
    found_idx = 0 # the smallest index of a matching result that is not a tombstone
    found_tombstone = false
    for group in groups
        overridden_by_const = group.overridden_by_const
        # results of a different arity are skipped by `constprop_cache_match`
        length(overridden_by_const) == nargtypes || @goto next_group
        h = zero(UInt)
        budget = CONSTPROP_HASH_MAX_NODES
        for i = 1:nargtypes
            overridden_by_const[i] || continue
            given_argtype = given_argtypes[i]
            # a non-forwardable argtype never matches an overridden one
            is_forwardable_argtype(𝕃, given_argtype) || @goto next_group
            h, budget = constprop_argtype_hash(given_argtype, h, budget)
        end
        indices = get(group.buckets, h, nothing)
        indices === nothing && @goto next_group
        for idx in indices
            found_idx != 0 && idx > found_idx && break
            match = constprop_cache_match(𝕃, mi, cache.results[idx], given_argtypes, world)
            if match === 0x01
                found_idx = idx
                break
            elseif match === 0x02
                found_tombstone = true
            end
        end
        @label next_group
    end
    found_idx != 0 && return cache.results[found_idx]
    return found_tombstone ? missing : nothing
end

function constprop_cache_lookup_linear(𝕃::AbstractLattice, mi::MethodInstance,
                                       given_argtypes::Vector{Any}, cache::InferenceCache,
                                       world::UInt)
    found_tombstone = false
    for idx in get_indices(cache, mi)
        cached = cache.results[idx]
        match = constprop_cache_match(𝕃, mi, cached, given_argtypes, world)
        if match === 0x01
            return cached
        elseif match === 0x02
            found_tombstone = true
        end
    end
    return found_tombstone ? missing : nothing
end
