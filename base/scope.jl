# This file is a part of Julia. License is MIT: https://julialang.org/license

# Early definitions of the dynamic-scope types used by `Core.current_scope()`.
# The user-facing API lives in the `ScopedValues` module (scopedvalues.jl, included
# much later in bootstrap); the types live here so that early Base code — in
# particular the cancellation machinery (`cancellation.jl`) — can resolve
# scoped state during bootstrap.

"""
    AbstractScopedValue{T}

Abstract base type for scoped values that propagate values across
dynamic scopes. All scoped value types must extend this abstract type.

See also: [`ScopedValues.ScopedValue`](@ref), [`ScopedValues.LazyScopedValue`](@ref)

!!! compat "Julia 1.13"
    AbstractScopedValue requires Julia 1.13+.
"""
abstract type AbstractScopedValue{T} end

const ScopeStorage = PersistentDict{AbstractScopedValue, Any}

struct Scope
    values::ScopeStorage
    # Whether `values` holds nothing but `CANCEL_TOKEN`. That is the scope which scripts
    # and the REPL run in, so reads of all other scoped values skip the lookup there.
    only_cancel_token::Bool
    Scope(values::ScopeStorage, only_cancel_token::Bool) = new(values, only_cancel_token)
end

Scope(scope::Scope) = scope

function Scope(parent::Union{Nothing, Scope}, key::AbstractScopedValue{T}, value) where T
    val = convert(T, value)
    is_cancel_token = key isa CancelTokenKey
    if parent === nothing
        return Scope(ScopeStorage(key=>val), is_cancel_token)
    end
    return Scope(ScopeStorage(parent.values, key=>val), is_cancel_token && parent.only_cancel_token)
end

function Scope(scope, pair::Pair{<:AbstractScopedValue})
    return Scope(scope, pair...)
end

function Scope(scope, pair1::Pair{<:AbstractScopedValue}, pair2::Pair{<:AbstractScopedValue}, pairs::Pair{<:AbstractScopedValue}...)
    # Unroll this loop through recursion to make sure that
    # our compiler optimization support works
    return Scope(Scope(scope, pair1...), pair2, pairs...)
end
Scope(::Nothing) = nothing
