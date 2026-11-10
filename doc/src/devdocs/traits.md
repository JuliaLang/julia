# Traits and guarded methods

A method for `::CuArray` does not apply to a view of a `CuArray`. A method for
`::SubArray{T,N,<:CuArray}` handles one level of wrapping, but misses a view of an
adjoint. *Traits* let a method dispatch on a label that wrappers can inherit from
their parent. See [`Base.Experimental.@trait`](@ref) and [`Base.Experimental.@guarded`](@ref).

```julia
using LinearAlgebra
using Base.Experimental: @trait, @guarded

struct DeviceMatrix <: AbstractMatrix{Float32} end
Base.size(::DeviceMatrix) = (4, 4)

abstract type Backend end
struct CPU <: Backend end
struct GPU <: Backend end

@trait backend::Backend = CPU
@trait backend(DeviceMatrix) = GPU
@trait backend(Adjoint{T,P}) = backend(P)
@trait backend(SubArray{T,N,P}) = backend(P)

route(a::AbstractArray) = :generic
route(a::SubArray) = :view
@guarded route(a::AbstractArray) where {backend(a)::GPU} = :gpu

route(view(adjoint(zeros(4,4)), :, 1))     # :view
route(view(adjoint(DeviceMatrix()), :, 1)) # :gpu
```

Here `DeviceMatrix` stands in for a device array. The guard tests
`backend(typeof(a)) <: GPU`. The table follows the parent type of the view, then the
parent type of the adjoint, without inspecting any array elements.

## Semantics

A **trait** gives every type one **label**, a concrete subtype of the trait's top. Its table has
at most one entry per type family (`TypeName`):

- A *fixed* entry gives the family a label. On an abstract family it also holds for all
  subtypes, which then cannot have entries: the label of an abstract type is a promise about
  types that do not exist yet.
- A *delegating* entry gives a type the label of one of its type parameters. Only families
  that are not abstract can delegate.
- A family without an entry has the default label.

Delegation uses the label shared by all values of the parameter type. It uses the default
if there is no such label, the type is `Union{}`, or the parameter is a non-type value.
For example, the table above gives `SubArray{Float32,1,DeviceMatrix}` the label `GPU` and
`SubArray{Float32,1,AbstractMatrix{Float32}}` the label `CPU`. A type argument `X` (of type
`Type{X}`) uses the same rule for `X`. No user code runs to compute a label.

A **guard** `backend(dst)::GPU` restricts a method to the calls where the label of `dst` is a
subtype of `GPU`. Guards are part of a method's identity: methods with the same signature and
different guards coexist.

**Specificity.** Dispatch selects a method only if it beats every other applicable
method. Compare two methods in this order.

1. Prefer a method whose signature is at least as specific and whose guards are at
   least as narrow, with a strict advantage in at least one. For example, a guard on
   `route(::AbstractArray)` beats the same signature without a guard.
2. If neither wins, compare the labels each method requires. For each argument and
   trait guarded by either method, start with the labels allowed by the signature and
   intersect them with any explicit guard. Prefer a method that requires a subset of
   the other's labels in every position and a strict subset in at least one.
3. If the required labels are equal, prefer the more specific signature.

In the example above, `route(::SubArray)` accepts views with either label, so the guard
wins for a view with label `GPU`. Adding `route(::DeviceMatrix)` would win for a bare
device matrix. Its signature already implies `GPU` and is more specific.

Only guarded positions participate in the label comparison. In the following example the
first method wins even when both arguments are device matrices.

```julia
@guarded pair(a::AbstractArray, b) where {backend(a)::GPU} = :first
pair(a, b::DeviceMatrix) = :second
```

Guarding the second method on `backend(b)::GPU` makes the two methods incomparable for
that call. A method with both guards can resolve the ambiguity. This ordering avoids
requiring a separate tie-breaker for every array shape, but a guarded method must handle
all the shapes it takes over. It can forward to an unguarded method with `invoke`.

**Non-concrete types.** For inference and reflection, an argument type that is not concrete has
a *region*: the union of the labels its values can have, or the top. An abstract type without
a fixed entry has the top. A free type variable ranges over its bounds, including `Union{}`
with the default label. For a wrapper value, a parameter that is the declared type of an
initialized field cannot be `Union{}`. A view with a parent type bounded by `DeviceMatrix`
therefore has label `GPU`. A view *type* can still have parent type `Union{}`. A guard
*holds* for a signature if the region is a subtype of its bound, *fails* if they are disjoint,
and is otherwise undecided.

**Entries.** An entry is for a whole type family; `@trait backend(Vector) = ...` is rejected.
Any module can declare an entry, like any module can add a method. Declaring the entry a
family already has does nothing; only the module that declared an entry can replace or delete
it. Entries are versioned by world age, like methods.

## Implementation

**Data.** A trait is a `Core.Trait`. Its `entries` map a `TypeName` to the records of that
family, `(kind, value, module, min_world, max_world)`; the table is replaced copy-on-write under
the world counter lock and read without a lock. `Method.guards` is `nothing` or a flat `svec` of
`(argpos, trait, bound)`. `@guarded` declares a guarded argument as
`x::Core.Guard(T, trait, bound)`, which `jl_method_def` takes as an argument of type `T` with a
guard. Lowering copies argument declarations to the methods it generates, so keyword arguments
work: the `Core.kwcall` method has the same guards. A method that leaves out an optional
argument has no declaration for it, and so no guard on it.

**Matching** (`src/gf.c`). `ml_matches` checks the guards of each candidate against the region
of the query's argument type (`check_method_guards`), and narrows the world range of the result
to the worlds in which the tables give the same answer. A method with a failing guard is not a
match. One with an undecided guard may apply, but does not cover the query; lookups that need
a covering method (`invoke`, `which`, `hasmethod`) skip it. So
`invoke(f, Tuple{SubArray}, x)` reaches the unguarded method for views.

**Specificity.** The interference sets only record the first rule above, which does not
depend on the tables. So when the candidates include a guarded method, the ordinary sort is
not used. Either one candidate covers the query and is more specific than every other one
(`guarded_winner`, `method_beats`), or the candidates that may be called are returned as
ambiguous (`prune_guarded_matches`): inference then keeps the call dynamic, and a concrete
call fails.

**Caching.** The selected method depends only on the argument types and the world. A
widened cache entry must satisfy the selected method's guards throughout. The cache can
exclude a competing method's entire signature when the original call is outside it.

**Shortcuts.** Julia often derives that a method applies, or dominates another, from signatures
alone: when verifying the edges of a package image, when deciding what a new method
invalidates, in the method table search. None of that holds for a function with guarded
methods. `JL_TN_GUARDED` in the `trait_flags` of the function's `TypeName` marks such a
function (for `Core.kwcall`, the function called), and these shortcuts are skipped for it in
favor of a lookup.

**Invalidation.** A new method invalidates what it would without guards, except the
specializations, cache entries and missing-method edges for which one of its guards fails.
Changing an entry can change any selection among methods guarded on the trait, so it
invalidates all callers of the functions that have such methods
(`trait_invalidate_users`). But every lookup marks the type families whose entry it reads, or
finds missing, with `JL_TN_CONSULTED`. Changing the entry of an unmarked family cannot affect
any cached result and invalidates nothing. That is the common case: an entry declared with
its type, before any call sees it.

**Images.** A trait and its table are saved with the image that created it. The entries a
package declares for the traits of other packages are saved separately, and declared again
when the image is loaded, before its methods are activated. An entry alone can advance
the world. A conflict at image load currently warns and leaves the existing entry in
place, whereas a conflicting declaration from source raises an error.

## Limitations

- A guarded method needs a single callee family. Constructors such as `DeviceMatrix(x)`
  qualify, but a call method on `(T::DataType)(x)` can apply to unrelated constructors.
- For a return annotation, parenthesize the signature, as in
  `@guarded (route(x)::Symbol) where {backend(x)::GPU} = :gpu`.
- Guards cannot refer to a `Vararg` argument or use bounds that depend on static parameters.
- A wrapper can delegate to only one parameter. This excludes the tuple of component
  arrays in a `StructArray`.
- An abstract family cannot say that its subtypes have labels below some bound, such as
  "every `AbstractGPUArray` is on some GPU". A method for it therefore implies no guard.
- A label query `backend(T)` is a call at run time; inference does not fold it.
- Where a guarded method is involved, `Base.isambiguous` only considers the methods that
  apply to all calls two methods share, and does not see that two arguments of the same type
  have the same label.
- Changing the entry of a type family that has been used invalidates more than necessary.

## API

```@docs
Base.Experimental.@trait
Base.Experimental.@guarded
Base.Experimental.delete_trait_entry
```
