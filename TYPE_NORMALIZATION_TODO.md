# Type parameter normalization: candidate rules

Under the identity rule, a parameter of a datatype (other than `Type{}`) is
compared by cache equivalence: egal up to renaming of type variables and the
order of `Union` members. Two `==` spellings of a parameter therefore give two
distinct types. Normalizing parameters on construction makes more spellings
reach the same object, so fewer programs see the split.

Normalization is optional and the gate (`jl_param_may_have_spellings`) is
not. A rule may let the gate treat a class as canonical only if every `==`
spelling of the class normalizes to the same object, not just the spellings
the rule happens to rewrite.

## Requirements for every rule

- Preserve the type under the identity rule, not master's `==`. Check both
  directions with `<:` on the stack. Master-only equalities do not count:
  `RefValue{T} where X<:T<:X` is not `RefValue{X}` when `X` has spellings.
- Run in `normalize_unionalls`, on type parameters only. Never apply a rule to
  a method signature: its `where` order numbers the static parameters, and
  removing or reordering variables would renumber them.
- Leave `TypeEgal{T}` untouched: it pins the object `T`.
- Be deterministic and idempotent, with a fixed order of application. Local
  rewrites that stop at whichever minimum they reach first are not enough.
- Stay correct under substitution. Construction normalizes again after a
  free variable is instantiated, so a rule needs only to be correct for the
  bounds it sees, and must not act on a bound with free variables that a
  later substitution could make spelled.
- Skip parameters the gate already calls canonical, to keep the cost off the
  common path.

## Already done

- A respelling of a type's wrapper becomes the wrapper
  (`Dict{K,V} where K where V` becomes `Dict`).
- A variable used only covariantly becomes its upper bound if it is used once
  and not in a `Vararg`, or if the upper bound is concrete:
  `Tuple{T} where T<:Integer` becomes `Tuple{Integer}`.
- A variable with equal bounds becomes the bound, if the bound is closed and
  has no other spellings. `Vector{T} where Int<:T<:Int` becomes `Vector{Int}`;
  `RefValue{T} where X<:T<:X` stays as written when `X` has spellings.
- A `Vararg` with a constant `N` is expanded, whether `N` is written or
  substituted later, in the tuple that a parameter's `UnionAll`s wrap
  directly (`expand_vararg_param`), and in any tuple whose element type is
  closed: `Tuple{Vararg{Vector{T},2}} where T` becomes
  `Tuple{Vector{T},Vector{T}} where T`. Subtyping matches that expansion
  when the match itself fixes `N` (`identity_tuple_length`), as it does for
  equal bounds and an upper bound `may_substitute_ub` allows
  (`identity_fixed_bound`). Any new rule that depends on a variable's value
  needs the same counterpart in `identity_match`, or `<:` misses the
  instances construction makes. A free element type elsewhere keeps its
  `Vararg`; see rule 9.
- Unused variables are dropped. `Union` members absorbed by other members are
  dropped (`Union{Vector{Int},Vector{<:Integer}}` is `Vector{<:Integer}`).
- A `Union` whose members were still being defined is sorted again once
  their layout is known.
- `Union{...}` construction distributes a `UnionAll` member whose body is a
  `Union` (`flatten_type_union`), but not a `UnionAll` parameter on its own;
  see rule 5, and the diagonal bug there.

## Candidates

### 1. `Union` and `Tuple` swap

`Union{Tuple{Int,Int16},Tuple{Int8,Int16}}` and `Tuple{Union{Int,Int8},Int16}`
are `==` and are distinct parameters today. Inference merges tuples into the
factored form, while `Union{typeof(a),typeof(b)}` and `typeintersect` give the
distributed one, so this is likely the most common split in real code.

- Rewrite only when the result is no larger than the input, preferring the
  factored form on a tie.
- Local swaps are not canonical for a `Union` of tuples that is not a full
  product: `Union{Tuple{Int,Union{A,B}},Tuple{Int8,A},Tuple{Int8,B}}` has
  several factorings. A canonical form: fully distribute to a sorted set of
  tuples with no `Union` elements, then factor positions left to right. A full
  product then factors into one `Tuple` whatever the input spelling. Cap the
  distributed size, the way union splitting does, and leave tuples over the
  cap as written: they stay spelled for the gate.
- Within the cap, the gate could drop its "`Tuple` without a `Union` element"
  condition for tuples of canonical members.
- `Union{Tuple{},Tuple{A,Vararg{A}}}` is `Tuple{Vararg{A}}`: merge an
  unbounded `Vararg` tail with the shorter lengths it covers, as part of the
  same pass. Bounded runs of lengths have no `Vararg` spelling and stay a
  `Union`.

### 2. `UnionAll` order

`Pair{Ref{A},B} where B where A` and `Pair{Ref{A},B} where A where B` are
distinct parameters today, and so are bounded variants.

- Order the variables by first occurrence in a fixed left-to-right walk of
  the body, the way de Bruijn indices number them.
- A variable whose bound mentions another must stay inside it, so this is a
  topological sort with first occurrence as the tie-break:
  `Pair{B,A} where B<:Vector{A} where A` keeps `A` outermost.
- `union_sort_cmp` does not order variables against each other, so the walk
  must not follow the stored member order of a `Union` whose order is not
  forced. Treat its members as unordered and break ties by later
  occurrences. Variables still tied after that are symmetric, and either order
  gives parameters the cache already treats as equivalent.

### 3. A variable used once as a `Union` member becomes a lower bound

`Vector{Union{Integer,T}} where T` and `Vector{T} where T>:Integer`. More
generally, for `T` used exactly once, as a member of `Union{X..., T}`, and
nowhere else (not in the body, not in another variable's bounds):

    Union{X..., T} where L<:T<:U   becomes   T where Union{X...,L}<:T<:U

- Requires `X... <: U` (true for `U = Any`). Otherwise the right side admits
  types the left side cannot reach.
- Correct under the identity rule only if `Union{X,S}` is the same object as
  `S` for every normal `S >: X`. Today the stack says
  `Vector{Union{Integer,T}} where T` is a strict subtype of
  `Vector{T} where T>:Integer`. The `S` it misses are `UnionAll`s of a
  `Union`: for `S = Union{Real,Vector{T}} where T`, `Union{Integer,S}` is the
  distributed `Union{Real,Vector}`, not `S`. Every other `S` tried (`Any`,
  `Real`, `Union{Integer,String}`, spelled tuple members, absorbed
  `UnionAll` members) comes back as the same object. So this rule needs rule
  5 applied to parameters first.
- Removes a `Union` holding an existential variable, which is the case the
  set matching in `slot_identity_check` exists for, so it simplifies
  subtyping as well as identity.
- Decide which direction is canonical. Changing the lower bound is smaller
  and removes the `Union`.

### 4. A variable used only in the bounds of other variables

- Used only in upper bounds: `Vector{S} where S<:T where T<:U` becomes
  `Vector{S} where S<:U`, since some `T` with `S <: T <: U` exists exactly
  when `S <: U`.
- Used only in lower bounds: `Vector{S} where S>:T where L<:T` becomes
  `Vector{S} where S>:L`.
- Used in both, or in the body: no rewrite.
- Mostly produced by intersection results.

### 5. Distribute `where` over a `Union`

`Union{Vector{T},Set{T}} where T` is `==` to `Union{Vector,Set}` but a
different parameter: an existential distributes over a union. Pushing each
`where` into the members that mention it lets members reach their wrapper
and other canonical forms. It would turn the array-library aliases
(`StridedVecOrMat` and similar) into unions of plain `UnionAll`s.
`flatten_type_union` already does this for `UnionAll` members of a `Union`.

- Changes meaning when the diagonal rule applies: in
  `D = Union{Tuple{T,T},Ref{T}} where T`, the invariant occurrence in `Ref{T}`
  keeps `T` from being diagonal, while the distributed
  `Tuple{T,T} where T` member is diagonal. Distribute only if each member's
  diagonal status for the variable is the same as in the whole body.
- Bug on master (checked on nightly 1.15.0-DEV.683): `flatten_type_union`
  ignores this, so `Union{Int8,D}` is
  `Union{Int8, Ref, Tuple{T,T} where T}` and `D <: Union{Int8,D}` is
  false (`Tuple{Int,Int8} <: D` holds, `<: Union{Int8,D}` does not). Fix
  that before extending the rule to parameters.
- A variable shared through another variable's bound cannot be split.

### 6. A total `Union` order

`union_sort_cmp` leaves some orders unforced: variables against each other,
and some `UnionAll` members. The cache matches those as sets, but the gate
then calls the `Union` spelled. A total order on structure, with variables
compared by de Bruijn index, would force every order. The gate's "order
forced" condition could then go.

### 7. Variable names

The cache ignores names, so the first object built decides the names that
later spellings print with. Renaming variables canonically, for example by
de Bruijn position, would make printing independent of history. Cosmetic
only: identity is already unaffected.

### 8. Sort a `Union` again after normalizing a member

`normalize_unionalls` rebuilds a `Union` whose members it rewrote with
`jl_new_struct`, so the members keep the order sorted for their old
spellings. `R{Union{Int8, Complex{U} where Int<:U<:Int}}` gets the parameter
`Union{Int8, Complex{Int}}`, while `R{Union{Int8,Complex{Int}}}` has
`Union{Complex{Int}, Int8}`. The gate sees that the first order is not forced
and calls it spelled, so the two stay distinct types: only precision is lost.

- Rebuild through `Union` construction instead, which also drops members the
  rewritten ones now absorb.
- The same parameter miscompiles on master (both builds rebuild it this way).
  Master compares parameters by `==`, so a value of
  `R{Union{Int8,Complex{Int}},Int}` is an instance of
  `R{Union{Int8, Complex{U} where Int<:U<:Int}}`, whose field union lists its
  members in the other order. Reading the field through the non-concrete
  type's layout maps the isbits-union selector to the wrong member.

### 9. Expand a fixed-length `Vararg` with a free element type everywhere

A `Vararg{T,N}` with a constant `N` and a free `T` is expanded only in the
tuple a parameter's `UnionAll`s wrap directly. Directly inside `Type{}`, in
a nested tuple, and in a member of a `Union`, it stays as written. So `Val{Type{Tuple{Vararg{T,1}} where T}}`
and `Val{Type{Tuple{T} where T}}` are distinct, neither a subtype of the
other, and so are `Val{Tuple{Tuple{Vararg{T,1}}} where T}` and
`Val{Tuple{Tuple{T}} where T}`. `show` prints a `Vararg` of fixed length as
that many elements, so each pair prints the same.

`identity_tuple_length` follows construction, so it tracks where each side
of `identity_match` lies (`IDM_PARAM`, `IDM_WRAPPED`, `IDM_NORM`) and walks
the element type to see whether the bindings close it.

- Expand in `inst_datatype_inner_` for every tuple whose `Vararg` has a
  constant `N`, and in the `TypeEq` parameter, instead of only through
  `expand_vararg_param`. `identity_tuple_length` could then expand wherever
  the match fixes `N`, without tracking positions.
- Until then, print the `Vararg` when the element type is free, so the
  spellings can be told apart.

### 10. `Type{Union{}}` and `TypeofBottom`

`Type{Union{}}` and `typeof(Union{})` are `==` but are different objects, and
both are closed. As parameters they are kept apart, so `Ref{Type{Union{}}}`
and `Ref{Core.TypeofBottom}` are disjoint. So are `Ref{Tuple{Type{Union{}}}}`
and `Ref{Tuple{Core.TypeofBottom}}`. On master the cache merged them under
`==` and stored whichever spelling was built first, so
`W{Type{Union{}}} <: W{Type{T}} where T` depended on history. The branch
makes it deterministic: true for that spelling, false for `TypeofBottom`.

Which spelling code gets depends on how the type is built, not on the value.
A value `Union{}` binds a static parameter, diagonal or not, and `typeof`
to `TypeofBottom` (`Ref(Union{})`, `[Union{}]`, `(Union{},)`). A
`::Type{T}` method builds `Type{Union{}}`, so `Some(Union{})` is not a
`Some{typeof(Union{})}`. Inference matches the runtime in every case tried.

- Direction: `TypeofBottom`. Types built from values already have it, and
  `TypeEgal{Union{}}` already normalizes to it. A tuple element must keep
  it: `Tuple{Core.TypeofBottom}` is the concrete `typeof((Union{},))`, while
  `Tuple{Type{Union{}}}` is `==` to it but not concrete.
- Needs the counterpart in `identity_match`: `Type{T}` must match a
  `TypeofBottom` parameter with `T = Union{}`, within `T`'s bounds. Both
  builds give `!(Vector{Core.TypeofBottom} <: Vector{Type{T}} where T)` today.
- Covers tuple elements nested in a parameter. That also removes a diagonal
  split: as an argument, `Tuple{Type{Union{}},Core.TypeofBottom}` is in
  `Tuple{T,T} where T`, but `Ref{Tuple{Type{Union{}},Core.TypeofBottom}}`
  is not in `Ref{Tuple{T,T}} where T`. `typeintersect` of those two returns
  the left side, an over-approximation that the rule makes exact.
- Do not apply it to method signatures, or at `Tuple` construction where
  it would reach them: either direction changes specificity there.
  `Tuple{Type{Union{}}}` is more specific than `Tuple{DataType}`,
  `Tuple{Union}` and `Tuple{TypeEq}`, while `Tuple{Core.TypeofBottom}` is
  not (same on master). Those pairs are disjoint, so only the order of
  sorted matches changes, and no dispatch outcome was found to depend on it.
  It would also make `Tuple{Type{Union{}}}` concrete.
- `Type{Type{Union{}}}` is already `Type{Core.TypeofBottom}` (`jl_wrap_Type`).
- The commit message says the spelling is kept "as #62001 requires". What
  #62001 has is one test, `TypeofBottomParam62001` in
  `Compiler/test/inference.jl`. It checks that a static parameter taken
  from an invariant parameter keeps the exact spelling, and that inference
  predicts it. On master that test passes only because of construction
  order: build `P{Core.TypeofBottom}` first and the runtime returns `""`
  (inference agrees). Under this rule the test should expect
  `TypeofBottom` instead, still checking that inference matches the
  runtime.

## Measuring what each rule buys

On a master build, log each cache lookup in `typekey_eq` that matches a
parameter `==` to the key but not the same object, with both spellings and a
short backtrace. Run package test suites on that build, then apply a Julia
prototype of each rule to the logged pairs and count how many collapse.
Implement in C in order of that count.
