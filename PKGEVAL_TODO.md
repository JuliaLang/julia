# PkgEval findings to fix

From run [gh-7592010537](https://pkgeval-reports.julialang.org/?run=gh-7592010537)
of JuliaLang/julia#65618: `68727f2c1c` (branch) against `bb32a18cc0` (master).
What that run found is fixed in `4150a4e4ae`, except the entries below. Each
example runs on its own and was checked on `4150a4e4ae` and `bb32a18cc0`.

| # | Finding | From | Status |
|---|---|---|---|
| 1 | identity checks miss how a `Union` and `Type{}` are built | branch | fixed |
| 2 | test suites slower once precompilation is taken out | branch | rerun |
| 3 | `TheEggman` allocates 32 bytes too many | branch | rerun |
| 4 | `typeintersect` overflows the stack | master | open |
| 5 | `typeintersect` hangs | master | open |
| 6 | `typeintersect` misses `U = Union{}` | master | open |
| 7 | `merge_env` keeps only the first arm's `identity_recheck` | branch | open, low priority |
| 8 | identity checks do not drop a `Union` member another one covers | branch | open, low priority |

## 1. Identity checks miss how a `Union` and `Type{}` are built

`Ref{SP}` is `Ref{VI}`, but `Type{SP}` is not `Type{VI}`, so where `A` is in both,
`Ref{A}` fixes `A` only up to normalization. `<:` gave a different answer by argument
order, and `typeintersect` left out part of the answer.

    VI = Vector{Int}; SP = Union{P,Q} where {P<:VI,Q<:VI}
    b = Tuple{Ref{A}, Ref{Type{Type{A}}}} where A
    W = Tuple{Base.RefValue{VI}, Base.RefValue{Type{Type{SP}}}}
    W <: b                                      # true
    W <: typeintersect(Tuple{Ref{VI}, Ref}, b)  # was false
    Tuple{Base.RefValue{Type{SP}}, Base.RefValue{VI}} <:
        Tuple{Ref{Type{A}}, Ref{A}} where A     # was false

Fixed, in two places:

- `identity_match` compared `Union{P,Q}`, with `P` and `Q` both `VI`, against `VI`
  member by member. Construction builds it with `jl_type_union`, which merges the
  two into `VI`. A `Union` that the bindings substitute into is now compared as a
  set, as one an existential var goes into already was.
- `finish_unionall` substituted a var that a closed parameter pinned (`value_pinned
  == 2`), even inside a `Type{}` that keeps its spellings. Now that pin is treated
  like any other pin (`value_pinned == 1`): the var stays where `var_in_param_type`
  finds it. `typeintersect` now gives
  `Tuple{Ref{VI}, Ref{Type{Type{A}}}} where VI<:A<:VI`.

Same answers as before on 480,000 random pairs. Belongs in `3a229b4a58`.

## 2. Test suites slower once precompilation is taken out

The 65 packages that PkgEval found at least 2x slower had colder compile caches on
the branch, as `Cropbox` did. Many also precompiled extensions while their tests ran,
which master loaded from the cache. With that precompilation taken out, most match
master. These do not:

| package | master | branch | ratio |
|---|---|---|---|
| `AnovaMixedModels` | 86 s | 550 s | 6.4 |
| `ExampleJuggler` | 148 s | 641 s | 4.3 |
| `FNCFunctions` | 85 s | 334 s | 3.9 |
| `GeneralizedSDistributions` | 97 s | 276 s | 2.8 |
| `NonconvexMetaheuristics` | 208 s | 591 s | 2.8 |
| `PlantGeomTurtle` | 143 s | 362 s | 2.5 |
| `ManifoldFields` | 287 s | 625 s | 2.2 |
| `PlantViz` | 173 s | 354 s | 2.0 |
| `Pathogen` | 41 s | 78 s | 1.9 |
| `QuantumInputOutput` | 292 s | 498 s | 1.7 |
| `RadiationDetectorDSP` | 60 s | 101 s | 1.7 |
| `ResumableFunctions` | 39 s | 63 s | 1.6 |
| `NonconvexUtils` | 38 s | 58 s | 1.6 |

Times are "Testing completed after" minus the "precompiled in" times printed after
"Testing Running tests". `AnovaMixedModels` precompiled nothing during its tests on
either build, so its 6.4x is all test time. It works on `CategoricalArrays` types,
the way item 3 of the first list was reached, so items 3 and 4 may already have
fixed some of these.

- Next: rerun these. Then profile whichever is still slow.

## 3. `TheEggman` allocates 32 bytes too many

Failed both attempts, on different assertions, and passes locally on both builds.

- Next: rerun it. The static-parameter fix in `a2e76d9906` is the likely cause, if it
  was real.

## 4. `typeintersect` overflows the stack

Also on master.

    typeintersect(Pair{Vector{Vector{X1}}, Pair{Q,X} where Q} where {X,X1},
                  Pair{Union{Vector{Vector{T1}},T1,T}, Union{Pair{T,Int},Matrix,Vector{Vector{T}}}} where {T,T1<:Vector{T}})

## 5. `typeintersect` hangs

Also on master: still running after 60 s on both.

    typeintersect(Tuple{Ref{Union{Tuple{Int8,Int16},Tuple{A,Int16}}}, Ref{A}, Type{Type{A}}} where A,
                  Tuple{Ref{A}, Ref{Union{Tuple{Int8,Int16},Tuple{A,Int16}}}, Type{Type{Union{Nothing,A}}}} where A)

## 6. `typeintersect` misses `U = Union{}`

Also on master: `T` is free, so `U = Union{}` fits both, but the answer is
`Union{}`.

    typeintersect(Tuple{Ref{U} where U<:Ref{Int}, Ref{Float64}},
                  Tuple{Ref{U},Ref{T}} where {T,U<:Ref{T}})
    # Union{}, but Tuple{Ref{Union{}},Ref{Float64}} is a subtype of both

## 7. `merge_env` keeps only the first arm's `identity_recheck`

`identity_recheck` (byte 10 of the saved env) is not merged across `Union` arms.
Losing it skips a check, which should only make the intersection wider. No example
yet.

## 8. Identity checks do not drop a `Union` member another one covers

`jl_type_union` also drops a member that is a subtype of another, which item 1
does not model: a false `<:`, as item 1 gave before.

    SP3 = Union{P,Q} where {P<:Int,Q<:Integer}   # Ref{SP3} === Ref{Integer}
    Tuple{Base.RefValue{Type{SP3}}, Base.RefValue{Integer}} <:
        Tuple{Ref{Type{K}}, Ref{K}} where K         # false, should be true

A wrong answer, not a crash: `<:`, `isa`, `typeintersect` (`Union{}`), inference
and dispatch agree, so `f(::Ref{Type{K}}, ::Ref{K}) where K` is passed over for a
fallback method, which master does not do. `identity_match` cannot call `jl_subtype`,
as it must not reach a safepoint.

## Check in the rerun

- `ClimaDiagnostics`: the 32 GB kill was never reproduced here. Its allocations
  now match master.
- `ApplicationDrivenLearning`: 345 s here against 298 s on master. The rest of the
  gap is a match that now succeeds where master could not bind the variable.
- In any slowdown, compare `[cache_client] miss` counts and the precompilation
  during the tests before reading the times.

## Nothing to do

- `Cropbox` timed out from a cold compile cache: 89 and 306 misses on the branch,
  38 on master. From an empty cache both builds take the same time.
- `TimeseriesFeatures` spells one type parameter with its `where` variables in
  two ways: rule 2 of `TYPE_NORMALIZATION_TODO.md`.
- `BokehServer`, `Runtests`, `TamerOp`, `VulkanSpec` are the 4 "unidentified
  errors" fixed here. They hit the `jl_cache_type_` assertion on master.
- `CorleoneInverse` hangs in subtyping on both builds.

## Rerun list

The 8 that failed only on the branch, and the 13 in item 2:

    ApplicationDrivenLearning AtomicSymmetries ClimaDiagnostics Cropbox
    MLJTransforms MemoizedArrays TheEggman TimeseriesFeatures
    AnovaMixedModels ExampleJuggler FNCFunctions GeneralizedSDistributions
    NonconvexMetaheuristics PlantGeomTurtle ManifoldFields PlantViz Pathogen
    QuantumInputOutput RadiationDetectorDSP ResumableFunctions NonconvexUtils
