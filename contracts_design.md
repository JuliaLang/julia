# Technical Design Document: Out-of-Line Modular Contracts & Compiler-Integrated Verification for Julia

## 1. Motivation, Goals & Target Niche

Systems languages with built-in contracts (such as Rattle, Flux, Verus, and Ada SPARK) use preconditions (`requires`) and postconditions (`ensures`) to express behavioral specifications that are verified modularly at compile time and consumed directly by the optimizer. Julia's open-world multiple dispatch, dynamic typing, mutable aliasing, and metaprogramming make whole-program theorem proving impractical as a baseline requirement—yet Julia's compiler infrastructure (typed SSA `IRCode`, effect inference, `CodeInstance` caching with isolated cache owners, specialization-driven method tables, and pure/total subsets like RCJulia) provides an ideal foundation for **out-of-line, gradual, compiler-integrated contract verification**.

### Target Niche (Where This Adds Value Over LLVM & External Provers)
LLVM's existing loop and alias analyses already eliminate many simple bounds checks (such as straightforward `1:length(v)` loops). Developers will adopt contracts only if they unlock guarantees and speedups that neither LLVM nor external proof assistants (e.g., Lean) can provide directly:
- **Data-dependent indices without `@inbounds`:** Permutation/indirect indexing (`y[i] = x[perm[i]]`), CSC/CSR sparse structures (where every `rowval` entry lies in `1:length(x)` and every `k` in `c1:c2` indexes `rowval` and `nzval` safely), and graph adjacency tables—folding `Expr(:boundscheck, true)` to `Expr(:boundscheck, false)` directly in `IRCode` so LLVM emits zero `boundserror` paths without manual `@inbounds`.
- **Relational invariants crossing non-inlined function boundaries:** Postconditions established by one function discharging preconditions or bounds checks in another without forcing inlining, and proved callers handing off to an unchecked `CodeInstance` of the same `MethodInstance`.
- **Zero semantic gap:** Operating directly on Julia's typed, post-inlining `IRCode` means multiple dispatch, specialization, type-based aliasing (`Vector{Float64}` vs. `Vector{Int}`), `Int64` wraparound, and `Effects` are ground truth rather than a manually maintained external model.

### Primary Goals
1. **Purely Out-of-Line, Zero-Intrusion Surface:** Functions remain completely ordinary Julia—preserving idiomatic exception types (`ArgumentError`, `BoundsError`, `DomainError`), docstrings, `@inline`/`@noinline`, `@assume_effects`, stack traces, `Revise`, and zero runtime wrapper overhead. Contracts are declared out-of-line via `@contract` (proved) and `@axiom` (trusted ground truth).
2. **Single Canonical Representation:** One immutable `ContractMetadata` descriptor attached via precompile-safe exact-signature dispatch serves static verification, `@inbounds` auditing, compiler-guided `@boundscheck` folding, dual-`CodeInstance` handoff, and future external Stage 2 backends.
3. **Deterministic, Zero-Dependency Stage 1 Verifier:** Discharge the core 80–90% niche (intervals, difference bounds, heap-versioned array element bounds, inductive loop invariants) in a fast native Julia abstract interpreter inside `Compiler.jl` with zero external C++ dependencies; leave nonlinear math and deep functional correctness to optional out-of-tree Stage 2 SMT/Lean backends consuming the same metadata.
4. **RCJulia Alignment:** Use RCJulia (side-effect-free, terminating, deterministic Julia, as explored in `JuliaLang/julia#62840`) to validate statically consumed `@requires` predicates.
5. **Soundness & `--check-bounds=yes` Auditability:** Never assume unverified `@requires` on public entries; never fold bounds checks under `--check-bounds=yes`; always taint unchecked handoff `CodeInstance`s with `noub = ALWAYS_FALSE`.

### Explicit Non-Goals (Initial Scope)
- **Inline runtime-checking wrapper macros & custom exception types:** Inline `@contract` wrappers, `@contract_level` toggles, `PreconditionError`/`PostconditionError`, and synthetic `#contract_body_...` inner functions are intentionally omitted. Public API boundaries should use idiomatic Julia guards (`checkbounds(Bool, x, perm) || throw(BoundsError(...))`, `n >= 1 || throw(ArgumentError(...))`), which the verifier understands natively and which `ContractsPass` prunes on proved call edges.
- **Interactive theorem proving / reimplementing Z3 or Lean:** Stage 1 stays strictly within fast, decidable compiler abstract interpretation.
- **SMT-dependent code generation:** Generated machine code and pkgimages must never depend on whether an external SMT solver is installed or hits a resource limit.
- **Floating-point verification in v1:** Because `NaN` comparisons evaluate to `false`, floating-point relational obligations are never assumed sound in v1.

---

## 2. Core Semantic Model & Soundness Invariants

### 2.1 Clause Taxonomy
The specification model is deliberately minimal and orthogonal:
- **Precondition (`@requires`):** Caller obligation. Never assumed on a public `CodeInstance` during codegen; assumed only during static `verify` (to prove the body and `@ensures`) or inside a proved-caller unchecked `CodeInstance`.
- **Postcondition (`@ensures`):** Callee guarantee relating return value (optional—supports `nothing`-returning mutators), inputs, and pre-call `@old(...)` captures. Applies strictly on normal return; skipped on exceptional exit; makes no termination claim by itself.
- **Frame condition (`@modifies`):** Declares the subset of arguments whose heap state a mutating method may modify (e.g., `@modifies v` or `@modifies()`). Trusted on `@axiom`s (promising no unlisted mutations and no new memory sharing) and verified fail-closed on `@contract`s (forbidding writes to unlisted arguments and forbidding storing unknown external `:ref`s into modified arrays). At call sites, preserves lengths, dimensions, and element bounds strictly for containers proved disjoint via the resize-stable `Contracts.disjoint(a, b)` predicate (not `Base.mightalias`, which returns `false` on empty identical vectors and is restricted to element-only writes), and drops `disjoint(a, b)` whenever both `a` and `b` are modified.
- **Bounds checks remain `@boundscheck`:** Rather than adding a `nothrow_if` clause, `Base.getindex` keeps its normal `@boundscheck`. After `getindex` inlines, `ContractsPass` folds proved single-use `Expr(:boundscheck, true)` statements directly to `Expr(:boundscheck, false)`. Under `--check-bounds=yes`, zero bounds checks are folded, turning normal test runs into a continuous soundness audit.
- **Multi-function relationships (Shared State + Check-Only `@law`):** Rather than dispatching on tuples of function types (which cannot distinguish lawful container types like `Vector` vs. `Set`/`BitSet`, suffer from key-order/single-law/piracy hazards, and vanish after inlining), relationships between functions are handled by two complementary mechanisms:
  1. *Shared observable state* (`length(v)`, `!isempty(v)`, `isopen(io)`, or Stage 2 sequence views) expressed via single-function `@requires`, `@ensures` with `@old`, and `@modifies`—composing modularly across arbitrary call sequences (`push!-push!-pop!-pop!`).
  2. *Named check-only `@law` sugar* (`@law name(args...) = expr begin @ensures ... end`), expanding to an ordinary named function plus a check-only `@contract` (`is_law = true`) that codegen never assumes—safe for cross-module or `Base` algebraic laws without piracy or invalidation hazards.
- **Proof Layers (Correctness vs. Performance vs. Complexity):** `ContractMetadata` stores only claims a caller may *assume* (correctness & framing). Concrete compiler-observable performance properties (zero allocations, zero remaining `@boundscheck`s, `:nothrow`, no dynamic dispatch) belong in `@test_verified`-style specialization assertions, raw LLVM instruction counts belong in external test tooling, and asymptotic/amortized complexity (e.g., $O(N)$ over $N$ `push!` calls) is deferred to Stage 2 via explicit counted-operation ghost bounds.
- **Reserved Future Clauses:** Encapsulated struct invariants, general loop invariants, and termination measures are deferred to later phases.

### 2.2 Out-of-Line Ownership, Redefinition & Inherited Contracts
| Declaration | Trust Status | Ownership & Redefinition Behavior |
| :--- | :--- | :--- |
| **`@contract`** | **Untrusted** (must be proved by `verify`) | Keyed by exact method signature (`_contract_for(::Type{sig})`). Survives method redefinition so the new body is automatically re-verified against the contract. |
| **`@axiom`** | **Trusted ground truth** (own-only concrete method) | Bound to the specific `Method` identity (`_axiom_for(::Type{m.sig}) -> (m, meta)`). Supports `@requires`, `@ensures` (including `@old`), and `@modifies`. Automatically invalidated if the method is redefined. |
| **`@law`** | **Check-only** (`is_law = true`, never assumed by codegen) | Thin sugar defining a named function + check-only `@contract` for multi-function algebraic/relational properties. |

- **Exact-signature matching:** Both `@contract` and `@axiom` require exact signature equality with an existing method (supporting regular functions, `where T`, `Vararg`, and callable structs `(s::MyType{T})(x::T)`). Non-exact signatures and duplicate declarations from different locations are rejected at load time with `ContractDefinitionError`; re-evaluating the same declaration at the same `(mod, file, line)` cleanly overwrites for `Revise` compatibility.
- **Same-root-module isolation in codegen:** While read-only `verify()` may inspect any `@contract`, `Compiler.ContractsPass` ignores foreign `@contract`s whose defining module does not share `Base.moduleroot` with the target method's module—preventing cross-package piracy from influencing code generation.
- **Inherited contracts are obligations only:** Contracts on strictly less-specific supertype methods (`inherited_contracts(m)`) act strictly as obligations/warnings, never as caller assumptions. Concrete methods intentionally diverging from a supertype contract opt out with `@contract inherit=false "reason"`.

### 2.3 Established Postconditions & Same-`MethodInstance` Dual-`CodeInstance` Handoff
Proof status is **not** stored inside `ContractMetadata`:
- **Postcondition & frame establishment rule:** Callers may assume a callee's `@ensures` (including `@old(...)` snapshots resolved against the caller's immediate pre-call `h_size`) and `@modifies` frame at an `:invoke` call site **only** when:
  1. Every `@requires` clause of the callee is statically proved at that exact pre-call site (before heap havoc), **and**
  2. Either the callee is an `@axiom`, **or** recursive `verify` on that callee specialization succeeds with a completely clean report (`rcjulia_ok`, zero failed/needs-precondition obligations, zero skipped `@boundscheck`/`@inbounds_call`/`@callee_requires`/`@modifies`) and proves that specific `@ensures` or `@modifies` clause.
- **World-age-aware lookup:** `contract_of(m; world=...)` dispatches via `Base.invoke_in_world` when an explicit inference world age is supplied, ensuring compiler passes observe contracts consistent with the active inference world.
- **Dual `CodeInstance`s on the same `MethodInstance` (no wrapper functions):**
  Rather than generating synthetic `#contract_body_...` functions, `Compiler.ContractsPass` uses `Core.CodeInstance`'s cache owner mechanism to maintain two specializations of the **exact same `MethodInstance`**:
  1. **Public `CodeInstance` (`ContractsCacheOwner()`):** Compiled with `allow_own_requires = false`. Never assumes unverified `@requires`; folds only `@boundscheck`s proved by internal control flow (`eachindex`, `1:length(x)`, or explicit `checkbounds(Bool, x, perm) || throw(...)` in the body). Preserves full memory safety and `:noub` effects for all unproved callers.
  2. **Proved-caller unchecked `CodeInstance` (`UncheckedContractCacheOwner(mi)`):** Compiled on demand when `handoff_dual_entries!` proves all of a callee's `@requires` at a call edge. Sets `trusted_root_mi = mi` so `allow_own_requires = true` **strictly for `sv.linfo === mi`** (never for transitive callees). Folds proved `Expr(:boundscheck, true)` → `Expr(:boundscheck, false)` and prunes redundant precondition throw guards (e.g., `n >= 1 || throw(ArgumentError(...))` and redundant `checkbounds(Bool, x, perm)` scans under `--check-bounds=auto`).
- **`:noub` and effect propagation across entries:**
  - Every `UncheckedContractCacheOwner(mi)` `CodeInstance` (and any specialization folded under unchecked `@requires`) is unconditionally tainted with `noub = ALWAYS_FALSE`, preventing inference from concrete-evaluating it unsafely on dead branches with invalid constants.
  - Conversely, when `handoff_dual_entries!` rewrites `Expr(:invoke, ci_pub, callee, args...)` to `Expr(:invoke, ci_unchk, callee, args...)`, it records `ci_unchk` in `sv.inlining.edges` and copies `IR_FLAG_NOUB` from `ci_pub` onto that proved call edge so the caller retains `:noub` and `:foldable`.

### 2.4 Soundness Invariants & Trusted Computing Base (TCB)
1. **Fail-closed verification:** Inference failures produce explicit `:failed` obligations; `@test_verified` fails closed on any `:failed`, `:needs_precondition`, or `:skipped` obligation (unless `allow_skipped=true` is passed explicitly).
2. **Static rejection of cyclic contracts:** `check_contract_cycles` walks pre-inlining IR (`optimize_until = "CC: COMPACT_1"`) of each predicate to detect direct and transitive cycles back to the owning method.
3. **Single-use `%bc` guard:** An `Expr(:boundscheck, ...)` statement is eligible for verification/folding only if its SSA result has exactly one use feeding a `GotoIfNot` over a single-entry check region containing exclusively recognized `:ult_bounds` checks and pure/nothrow operations.
4. **Overflow-safe `Int64` reasoning & `Float64`/NaN exclusion:** Arithmetic transfer and narrowing/widening checks operate strictly on `Int64` with explicit overflow checks (`Base.Checked.add_with_overflow` / `sub_with_overflow`); `Int32` wraparound and `Float64`/NaN comparisons are never trusted to prove bounds.
5. **Inductive loop invariants & irreducible CFG guard:** Loop bounds are accepted only after inductive verification across all back-edges, with inner-loop heap havoc applied before checking; irreducible CFGs with unvisited live predecessors leave `PhiNode`s unconstrained.
6. **Freshness & aliasing discipline:** `%new(Vector, ref, ...)` copies non-aliasing strictly from `owner(ref)` (never treated as fresh memory like `Core.memorynew`); custom `Base.setindex!` shortcuts apply strictly to `Base` methods on `Array`/`Memory` with `Int` index and `valT <: elT`; `Core.setfield!`, `:foreigncall`, atomics, and `_apply_iterate` havoc affected heaps.
7. **TCB boundaries:** Static proofs assume data-race freedom (including concurrent finalizer mutations). Only `@axiom` declarations, user `@assume_effects`, and the Stage 1 IR verifier/pass implementation belong to the TCB.

---

## 3. Contract Storage, Predicate Language & Two-Stage Solver

### 3.1 Atomic Descriptor & Precompile-Safe Dispatch
Each contracted method maps to one immutable `ContractMetadata` holding its function name, defining module, `@requires` and `@ensures` `ClauseMeta` tuples, `inherit` / `inherit_reason`, `is_axiom`, source location, and `has_self_param`. Helper predicate and snapshot functions use deterministic signature-derived names so `Revise` overwrites cleanly without leaking stale gensym methods. Missing contracts require no invalidation backedges because "unknown" is strictly weaker and always sound.

### 3.2 Idiomatic Predicates & RCJulia Conformance
Predicates are ordinary Julia boolean functions (no custom logic DSL):
- **Standard Julia return binders:** `@ensures expr` (unused return value), `@ensures res -> expr` (single return value), and `@ensures ((a, b),) -> expr` (standard Julia 1-tuple destructuring with exact arity check; bare `(a, b) -> expr` is rejected with a diagnostic suggesting the standard form).
- **Unified `@old(expr)`:** Captures pre-call values inside `@ensures`. Accepts deeply immutable projections (`isbits` excluding `Ptr`, `String`, `Symbol`, `BigInt`, `Type`, and recursively immutable structs with cycle guard), literal `@old(copy(arr))` strictly on `Array`/`GenericMemory` with deeply immutable `eltype`, and literal `@old(deepcopy(x))`. Rejects mutable objects, `Ptr`, views, and references to the postcondition return binder. Statically, `@old(length(v))` maps to entry-state `LenTerm(v, 0)` for proving length preservation.
- **Recognized bounded quantifiers:** `checkbounds(Bool, A, I)` and `all(p, itr)` / `!any(p, itr)` over finite `Array`/`Memory`/`UnitRange` containers are recognized pre-inlining as structurally terminating quantifiers in `check_rcjulia` (which also scans `:invoke` targets to reject non-terminating callees).

### 3.3 Two-Stage Solver Architecture
1. **Stage 1 — Native Julia Verifier (`Compiler.ContractsVerifier`, Always-On, Zero External Dependencies):**
   Shared single-pass forward RPO abstract interpreter over `IRCode`, consumed by both `verify`/`audit_inbounds` (`for_codegen = false`) and `Compiler.ContractsPass` (`for_codegen = true`):
   - **Domains:** `Int64` intervals (`lo <= x <= hi`), difference bounds (`x - y <= c`), equality/alias classes, edge-sensitive `Bool` and `Int64` `PhiNode` branch facts, and heap-versioned bounded-element array facts (`∀ i, lo <= a[i] <= hi`).
   - **Field- and element-type-split versioned heap:** Structural metadata (`h_size`) is versioned separately from element payloads (`h_data[elT]`), so writes to `Vector{Float64}` preserve bounded-element facts on `perm::Vector{Int}`, while same-type `Vector{Int}` writes require `@requires !Base.mightalias(y, perm)`.
   - **Precise effect framing:** Across unmodeled calls, heap versions survive only when `Effects.effect_free === ALWAYS_TRUE`.
   - **Graceful partial verification:** Unsupported loops, `try`/`catch` (`EnterNode`), and closure boundaries (`Threads.@threads`) havoc affected state and emit provenance diagnostics rather than failing unrelated obligations.
2. **Stage 2 — Optional Out-of-Tree SMT / Lean Backends (Future / CI-Only):**
   Obligations outside Stage 1 (nonlinear arithmetic such as `isqrt`, permutation/sorting correctness, floating-point error bounds) are cleanly marked `:skipped` by Stage 1 and can be exported from the same `ContractMetadata` + `IRCode` to an external Z3/CVC5 or Lean backend without changing user syntax or making codegen depend on external solvers.

---

## 4. Developer Ergonomics & Surface API

### Minimal Surface (`Base.Experimental.Contracts`)
| Entry Point | Purpose |
| :--- | :--- |
| **`@contract`** | Attach an out-of-line, statically verifiable contract to an existing method (`@contract f(x::T) begin ... end`, single-clause `@contract f(x::T) @requires(...)`, or `@contract inherit=false "reason" ...`). |
| **`@axiom`** | Attach an own-only trusted ground-truth contract (supporting `@requires`, `@ensures` with `@old`, and `@modifies`) to an existing concrete method (invalidated on method redefinition). |
| **`@law`** | Define a named check-only algebraic/relational law (`@law name(args...) = expr begin @ensures ... end`) never assumed by codegen. |
| **`@requires` / `@ensures` / `@modifies` / `@old` / `disjoint`** | Preconditions, postconditions, framing clauses, pre-state captures, and resize-stable container disjointness inside `@contract`, `@axiom`, or `@law`. |
| **`verify` / `@code_verified`** | Interactive modular verification reporting proved, needs-precondition, failed, and skipped obligations with fact-loss provenance and suggested `@requires`. |
| **`@test_verified`** | Fail-closed CI/test-suite assertion ensuring all obligations discharge cleanly (with optional `allow_skipped=true`). |
| **`audit_inbounds`** | Phase 0 read-only auditor for existing `@inbounds` sites on unannotated Julia / `Base` code. |

### Compiler Integration Surface (`Compiler.ContractsPass`)
- **`ContractVerifyingInterpreter`** with `ContractsCacheOwner()` (public safe compilation) and `UncheckedContractCacheOwner(mi)` (proved-caller handoff).
- **`fold_proved_boundschecks!`** and **`handoff_dual_entries!`** hooked into `CC.run_passes_ipo_safe` and `CC.optimize` (with `noub = ALWAYS_FALSE` tainting on unchecked entries and `IR_FLAG_NOUB` preservation on proved call edges).
- **`code_ircode_verified` / `code_ircode_unchecked`**, **`infer_effects_verified` / `infer_effects_unchecked`**, **`compile_verified` / `compile_unchecked`**, and **`llvm_ir_for`** for reflection, native JIT `invoke`, and LLVM IR inspection.

---

## 5. Implementation Status & Roadmap

- **Phase 0 — Read-Only `@inbounds` Auditor (Implemented):** `Compiler.ContractsVerifier.audit_inbounds` runs over typed `IRCode` and already proves existing `@inbounds` sites in `Base.map!`, `Base.invperm`, `Base.sum`, `Base.minimum`, `Base.maximum`, and `Base.extrema` with zero annotations, while surfacing actionable precondition suggestions on `Base.mapreduce_impl`.
- **Phase 1 — Out-of-Line `@contract` / `@axiom` & Modular Stage 1 Verifier (Implemented):** `Base.Experimental.Contracts` + `Compiler.ContractsVerifier` with exact-signature dispatch, RCJulia checking, static cycle detection, inductive loop invariants, heap-versioned element bounds, `@old(length(v))` postconditions, bottom-up modular verification, and task-local concurrency safety.
- **Phase 2 — Compiler Handoff & Verified `@boundscheck` Folding (Implemented):** `Compiler.ContractsPass` consumes `ContractsVerifier`'s single Stage 1 analyzer directly, folds proved `Expr(:boundscheck, true)` → `false` (eliminating `boundserror` from LLVM IR with zero `@inbounds` and zero folding under `--check-bounds=yes`), performs same-`MethodInstance` dual-`CodeInstance` handoff with redundant throw-guard pruning, and preserves `:noub` soundness across public and unchecked entries.
- **Phase 3 — Native Dispatch Integration & Broader `Base` Dogfooding (Next):** Wire verified `CodeInstance` handoff into Julia's default compilation pipeline (opt-in per module), expand `Base` contract coverage (`sort!`, `SparseArrays` CSC kernels, `SubArray` views), and evaluate Stage 2 out-of-tree SMT/Lean export for `:skipped` obligations.
- **Phase 4 — Encapsulated Struct Invariants & Imperative Extensions (Future):** Support constructor-checked encapsulated struct invariants (matching copied-buffer types like `FixedSparseCSC` so invariants travel with values without repeating `checkbounds` on every call), general loop invariants, and termination measures.
