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
- **Interactive theorem proving / property-based law testing:** Stage 1 stays strictly within fast, decidable compiler abstract interpretation on real callable methods. Algebraic/equational laws across multiple functions (such as lattice commutativity or serialize/deserialize roundtrips) belong in ordinary property tests or future Stage 2 SMT/Lean lemmas rather than dummy `Bool`-returning helper functions dressed up with `@contract ... @ensures r -> r === true`.
- **SMT-dependent code generation:** Generated machine code and pkgimages must never depend on whether an external SMT solver is installed or hits a resource limit.
- **Floating-point verification in v1:** Because `NaN` comparisons evaluate to `false`, floating-point relational obligations are never assumed sound in v1.

---

## 2. Core Semantic Model & Soundness Invariants

### 2.1 Clause Taxonomy
The specification model is deliberately minimal and orthogonal:
- **Precondition (`@requires`):** Caller obligation. Never assumed on a public `CodeInstance` during codegen; assumed only during static `verify` (to prove the body and `@ensures`) or inside a proved-caller unchecked `CodeInstance`.
- **Postcondition (`@ensures`):** Callee guarantee relating return value (optional—supports `nothing`-returning mutators), inputs, and pre-call `@old(...)` captures. Applies strictly on normal return; skipped on exceptional exit; makes no termination claim by itself.
- **Frame condition (`@modifies`):** Declares the subset of arguments whose heap state a mutating method may modify (e.g., `@modifies v` or `@modifies()`). Trusted on `@axiom`s (promising no unlisted mutations and no new memory sharing) and verified fail-closed on `@contract`s (forbidding writes to unlisted arguments and forbidding storing unknown external `:ref`s into modified arrays). Framing uses strictly standard Julia predicates (no bespoke `Contracts.disjoint` export):
  - Object identity `a !== b` between `Array`/`GenericMemory` targets preserves `length`/`size` across resizes (distinct `Array` structs have distinct `:size` fields, and `!==` is immutable across all heap mutations).
  - `!Base.mightalias(a, b)` preserves element bounds across non-resizing writes, and across resizing `@modifies a` strictly when `!isempty(a)` is also proved (avoiding the empty-vector `Base.wrap(Array, mem, 0)` shared-backing-memory hazard).
- **Bounds checks remain `@boundscheck`:** Rather than adding a `nothrow_if` clause, `Base.getindex` keeps its normal `@boundscheck`. After `getindex` inlines, `ContractsPass` folds proved single-use `Expr(:boundscheck, true)` statements directly to `Expr(:boundscheck, false)`. Under `--check-bounds=yes`, zero bounds checks are folded, turning normal test runs into a continuous soundness audit.
- **Multi-function stateful protocols (Contracts on Real Methods Only):** `@contract` and `@axiom` attach strictly to real callable methods—never tuple-of-function-types dispatch and never dummy `Bool`-returning `law_*` wrapper functions. Stateful protocols compose naturally through shared observable state (`length(v)`, `!isempty(v)`) via built-in `@axiom`s on `Base` mutators (`Base._push!`, `Base.pop!`, `Base._pushfirst!`, `Base.popfirst!`, `Base.empty!`, etc.) using `@requires`, `@ensures` with `@old`, and `@modifies`, allowing any real caller (`push!(v, x); pop!(v)`) to verify and optimize directly.
- **Proof Layers (Correctness vs. Performance vs. Complexity):** `ContractMetadata` stores only claims a caller may *assume* (correctness & framing). Concrete compiler-observable performance properties (zero allocations, zero remaining `@boundscheck`s, `:nothrow`, no dynamic dispatch) belong in `@test_verified`-style specialization assertions, raw LLVM instruction counts belong in external test tooling, and asymptotic/amortized complexity (e.g., $O(N)$ over $N$ `push!` calls) is deferred to Stage 2 via explicit counted-operation ghost bounds.
- **Reserved Future Clauses:** Encapsulated struct invariants, general loop invariants, and termination measures are deferred to later phases.

### 2.2 Out-of-Line Ownership, Redefinition & Inherited Contracts
| Declaration | Trust Status | Ownership & Redefinition Behavior |
| :--- | :--- | :--- |
| **`@contract`** | **Untrusted** (must be proved by `verify`) | Keyed by exact method signature (`_contract_for(::Type{sig})`). Survives method redefinition so the new body is automatically re-verified against the contract. |
| **`@axiom`** | **Trusted ground truth** (specific concrete method) | Bound to the specific `Method` identity (`_axiom_for(::Type{m.sig}) -> (m, meta)`). Supports `@requires`, `@ensures` (including `@old`), and `@modifies`. Automatically invalidated if the method is redefined. |

- **Exact-signature matching, Revise compatibility & piracy:** Both `@contract` and `@axiom` require exact signature equality with an existing method (supporting regular functions, `where T`, `Vararg`, and callable structs `(s::MyType{T})(x::T)`). Non-exact signatures and cross-module/cross-file duplicates (or `@contract` vs `@axiom` conflicts) are rejected with `ContractDefinitionError`; re-evaluating the same kind in the same `(mod, file)` cleanly overwrites even if line numbers shift under `Revise`. Attaching a `@contract` or `@axiom` to a foreign method is discouraged just like Julia type piracy (and trivially lintable via `meta.mod` vs `m.module`), rather than hard-blocked.
- **Inherited contracts (advisory in v1):** Contracts on strictly less-specific supertype methods (`inherited_contracts(m)`) currently surface as advisory warnings during `verify` (never as caller assumptions). Concrete methods intentionally diverging from a supertype contract opt out with `@contract inherit=false "reason"`.

### 2.3 Established Postconditions & Same-`MethodInstance` Dual-`CodeInstance` Handoff
Proof status is **not** stored inside `ContractMetadata`:
- **Postcondition & frame establishment rule:** Callers may assume a callee's `@ensures` (including `@old(...)` snapshots resolved against the caller's immediate pre-call `h_size`) and `@modifies` frame at an `:invoke` call site **only** when:
  1. Every `@requires` clause of the callee is statically proved at that exact pre-call site (before heap havoc), **and**
  2. Either the callee is an `@axiom`, **or** recursive `verify` on that callee specialization succeeds with a completely clean report (`rcjulia_ok`, zero failed/needs-precondition obligations, zero skipped `@boundscheck`/`@inbounds_call`/`@callee_requires`/`@modifies`) and proves that specific `@ensures` or `@modifies` clause.
- **World-age-aware lookup:** `contract_of(m; world=...)` dispatches via `Base.invoke_in_world` when an explicit inference world age is supplied, ensuring compiler passes observe contracts consistent with the active inference world.
- **Dual `CodeInstance`s on the same `MethodInstance` via `root_owner` (native `NativeInterpreter`, zero custom `AbstractInterpreter`s):**
  Rather than generating synthetic `#contract_body_...` functions, maintaining a parallel `AbstractInterpreter`, or blocking inlining of cheap callees (which destroys loop vectorization), `Compiler.ContractsPass` runs natively as `@pass "CC: CONTRACTS"` inside `Compiler.run_passes_ipo_safe` on standard `NativeInterpreter` (fast-pathing out immediately when an IR has no `@boundscheck` and no contracted own/callee methods) and uses `Compiler.typeinf_ext(interp, result, root_owner, mode)` to maintain two specializations of the **exact same `MethodInstance`** when inlining declines:
  1. **Public `CodeInstance` (normal cache owner):** Compiled with `is_trusted_root = false`. Never assumes unverified `@requires`; folds only `@boundscheck`s proved by internal control flow (`eachindex`, `1:length(x)`, or explicit `checkbounds(Bool, x, perm) || throw(...)` in the body). Preserves full memory safety and `:noub` effects for all unproved callers.
  2. **Proved-caller unchecked `CodeInstance` (`UncheckedContractCacheOwner(mi, cmeta)`):** Compiled on demand via `typeinf_ext(..., root_owner, ...)` when `_handoff_dual_entries!` proves all of a non-inlined callee's `@requires` at a call edge. Trust is keyed strictly on the frame's own `caller.ci.owner` (so callees stay in the normal public cache); a task-local `in_progress` set of `Method`s breaks mutual and polymorphic recursion cycles; and handoff is refused for any self-recursive specialization (`:invoke` or `:invoke_modify`, working around `src/codegen.cpp` compiling self-invokes to the current function regardless of `CodeInstance` owner). Records `Core.methodtable` and inferred predicate `CodeInstance` invalidation edges so updating any `@contract`, `@axiom`, or `const` binding referenced by a predicate automatically recompiles callers and unchecked entries.
- **`:noub` and effect propagation across entries:**
  - Every `UncheckedContractCacheOwner(mi, cmeta)` `CodeInstance` is unconditionally tainted with `noub = ALWAYS_FALSE`, preventing inference from concrete-evaluating it unsafely on dead branches with invalid constants.
  - Conversely, when `handoff_dual_entries!` rewrites `Expr(:invoke, ci_pub, callee, args...)` to `Expr(:invoke, ci_unchk, callee, args...)`, it records `ci_unchk` plus contract/predicate invalidation edges in `sv.inlining.edges` and copies `IR_FLAG_NOUB` from `ci_pub` onto that proved call edge so the caller retains `:noub` and `:foldable`.

### 2.4 Soundness Invariants & Trusted Computing Base (TCB)
1. **Fail-closed verification:** Inference failures produce explicit `:failed` obligations; `@test_verified` fails closed on any `:failed`, `:needs_precondition`, or `:skipped` obligation (unless `allow_skipped=true` is passed explicitly). Recursive `verify` memoization never caches reports computed while hitting an active cycle on the verify stack.
2. **Pure, non-escaping `@boundscheck` region guard:** An `Expr(:boundscheck, ...)` statement is eligible for verification/folding only if its SSA result has exactly one use feeding a `GotoIfNot` over a single-entry check region containing exclusively recognized `:ult_bounds` checks and effect-free + provably `nothrow` statements (verified via `IR_FLAG_NOTHROW` / `stmt_effect_flags`), with zero `ReturnNode`s, zero escaping SSA values, and identical `PhiNode` inputs at the merge block.
3. **Overflow-safe `Int64` reasoning & `Float64`/NaN exclusion:** Arithmetic transfer and narrowing/widening checks operate strictly on `Int64` with explicit overflow checks (`Base.Checked.add_with_overflow` / `sub_with_overflow`); `Int32` wraparound and `Float64`/NaN comparisons are never trusted to prove bounds.
4. **Inductive loop invariants & irreducible CFG guard:** Loop bounds are accepted only after inductive verification across all back-edges, with inner-loop heap havoc (including stale-`MemoryRef` checks) applied before checking; irreducible CFGs with unvisited live predecessors leave `PhiNode`s unconstrained.
5. **Freshness & aliasing discipline:** `%new(Vector, ref, ...)` copies non-aliasing strictly from `owner(ref)` (never treated as fresh memory like `Core.memorynew`); custom `Base.setindex!` shortcuts apply strictly to `Base` methods on `Array`/`Memory` with `Int` index and `valT <: elT`; unknown-eltype `::Vector` writes bump a monotonic global `h_data_any` counter covering both seen and unseen eltypes; `Core.setfield!`, `:foreigncall`, atomics, and `_apply_iterate` havoc affected heaps.
6. **TCB boundaries:** Static proofs assume data-race freedom (including concurrent finalizer mutations). Only `@axiom` declarations, user `@assume_effects`, and the Stage 1 IR verifier/pass implementation belong to the TCB.

---

## 3. Contract Storage, Predicate Language & Two-Stage Solver

### 3.1 Atomic Descriptor & Precompile-Safe Dispatch
Each contracted method maps to one immutable `ContractMetadata` holding its function name, defining module, `@requires` and `@ensures` `ClauseMeta` tuples (storing the generated predicate function objects directly—avoiding symbol lookups and world-age warnings), `modifies`, `inherit` / `inherit_reason`, `is_axiom`, source location, and `has_self_param`. Helper predicate functions use deterministic signature-derived names so `Revise` overwrites cleanly without leaking stale gensym methods.

### 3.2 Idiomatic Predicates & RCJulia Conformance
Predicates are ordinary Julia boolean functions (no custom logic DSL):
- **Standard Julia return binders:** `@ensures expr` (unused return value), `@ensures res -> expr` (single return value), and `@ensures ((a, b),) -> expr` (standard Julia 1-tuple destructuring with exact arity check; bare `(a, b) -> expr` is rejected with a diagnostic suggesting the standard form).
- **Static `@old(expr)`:** Expands directly to `@noinline Contracts._old(expr)` (using `Core.compilerbarrier(:const, x)` to preserve the call boundary and prevent `length(v) == _old(length(v))` from constant-folding to `true`), rejecting references to postcondition return binders at macro-expansion time—requiring no snapshot helper functions or `OldState` wrappers. Statically, `@old(length(v))` maps to `EntryTerm(LenTerm(v, 0))` inside the single shared IR analyzer.
- **Recognized bounded quantifiers:** `checkbounds(Bool, A, I)` and `all(p, itr)` / `!any(p, itr)` over finite `Array`/`Memory`/`UnitRange` containers are recognized pre-inlining as structurally terminating quantifiers in `check_rcjulia` (which also scans `:invoke` targets to reject non-terminating callees).

### 3.3 Two-Stage Solver Architecture
1. **Stage 1 — Native Julia Verifier (`Compiler.ContractsVerifier`, Always-On, Zero External Dependencies):**
   One single-pass forward RPO abstract interpreter over `IRCode` (`_analyze_ircode`), consumed identically by `verify`/`audit_inbounds` (returning a unified `VerificationReport`), predicate summarization (`_summarize_predicate_ircode`), and `Compiler.ContractsPass`:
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
| **`@axiom`** | Attach a trusted ground-truth contract (supporting `@requires`, `@ensures` with `@old`, and `@modifies`) to an existing concrete method (invalidated on method redefinition). |
| **`@requires` / `@ensures` / `@modifies` / `@old`** | Preconditions, postconditions, framing clauses, and pre-state captures inside `@contract` or `@axiom` (using standard Julia `!==` and `!Base.mightalias` for aliasing). |
| **`verify` / `@code_verified`** | Interactive modular verification reporting proved, needs-precondition, failed, and skipped obligations with fact-loss provenance and suggested `@requires`. |
| **`@test_verified`** | Fail-closed CI/test-suite assertion ensuring all obligations discharge cleanly (with optional `allow_skipped=true`). |
| **`audit_inbounds`** | Phase 0 read-only auditor returning a `VerificationReport` of existing `@inbounds` sites on unannotated Julia / `Base` code. |

### Compiler Integration Surface (`Compiler.ContractsPass`)
- **Native `NativeInterpreter` integration (zero custom `AbstractInterpreter`s):** `@pass "CC: CONTRACTS"` (`contracts_pass!`) runs inside `Compiler.run_passes_ipo_safe` (opt-in via `OptimizationParams(; contracts_pass=true)` so unannotated Julia code pays zero compile-time overhead), with `UncheckedContractCacheOwner(mi, cmeta, parent_owner)` for interpreter-isolated proved-caller dual-`CodeInstance` handoff and `noub = ALWAYS_FALSE` tainting in `Compiler.optimize`.
- **Standard Julia reflection & execution:** Ordinary calls `f(args...)`, `Base.code_ircode`, `Base.infer_effects`, `@code_typed`, and `@code_llvm` work natively; `code_ircode_unchecked`, `infer_effects_unchecked`, `compile_unchecked`, and `with_pass_stats` provide direct unchecked-entry inspection and pass counters.

---

## 5. Implementation Status & Roadmap

- **Phase 0 — Read-Only `@inbounds` Auditor (Implemented):** `Compiler.ContractsVerifier.audit_inbounds` runs over typed `IRCode` and already proves existing `@inbounds` sites in `Base.map!`, `Base.invperm`, `Base.sum`, `Base.minimum`, `Base.maximum`, and `Base.extrema` with zero annotations, while surfacing actionable precondition suggestions on `Base.mapreduce_impl`.
- **Phase 1 — Out-of-Line `@contract` / `@axiom` & Modular Stage 1 Verifier (Implemented):** `Base.Experimental.Contracts` + `Compiler.ContractsVerifier` with exact-signature dispatch, RCJulia checking, static cycle detection, inductive loop invariants, heap-versioned element bounds, `@old(length(v))` postconditions, bottom-up modular verification, and task-local concurrency safety.
- **Phase 2 — Compiler Handoff & Verified `@boundscheck` Folding (Implemented):** `Compiler.ContractsPass` consumes `ContractsVerifier`'s single Stage 1 analyzer directly, folds proved `Expr(:boundscheck, true)` → `false` (eliminating `boundserror` from LLVM IR with zero `@inbounds` and zero folding under `--check-bounds=yes`), performs same-`MethodInstance` dual-`CodeInstance` handoff with redundant throw-guard pruning, and preserves `:noub` soundness across public and unchecked entries.
- **Phase 3 — Native Dispatch Integration & Broader `Base` Dogfooding (Next):** Wire verified `CodeInstance` handoff into Julia's default compilation pipeline (opt-in per module), expand `Base` contract coverage (`sort!`, `SparseArrays` CSC kernels, `SubArray` views), and evaluate Stage 2 out-of-tree SMT/Lean export for `:skipped` obligations.
- **Phase 4 — Encapsulated Struct Invariants & Imperative Extensions (Future):** Support constructor-checked encapsulated struct invariants (matching copied-buffer types like `FixedSparseCSC` so invariants travel with values without repeating `checkbounds` on every call), general loop invariants, and termination measures.
