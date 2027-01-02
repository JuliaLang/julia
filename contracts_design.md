# Technical Design Document: Out-of-Line Modular Contracts & Static Z3 Verification Overlay for Julia

## 1. Motivation, Goals & Target Niche

Systems languages with built-in contracts (such as Rattle, Flux, Verus, and Ada SPARK) use preconditions (`requires`) and postconditions (`ensures`) to express behavioral specifications that are verified modularly at static analysis time. Julia's open-world multiple dispatch, dynamic typing, mutable aliasing, and metaprogramming make whole-program theorem proving impractical—yet Julia's compiler infrastructure (typed SSA `IRCode`, effect inference, specialization-driven method tables, and pure/total subsets like RCJulia) provides an ideal foundation for an **out-of-line, gradual, pure correctness-overlay verifier** backed directly by Z3.

### Target Niche (Pure Correctness Overlay, Not a Compiler Pass)
Rather than intertwining verification with JIT code generation or maintaining a separate brittle abstract interpreter inside `NativeInterpreter`, contracts act strictly as a **static correctness overlay**:
- **Zero intrusion on JIT compilation & pkgimages:** Generated machine code, `NativeInterpreter`, `Compiler.optimize`, and `OptimizationParams` remain completely untouched—compilation never depends on whether an external SMT solver is installed or hits a timeout.
- **Direct verification of real Julia `IRCode`:** Operating on Julia's typed, post-inlining `IRCode` means multiple dispatch, specialization, type-based non-aliasing (`Vector{Float64}` vs. `Vector{Int}`), exact two's-complement integer wraparound, and `Effects` are ground truth rather than a manually maintained external model of Julia.
- **Single solver architecture (Z3 via SMT-LIB2 `AUFLIA` + exact modular wraparound):** One self-contained `IRCode` → SMT-LIB2 encoder with Houdini inductive loop invariant synthesis replaces the custom abstract interpreter and JIT pass, handles nonlinear arithmetic (`divrem`), bit-exact wraparound, quantified `checkbounds` loops, LIFO mutator protocols (`push!`/`pop!`), and produces **concrete human-readable counterexamples** on failure.

### Primary Goals
1. **Purely Out-of-Line, Zero-Intrusion Surface:** Functions remain completely ordinary Julia—preserving idiomatic exception types (`ArgumentError`, `BoundsError`, `DomainError`), docstrings, `@inline`/`@noinline`, `@assume_effects`, stack traces, `Revise`, and zero runtime wrapper overhead. Contracts are declared out-of-line via `@contract` (proved) and `@axiom` (trusted ground truth).
2. **One Unified Verifier Engine:** One `IRCode` → Z3 encoder inside `Compiler.ContractsVerifier` (loaded alongside `Compiler.TrimVerifier`, with zero hooks in `Compiler/src/optimize.jl` or `Compiler/src/types.jl`) drives `verify`, `audit_inbounds`, `@code_verified`, and `@test_verified`, and encodes both method bodies and `@requires`/`@ensures` predicates uniformly.
3. **Actionable Diagnostics & Concrete Counterexamples:** Failed obligations surface concrete Z3 counterexamples (argument values, array lengths, and shared-buffer aliasing witnesses) and suggest missing `@requires !Base.mightalias(...)` clauses when separating buffers proves safety.
4. **RCJulia Alignment:** Use RCJulia (side-effect-free, terminating, deterministic Julia, as explored in `JuliaLang/julia#62840`) to validate statically consumed `@requires` predicates.
5. **Fail-Closed Soundness:** Every loop invariant is formally proved by Z3 (base case + inductive step across all back-edges); irreducible CFGs, unmodeled calls, and floating-point comparisons are handled conservatively; `@test_verified` fails closed on `:failed`, `:needs_precondition`, or `:skipped` obligations.

### Explicit Non-Goals
- **JIT compiler optimization passes / automatic `@boundscheck` folding:** Contracts are a correctness overlay, not a compiler pass. No hooks in `NativeInterpreter`, `run_passes_ipo_safe`, or `OptimizationParams`, and no dual-`CodeInstance` handoff.
- **Inline runtime-checking wrapper macros & custom exception types:** Inline `@contract` wrappers, `@contract_level` toggles, `PreconditionError`/`PostconditionError`, and synthetic `#contract_body_...` inner functions are omitted.
- **Floating-point verification in v1:** Because `NaN` comparisons evaluate to `false`, floating-point comparisons produce fresh unconstrained `Bool`s in Z3 and are never assumed sound in v1.

---

## 2. Core Semantic Model & Soundness Invariants

### 2.1 Clause Taxonomy
The specification model is minimal and orthogonal:
- **Precondition (`@requires`):** Caller obligation checked statically at call sites (`:callee_requires`) and assumed at function entry during `verify` (strictly after RCJulia validation passes).
- **Postcondition (`@ensures`):** Callee guarantee relating return value (optional—supports `nothing`-returning mutators), inputs, and pre-call `@old(...)` captures. Checked across all reachable normal returns; skipped on exceptional exits; makes no termination claim by itself.
- **Frame condition (`@modifies`):** Declares the subset of arguments whose heap state a mutating method may modify (e.g., `@modifies v` or `@modifies()`). Trusted on `@axiom`s and verified fail-closed on `@contract`s via Z3 object-identity (`!==`) and backing-buffer (`buf(a) != buf(b)`) checks against every resize and write. Framing uses standard Julia predicates (`!==` and `!Base.mightalias`), encoded directly from their stock `IRCode` (naturally capturing the empty-array `Base.mightalias` nuance).
- **Read-only `@inbounds` auditing (`audit_inbounds`):** Every `Expr(:boundscheck, false)` site (and direct `@inbounds` `memoryrefnew`/`memoryrefget`/`memoryrefset!`/`memoryrefunset!` site) is checked by asking Z3 whether the skipped bounds-check throw block is reachable (`unsat` = `:proved`, `sat` = `:needs_precondition` with concrete counterexample). Live `Expr(:boundscheck, true)` checks naturally contribute their non-throwing bounds facts to subsequent statements, whereas unchecked `Expr(:boundscheck, false)` sites never self-bootstrap.
- **Multi-function stateful protocols:** `@contract` and `@axiom` attach strictly to real callable methods. Stateful protocols (`push!`, `pop!`, `empty!`, LIFO invariants) verify directly over stock inlined `IRCode` plus built-in `@axiom`s on `Base` resizing internals (`Base._growend_internal!`, `Base._growbeg_internal!`, etc.).

### 2.2 Out-of-Line Ownership, Redefinition & Inherited Contracts
| Declaration | Trust Status | Ownership & Redefinition Behavior |
| :--- | :--- | :--- |
| **`@contract`** | **Untrusted** (must be proved by `verify`) | Keyed by exact method signature (`_contract_for(::Type{sig})`). Survives method redefinition so the new body is automatically re-verified against the contract. |
| **`@axiom`** | **Trusted ground truth** (specific concrete method) | Bound to the specific `Method` identity (`_axiom_for(::Type{m.sig}) -> (m, meta)`). Supports `@requires`, `@ensures` (including `@old`), and `@modifies`. Automatically invalidated if the method is redefined. |

- **Exact-signature matching, Revise compatibility & piracy:** Both `@contract` and `@axiom` require exact signature equality with an existing method (supporting regular functions, `where T`, `Vararg`, and callable structs `(s::MyType{T})(x::T)`). Cross-module/cross-file duplicates or `@contract`/`@axiom` conflicts throw `ContractDefinitionError`; re-evaluating the same kind in the same `(mod, file)` overwrites cleanly under `Revise`. Attaching a contract to a foreign method is discouraged like Julia type piracy rather than hard-blocked.
- **Inherited contracts (advisory):** Contracts on strictly less-specific supertype methods (`inherited_contracts(m)`) surface as advisory notes during `verify` (never as caller assumptions); concrete methods intentionally diverging opt out with `@contract inherit=false "reason"`.

### 2.3 Modular Callee Verification & Establishment Rule
Proof status is **not** stored inside `ContractMetadata`. A caller may assume a callee's `@ensures` (with `@old(...)` evaluated on the pre-call heap) and `@modifies` frame at an `:invoke` site **only** when:
1. Every `@requires` clause of the callee is statically proved (`unsat` in Z3) at that exact pre-call site, **and**
2. Either the callee is an `@axiom`, **or** recursive `verify` on that callee specialization succeeds cleanly (`rcjulia_ok`, zero failed/needs-precondition/skipped safety/ensures/modifies obligations, and no active recursion cycle on the `VerifyContext` stack).

### 2.4 Soundness Invariants & Trusted Computing Base (TCB)
1. **Exact modular integer arithmetic (`AUFLIA` + `wrap64`/`wrap32`/`wrap16`/`wrap8`/`u64`):** Fixed-width integers are encoded as Z3 `Int` constrained to `[-2^{w-1}, 2^{w-1}-1]` with exact two's-complement wraparound (`wrap_w`), unsigned reinterpretation (`u_w`), and truncating division (`sdiv_t`). This avoids 64-bit SAT bit-blasting slowdowns (~750× faster on binary search) while remaining bit-exact on signed/unsigned overflow and wraparound.
2. **Houdini inductive loop invariants:** Natural loops (computed via `Compiler.construct_domtree`) are summarized by generating candidate invariants over loop-carried `PhiNode`s (unary bounds, relational pair bounds/sums, array-iterator element links, and quantified prefix accumulators for `checkbounds`/`all`), filtering by Z3-proved base case across all entry edges and Z3-proved inductive fixed-point across all back-edges under framed loop-entry heap havoc. Irreducible cycles (detected via 3-color DFS) leave `PhiNode`s and heaps completely unconstrained.
3. **Heap & aliasing model:** Arrays/Memories have distinct object IDs (`id`) and backing buffer identities (`buf(id)`), with SMT array heaps `len :: (Array Int Int)` and `data :: (Array Int (Array Int Int))`. Type-based non-aliasing (`elT1 !== elT2` for distinct concrete element types) asserts `buf(a) != buf(b)`; fresh `Core.memorynew` allocates a fresh buffer; `%new(Array, ref, size)` allocates a fresh object ID inheriting `buf` from `ref` (catching `vec(P)` aliasing automatically).
4. **Zero global mutable state:** All per-verification memoization, cycle stacks, and Z3 subprocess handles live strictly in explicit `VerifyContext` / `Z3Session` values (100% concurrency-safe across `Threads.@spawn`).
5. **TCB boundaries:** Static proofs assume data-race freedom (including concurrent finalizer mutations). Only `@axiom` declarations, user `@assume_effects`, Z3, and the `IRCode` → SMT-LIB2 encoder belong to the TCB.

---

## 3. Contract Storage & Predicate Language

- **Atomic Descriptor (`ContractMetadata`):** Immutable struct holding function name, defining module, `@requires` and `@ensures` `ClauseMeta` tuples (storing the generated predicate function objects directly), `modifies`, `inherit`/`inherit_reason`, `is_axiom`, source location, and `has_self_param`.
- **Idiomatic Predicates:** Ordinary Julia boolean functions supporting `@ensures expr`, `@ensures res -> expr`, and `@ensures ((a, b),) -> expr`.
- **Static `@old(expr)`:** Expands to `@noinline Contracts._old(expr)` (`Core.compilerbarrier(:const, x)`). Inside the shared `IRCode` encoder, `Contracts._old(arg)` re-evaluates `arg`'s backward SSA slice on `pre_heap` (remaining sound even if Julia CSEs `getfield` across `_old`).
- **RCJulia Validation (`check_rcjulia`):** Validates effect-freeness, no task state, no runtime calls, no `:foreigncall`, and termination (recognizing finite-container `checkbounds(Bool, A, I)` and `all`/`any` over concrete `Array`/`Memory`/`UnitRange` containers).

---

## 4. Developer Ergonomics & Surface API

| Entry Point (`Base.Experimental.Contracts`) | Purpose |
| :--- | :--- |
| **`@contract`** | Attach an out-of-line, statically verifiable contract to an existing method (`@contract f(x::T) begin ... end`, single-clause `@contract f(x::T) @requires(...)`, or `@contract inherit=false "reason" ...`). |
| **`@axiom`** | Attach a trusted ground-truth contract (`@requires`, `@ensures` with `@old`, `@modifies`) to an existing concrete method (invalidated on method redefinition). |
| **`@requires` / `@ensures` / `@modifies` / `@old`** | Preconditions, postconditions, framing clauses, and pre-state captures inside `@contract` or `@axiom` (using standard Julia `!==` and `!Base.mightalias`). |
| **`verify` / `@code_verified`** | Modular Z3 verification reporting proved, needs-precondition, failed, and skipped obligations with concrete counterexamples and suggested `@requires`. |
| **`@test_verified`** | Fail-closed CI/test-suite assertion ensuring all obligations discharge cleanly (with optional `allow_skipped=true`). |
| **`audit_inbounds`** | Read-only `@inbounds` auditor verifying existing `@inbounds` sites on unannotated Julia / `Base` code with concrete counterexamples. |

---

## 5. Implementation Status

- **Out-of-Line Surface (`base/contracts.jl`):** `@contract`, `@axiom`, `@requires`, `@ensures`, `@modifies`, `@old`, `verify`, `audit_inbounds`, `@code_verified`, `@test_verified`, `check_rcjulia`, and built-in `Base` mutator `@axiom`s.
- **Z3-Backed `IRCode` Verifier (`Compiler/src/contracts_verify.jl`):** Pure correctness overlay loaded under `Compiler.ContractsVerifier` with zero modifications to `Compiler/src/optimize.jl` or `Compiler/src/types.jl`. Verified against `Base.map!`, `Base.invperm`, `Base.sum`, `Base.minimum`, `Base.maximum`, `Base.extrema`, `Base.filter!`, `Base.reverse!`, `Base.searchsortedfirst`, `Compiler.searchsortedfirst`, `Compiler.heappush!`, `divrem`, LIFO `push!`/`pop!`, `@modifies` framing, and comprehensive soundness regression tests.
