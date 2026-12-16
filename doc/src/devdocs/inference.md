# Inference

## How inference works

In the Julia compiler, "type inference" refers to the process of deducing the types of later
values from the types of input values. Julia's approach to inference has been described in
the blog posts below:
1. [Shows a simplified implementation of the data-flow analysis algorithm, that Julia's type inference routine is based on.](https://aviatesk.github.io/posts/data-flow-problem/)
2. [Gives a high level view of inference with a focus on its inter-procedural convergence guarantee.](https://juliahub.com/blog/inference-convergence-algorithm-in-julia)
3. [Explains a refinement on the algorithm introduced in 2.](https://juliahub.com/blog/inference-convergence-algorithm-in-julia-revisited)

## Debugging compiler.jl

You can start a Julia session, edit `compiler/*.jl` (for example to
insert `print` statements), and then replace `Core.Compiler` in your
running session by navigating to `base` and executing
`include("compiler/compiler.jl")`. This trick typically leads to much faster
development than if you rebuild Julia for each change.

Alternatively, you can use the [Revise.jl](https://github.com/timholy/Revise.jl)
package to track the compiler changes by using the command
`Revise.track(Core.Compiler)` at the beginning of your Julia session. As
explained in the [Revise documentation](https://timholy.github.io/Revise.jl/stable/),
the modifications to the compiler will be reflected when the modified files
are saved.

A convenient entry point into inference is `typeinf_code`. Here's a
demo running inference on `convert(Int, UInt(1))`:

```julia
# Get the method
atypes = Tuple{Type{Int}, UInt}  # argument types
mths = methods(convert, atypes)  # worth checking that there is only one
m = first(mths)

# Create variables needed to call `typeinf_code`
interp = Core.Compiler.NativeInterpreter()
sparams = Core.svec(Int)   # the method's static parameters (here `T = Int`)
run_optimizer = true       # run all inference optimizations
types = Tuple{typeof(convert), atypes.parameters...} # Tuple{typeof(convert), Type{Int}, UInt}
Core.Compiler.typeinf_code(interp, m, types, sparams, run_optimizer)
```

If your debugging adventures require a `MethodInstance`, you can look it up by
calling `Core.Compiler.specialize_method` using many of the variables above.
A `CodeInfo` object may be obtained with
```julia
# Returns the CodeInfo object for `convert(Int, ::UInt)`:
ci = (@code_typed convert(Int, UInt(1)))[1]
```

## The inlining algorithm (`inline_worthy`)

Much of the hardest work for inlining runs in `ssa_inlining_pass!`.
However, if your question is "why didn't my function inline?"
then you will most likely be interested in `inline_worthy`,
which makes a decision to inline the function call or not.

`inline_worthy` implements a cost-model, where "cheap" functions get
inlined; more specifically, we inline functions if their anticipated
run-time is not large compared to the time it would take to
[issue a call](https://en.wikipedia.org/wiki/Calling_convention) to
them if they were not inlined. The cost-model is extremely simple and
ignores many important details: for example, all `for` loops are
analyzed as if they will be executed once, and the cost of an
`if...else...end` includes the summed cost of all branches. It's also
worth acknowledging that we currently lack a suite of functions
suitable for testing how well the cost model predicts the actual
run-time cost, although
[BaseBenchmarks](https://github.com/JuliaCI/BaseBenchmarks.jl)
provides a great deal of indirect information about the successes and
failures of any modification to the inlining algorithm.

The foundation of the cost-model is a lookup table, implemented in
`add_tfunc` and its callers, that assigns an estimated cost (measured
in CPU cycles) to each of Julia's intrinsic functions. These costs are
based on
[standard ranges for common architectures](http://ithare.com/wp-content/uploads/part101_infographics_v08.png)
(see
[Agner Fog's analysis](https://www.agner.org/optimize/instruction_tables.pdf)
for more detail).

We supplement this low-level lookup table with a number of special
cases. For example, an `:invoke` expression (a call for which all
input and output types were inferred in advance) is assigned a fixed
cost (currently 20 cycles). In contrast, a `:call` expression, for
functions other than intrinsics/builtins, indicates that the call will
require dynamic dispatch, in which case we assign a cost set by
`Params.inline_nonleaf_penalty` (currently set at `1000`). Note
that this is not a "first-principles" estimate of the raw cost of
dynamic dispatch, but a mere heuristic indicating that dynamic
dispatch is extremely expensive.

Each statement gets analyzed for its total cost in a function called
`statement_cost`. You can display the cost associated with each statement
as follows:
```jldoctest; filter=r"tuple.jl:\d+"
julia> Base.print_statement_costs(stdout, map, (typeof(sqrt), Tuple{Int},)) # map(sqrt, (2,))
map(f, t::Tuple{Any}) @ Base tuple.jl:358
  0 1 ─ %1  = $(Expr(:boundscheck, true))::Bool
  0 │   %2  =   builtin Base.getfield(_3, 1, %1)::Int64
  1 │   %3  = intrinsic Base.sitofp(Float64, %2)::Float64
  0 │   %4  = intrinsic Base.lt_float(%3, 0.0)::Bool
  0 └──       goto #3 if not %4
  0 2 ─          invoke Base.Math.throw_complex_domainerror(:sqrt::Symbol, %3::Float64)::Union{}
  0 └──       unreachable
 20 3 ─ %8  = intrinsic Core.Intrinsics.sqrt_llvm(%3)::Float64
  0 └──       goto #4
  0 4 ─       goto #5
  0 5 ─ %11 =   builtin Core.tuple(%8)::Tuple{Float64}
  0 └──       return %11

```

The line costs are in the left column. This includes the consequences of inlining and other forms of optimization.

## Generated functions driven by a custom interpreter

A `@generated` method normally obtains its body from a `Core.GeneratedFunctionStub`, i.e.
from user code that returns an expression. A method whose generator is a
`Core.GeneratedFunctionTransform` obtains it from a custom `AbstractInterpreter` instead:

```@docs
Core.GeneratedFunctionTransform
```

The pieces involved:

- `jl_code_for_staged` (`src/method.c`) runs this generator kind in the requested world
  with `in_pure_callback` cleared. Other generators run in their method's
  `primary_world` as pure callbacks, which would keep the inner inference from seeing
  the world counter it must cap its results at.
- The call method in `base/reflection.jl` constructs `interp = gen(world)` and forwards
  to `generated_function_transform_body` (`Compiler/src/generated_function_transform.jl`)
  of the `Compiler` module `interp` belongs to, so an interpreter written against a
  separately loaded `Compiler` is served by that module. That function checks the
  interpreter and the method, reserves the specialization in the inference engine under
  a key of its own, so that a request for the same body on the same thread throws
  instead of recurring and other threads wait, calls `generate_transformed_body`, and
  checks the world range and the edges of the body it returns.
- `generate_transformed_body` is the extension point. Its default method returns
  `ForwardedCall()`, for which `forwarded_invoke_body` runs `typeinf_ext_toplevel` on the
  looked-up `MethodInstance` and makes the stub with the resulting `CodeInstance` as its
  edge, its world range bounded by that instance and by the lookup. An interpreter that
  needs other code adds a method for its own type, which returns typed IR for the
  generated method's own `MethodInstance` (see below), and `ForwardedCall()` for what it
  does not transform.
- When the request for a forwarding body comes from inference with the same owner,
  `forwarded_call_body` answers it with the call `f(args...)` as source, and no inner
  inference is started. The call is inferred as a frame of the requesting run, so
  recursion through the generated method is an ordinary inference cycle. While
  `forwarded_invoke_body` runs for another requester, the thread holds a second
  reservation of the specialization, so that the owner's inference in that run is
  answered with the call as well instead of being refused.
- For IR, `publish_transformed_ir!` types it with `ir_abstract_constant_propagation`,
  runs the optimizer's IR passes, computes the effects with `ipo_dataflow_analysis!`,
  and publishes the result with `publish_codeinst!` (`Compiler/src/typeinfer.jl`), the
  tail of `finish!` for code that did not come out of an `InferenceState`. Code already
  published this way for that `MethodInstance` and owner is invoked without generating
  anything. Code the interpreter inferred from a returned body is not: an ordinary call
  in a body is resolved by whichever compiler infers it.
- `maybe_stage_gft` lets a non-native interpreter stage a miss before it reserves the
  specialization for inference. `jl_code_for_staged_with_owner` passes the requesting
  owner to the generator, which can return the derived `CodeInstance` directly even
  when the two interpreters have separate caches. `DerivedGFT` in `analysis_results`
  distinguishes this code from an inferred stub. Its source is kept for reflection.
- Inference does not request caching of the unoptimized stub. The expensive part, the
  derived code, is already cached. `method_for_inference_heuristics` skips this generator
  so that checking for recursion does not generate the body a second time.
- In a caller, inference resolves `invoke` with a constant `CodeInstance` to
  `InvokeCICallInfo` (`abstract_invoke`). When the generated stub invokes its own
  published `DerivedGFT` code and the JIT has that code, inference uses its effects.
  `handle_invoke_call!` can inline the retained IR if its calls are resolved. Otherwise
  it emits an `:invoke` of exactly that `CodeInstance`, never another compilation of
  its `MethodInstance`.
- `typeinf_ext` does not recur on a `MethodInstance` this thread is already inferring
  (`jl_engine_hasreserved`, as `jl_type_infer` does), which bounds recursion through the
  generated method.

The contract of the extension point:

```@docs
Base.Compiler.generate_transformed_body
Base.Compiler.get_transform_input
```
