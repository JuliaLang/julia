# RCJulia mode

[`Core._rcjulia_call`](@ref) runs a call in a mode in which everything that completes is `:foldable` by
construction. Its docstring says what the mode allows. This page is about how such calls are run: where the checks are,
and how compiled code gets the same outcome as the interpreter.

## The interpreter defines the outcome

The *outcome* of a call is the value that it returns, the exception that it throws, or the operation that traps (a
[`CapabilityError`](@ref)). It has to be the same whether the call is interpreted, compiled, inlined into another one,
folded by the compiler, or comes from a package image. In doubt, what the interpreter does is right, and everything else has to
agree with it. The only exception is which `NaN` an operation returns. (`StackOverflowError`, `OutOfMemoryError`,
`InterruptException` and `Base.CancellationRequest` are not outcomes of the call.)

Most checks are in the C functions of the builtins and intrinsics (`jl_check_rc` in `src/builtins.c`,
`src/runtime_intrinsics.c` and others). They ask whether the current task is in the mode (`jl_task_t.rcjulia`). The interpreter
(`src/interpreter.c`) adds those that need the source or the frames:

  - a method with a jump backwards is refused when it is called (`:backedge`);
  - a method that has an active frame may only be called again if the arguments are smaller, or if the call is at
    other types that are not larger than those of the outermost frame (`:recursion`);
  - no more than 1000 frames are nested (`:depth_limit`). There is one frame for each call of a generic function.

What runs in between but is not part of the call, such as finalizers, generators and the compiler, runs outside of the mode
(`jl_rc_save`, `jl_rc_clear`, `jl_rc_resume`).

## Compiled code

A method is compiled for the mode when it is first called (`rc_code_for` in `src/interpreter.c`). The code is made by the
ordinary compiler with a `NativeInterpreter` whose `cache_owner` is `:rcjulia`, and its `CodeInstance`s are in the
same caches as others. So worlds, edges, invalidation and package images work as they do for ordinary code, and neither kind of
code is ever found by a look-up for the other. The passes that are special for the mode are in `Compiler/src/restricted.jl`.

Before the optimizer runs, each operation that could trap becomes a call of the C function that checks
it, `Core._rc_apply(op, args...)`. What is left as it is are operations on a list, for argument types for which the inline code
has the outcome of the C function. No call is `:nothrow`, since any call could trap. So no pass needs to know about the mode, and one that deletes
or moves something wrongly would do so in ordinary code, too. After the optimizer, `verify_restricted` checks that the
code contains nothing else. If it finds something, or if the compiler throws an error for another reason, the error is printed, and the
interpreter runs the method.

### Frames

Inlining hides frames which the interpreter would count and compare. The compiler therefore notes for each `CodeInstance` which method
instances are hidden and how many frames these are at most (`RestrictedInfo`), and codegen emits a guard at the entry
of the function:

```c
if (ct->rc_depth <= 1000 - height && (ct->rc_mask & bits_of_hidden_methods) == 0)
    // the body
else
    return jl_rc_invoke_slow(...);
```

`rc_depth` is the number of frames below the call. The caller writes it just before each call. `rc_mask` has a bit for
each method with a recorded frame. If the guard holds, none of the hidden calls could have trapped. Otherwise `jl_rc_invoke_slow`
looks at the frames themselves. If it cannot show either that all calls are permitted, the interpreter runs this one call, and the calls that it makes
try compiled code again.

The frame of a function is only recorded in `ct->rc_frames` if something that it calls may come back to its method. If a
method only calls itself directly, the comparison is made in front of the call (`Core._rc_descend`), and no record is
needed.

A call with constant arguments can be folded by running it under the mode, in the interpreter, at compile time. Its frames count as hidden ones.

### Handlers

A trap cannot be caught in the mode. So each `catch` block of compiled code starts with a call of `jl_rc_catch`, which
throws a trap on to the next handler.

## Working on this

  - `ccall(:jl_rc_set_compile, Cint, (Cint,), 0)` switches to the interpreter, and `1` back. `--compile=min` also has the effect
    that everything is interpreted.
  - `ccall(:jl_rc_compiler_errors, UInt64, ())` is how often the compiler failed on code for the mode. The tests ask
    for this, because such a method is interpreted, with the right outcome.
  - `test/rcjulia_fuzz.jl` compares the two engines and ordinary Julia on random programs. Run it with many more seeds than the
    tests do after changing anything here:

    ```
    julia test/rcjulia_fuzz.jl --jobs=16 --seeds=1:100000
    ```
  - The optimized code of a function for the mode is what `code_typed` returns with an interpreter for the same owner:

    ```julia
    using Base.Compiler: NativeInterpreter, InferenceParams
    interp = NativeInterpreter(Base.get_world_counter(); inf_params=InferenceParams(; cache_owner=:rcjulia))
    code_typed(f, (Int,); interp)
    ```

## Images

A package image contains the code of the mode for the methods that ran in it while the package was precompiled. A system image
contains none. The interpreter needs the lowered source, so an image that was made with `--strip-ir` cannot run everything in the mode, and
`--trim` refuses programs that call `Core._rcjulia_call`.
