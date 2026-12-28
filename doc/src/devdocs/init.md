# Initialization of the Julia runtime

How does the Julia runtime execute `julia -e 'println("Hello World!")'` ?

## `main()`

Execution starts at [`main()` in `cli/loader_exe.c`](https://github.com/JuliaLang/julia/blob/master/cli/loader_exe.c),
which calls `jl_load_repl()` in [`cli/loader_lib.c`](https://github.com/JuliaLang/julia/blob/master/cli/loader_lib.c)
which loads a few libraries, eventually calling [`jl_repl_entrypoint()` in `src/jlapi.c`](https://github.com/JuliaLang/julia/blob/master/src/jlapi.c).
The final thing `main()` does is to use the return value of `jl_load_repl()` as exit status.

## `jl_repl_entrypoint()`

`jl_repl_entrypoint()` calls [`libsupport_init()`](https://github.com/JuliaLang/julia/blob/master/src/support/libsupportinit.c)
to set the C library locale and to initialize the "ios" library (see [`ios_init_stdstreams()`](https://github.com/JuliaLang/julia/blob/master/src/support/ios.c)
and [Legacy `ios.c` library](@ref Legacy-ios.c-library)).

Next [`jl_parse_opts()`](https://github.com/JuliaLang/julia/blob/master/src/jloptions.c) is called to process
command line options. Note that `jl_parse_opts()` only deals with options that affect code generation
or early initialization. Other options are handled later by [`exec_options()` in `base/client.jl`](https://github.com/JuliaLang/julia/blob/master/base/client.jl).

`jl_parse_opts()` stores command line options in the [global `jl_options` struct](https://github.com/JuliaLang/julia/blob/master/src/julia.h).

`jl_resolve_sysimg_location()` searches configured paths for the base system image.
See [Julia images](@ref).

If a sysimage is found, it is pre-loaded via [`jl_preload_sysimg()` from `staticdata.c`](https://github.com/JuliaLang/julia/blob/master/src/staticdata.c).

Next it calls [`jl_init_()` in `init.c`](https://github.com/JuliaLang/julia/blob/master/src/init.c)
(which is closely related to `jl_init()` used for [Embedding Julia](@ref)), more on that in the
next section.

The penultimate step is to call `true_main()` and keep its return value.

Then it calls [`jl_atexit_hook()`](https://github.com/JuliaLang/julia/blob/master/src/init.c).
This calls `Base._atexit`, then calls [`jl_gc_run_all_finalizers()`](https://github.com/JuliaLang/julia/blob/master/src/gc-common.c)
and cleans up libuv handles, plus a bunch of other things.

Finally the return value of `true_main()` from above is returned by `jl_repl_entrypoint()`
which eventually reaches the top-level `main()` function which uses it as its exit status.

## `jl_init_()`

This function initializes a bunch of things, and also calls `libsupport_init()`
again (it does nothing the second time).

[`restore_signals()`](https://github.com/JuliaLang/julia/blob/master/src/signals-unix.c) is called
to zero the signal handler mask.

[`jl_init_tasks()`](https://github.com/JuliaLang/julia/blob/master/src/task.c) decides how the stacks of tasks are
switched (see [`JULIA_COPY_STACKS`](@ref JULIA_COPY_STACKS)). The root task is created later, by `jl_init_root_task()`
in the same file, which also sets `jl_current_task` to it.

`jl_install_default_signal_handlers()` initializes platform specific signal handlers
for `SIGSEGV` (OSX, Linux), and `SIGFPE` (Windows).
Other signals (`SIGINFO, SIGBUS, SIGILL, SIGTERM, SIGABRT, SIGQUIT, SIGSYS` and `SIGPIPE`) are
hooked up to [`sigdie_handler()`](https://github.com/JuliaLang/julia/blob/master/src/signals-unix.c)
which prints a backtrace.

[`jl_gc_init()`](https://github.com/JuliaLang/julia/blob/master/src/gc-stock.c) initializes the state of the
garbage collector that all threads share, such as its locks and the lists of objects to finalize.

[`jl_init_box_caches()`](https://github.com/JuliaLang/julia/blob/master/src/datatype.c) pre-allocates
global boxed integer value objects for values up to 1024. This speeds up allocation of boxed ints
later on. e.g.:

```c
jl_value_t *jl_box_uint8(uint32_t x)
{
    return boxed_uint8_cache[(uint8_t)x];
}
```

`jl_init_()` ends by calling `_finish_jl_init_()`, also defined in `src/init.c`.

## `_finish_jl_init_()`

[`jl_init_codegen()`](https://github.com/JuliaLang/julia/blob/master/src/codegen.cpp) initializes
the [LLVM library](https://llvm.org).

If a sysimage has been specified it is now loaded via
[`jl_restore_system_image()`](https://github.com/JuliaLang/julia/blob/master/src/staticdata.c)

Otherwise it calls
[`jl_init_types()`](https://github.com/JuliaLang/julia/blob/master/src/jltypes.c) creates `jl_datatype_t`
type description objects for the [built-in types defined in `julia.h`](https://github.com/JuliaLang/julia/blob/master/src/julia.h).
e.g.

```c
jl_any_type = jl_new_abstracttype(jl_symbol("Any"), core, NULL, jl_emptysvec);
jl_any_type->super = jl_any_type;

jl_type_type = jl_new_abstracttype(jl_symbol("Type"), core, jl_any_type, jl_emptysvec);

jl_int32_type = jl_new_primitivetype(jl_symbol("Int32"), core,
                                     jl_any_type, jl_emptysvec, 32);
```

Next up is [`jl_init_flisp()`](https://github.com/JuliaLang/julia/blob/master/src/ast.c)
which only initializes a lock. The pre-compiled femtolisp image containing the scanner/parser is loaded
when it is first used.

[`jl_init_serializer()`](https://github.com/JuliaLang/julia/blob/master/src/ircode.c) initializes
8-bit serialization tags for builtin `jl_value_t` values.

If there is no sysimg file (`sysimage.kind == JL_IMAGE_KIND_NONE`) then the `Core` and `Main` modules are
created and `boot.jl` is evaluated:

- [`jl_init_intrinsic_functions()`](https://github.com/JuliaLang/julia/blob/master/src/builtins.c)
creates a new Julia module `Intrinsics` containing constant `jl_intrinsic_type` symbols. These define
an integer code for each [intrinsic function](https://github.com/JuliaLang/julia/blob/master/src/intrinsics.cpp).
[`emit_intrinsic()`](https://github.com/JuliaLang/julia/blob/master/src/intrinsics.cpp) translates
these symbols into LLVM instructions during code generation.

- [`jl_init_primitives()`](https://github.com/JuliaLang/julia/blob/master/src/builtins.c) hooks C
functions up to Julia function symbols. e.g. the entry `XX(is,"===")` in the table `JL_BUILTIN_FUNCTIONS` in
[`builtin_proto.h`](https://github.com/JuliaLang/julia/blob/master/src/builtin_proto.h) makes it create the
function `Core.:(===)` and call `jl_mk_builtin_func()` to give it a method that calls the C function `jl_f_is()`.

- [`jl_init_main_module()`](https://github.com/JuliaLang/julia/blob/master/src/toplevel.c) initializes
the global "Main" module.

- [`jl_load(jl_core_module, "boot.jl")`](https://github.com/JuliaLang/julia/blob/master/src/toplevel.c)
calls `jl_load_()` in the same file which then calls
[`jl_parse_eval_all`](https://github.com/JuliaLang/julia/blob/master/src/toplevel.c). That then repeatedly
calls [`jl_toplevel_eval_flex()`](https://github.com/JuliaLang/julia/blob/master/src/toplevel.c)
to execute [`boot.jl`](https://github.com/JuliaLang/julia/blob/master/base/boot.jl). <!-- TODO – drill
down into eval? -->

- [`post_boot_hooks()`](https://github.com/JuliaLang/julia/blob/master/src/jltypes.c) initializes
global C pointers to Julia globals defined in `boot.jl`.

From this point on, the code is again uniform, regardless of whether there is a sysimage or not.

Now it runs a loop to call
[`jl_module_run_initializer()`](https://github.com/JuliaLang/julia/blob/master/src/toplevel.c) for
each deserialized module to run the `__init__()` function.

Finally [`jl_install_sigint_handler()`](https://github.com/JuliaLang/julia/blob/master/src/signals-unix.c)
is called

!!! sidebar "sysimg"
    If there is a sysimg file, it contains a pre-cooked image of the `Core` and `Main` modules (and
    whatever else is created by `boot.jl`). See [Julia images](@ref).

    [`jl_restore_system_image()`](https://github.com/JuliaLang/julia/blob/master/src/staticdata.c) deserializes
    the saved sysimg into the current Julia runtime environment, which takes the place of `jl_init_types()`
    and of the steps that end with evaluating `boot.jl`.

    Note: [`jl_restore_system_image()` (and `staticdata.c` in general)](https://github.com/JuliaLang/julia/blob/master/src/staticdata.c)
    uses the [Legacy `ios.c` library](@ref Legacy-ios.c-library).

## `true_main()`

[`true_main()`](https://github.com/JuliaLang/julia/blob/master/src/jlapi.c) looks up
[`Base._start`](https://github.com/JuliaLang/julia/blob/master/base/client.jl) with
[`jl_get_global_value()`](https://github.com/JuliaLang/julia/blob/master/src/module.c) and
[`jl_apply()`](https://github.com/JuliaLang/julia/blob/master/src/julia.h) executes it.

If `Base._start` is not defined, which is the case while the system image is built, `true_main()` instead
passes the `.jl` "program" file that was supplied on the command line to
[`exec_program()`](https://github.com/JuliaLang/julia/blob/master/src/jlapi.c). This calls
[`jl_load(jl_main_module, program)`](https://github.com/JuliaLang/julia/blob/master/src/toplevel.c), which
evaluates the file in the same way as `boot.jl` above.

## `Base._start`

[`Base._start`](https://github.com/JuliaLang/julia/blob/master/base/client.jl) calls [`Base.exec_options`](https://github.com/JuliaLang/julia/blob/master/base/client.jl) which calls [`Base.parse_input_line`](https://github.com/JuliaLang/julia/blob/master/base/client.jl) to create an expression object and [`Core.eval(Main, ex)`](@ref Core.eval) to execute the parsed expression `ex` in the module context of `Main`.

## `Core.eval`

[`Core.eval(Main, ex)`](@ref Core.eval) calls [`jl_toplevel_eval_in(m, ex)`](https://github.com/JuliaLang/julia/blob/master/src/toplevel.c),
which calls the function that `Core._toplevel_eval` is set to. By default this is
[`__script_exit_eval`](https://github.com/JuliaLang/julia/blob/master/JuliaLowering/src/hooks.jl) in JuliaLowering,
which lowers the expression and calls [`jl_eval_thunk`](https://github.com/JuliaLang/julia/blob/master/src/toplevel.c)
with each code thunk that it gets. `jl_eval_thunk` implements a simple heuristic to decide whether to compile a given code thunk or run it by interpreter.
When given `println("Hello World!")`, it would usually decide to run the code by interpreter, in which case it calls
[`jl_interpret_toplevel_thunk`](https://github.com/JuliaLang/julia/blob/master/src/interpreter.c), which then calls
[`eval_body`](https://github.com/JuliaLang/julia/blob/master/src/interpreter.c).

The stack dump below shows how the interpreter works its way through various methods of [`Base.println()`](@ref)
and [`Base.print()`](@ref) before arriving at [`write(s::LibuvStream, str::String)`](https://github.com/JuliaLang/julia/blob/master/base/stream.jl)
which does `ccall(jl_uv_write())`.

[`jl_uv_write()`](https://github.com/JuliaLang/julia/blob/master/src/jl_uv.c) calls `uv_write()`
to write "Hello World!" to `JL_STDOUT`. See [Libuv wrappers for stdio](@ref Libuv-wrappers-for-stdio).:

```
Hello World!
```

Some frames that only pass on the call are left out. The debugger shows a few of the C functions with an additional
`i` in front of their name, such as `ijl_apply_generic` (see [gdb debugging tips](@ref gdb-debugging-tips)).

| Stack frame                     | Source code                  | Notes                                                          |
|:------------------------------- |:---------------------------- |:-------------------------------------------------------------- |
| `jl_uv_write()`                 | `jl_uv.c`                    | called through [`ccall`](@ref)                                 |
| `uv_write_async()`              | `stream.jl`                  |                                                                |
| `_uv_write_wait()`              | `stream.jl`                  | waits until libuv has written the data                         |
| `_unsafe_write_owned()`         | `stream.jl`                  |                                                                |
| `write()`                       | `stream.jl`                  | `write(s::LibuvStream, str::Union{String, SubString{String}})` |
| `print()`                       | `strings/io.jl`              | `print(io::IO, s::Union{String,SubString{String}})`            |
| `print()`                       | `strings/io.jl`              | `print(io::IO, xs...)`                                         |
| `jl_apply_generic()`            | `gf.c`                       | `Base.print(Base.TTY, String, String)`                         |
| `println()`                     | `coreio.jl`                  | `println(x) = print(stdout, x, "\n")`                          |
| `jfptr_println`                 |                              | wrapper for the [JL Call Convention](@ref)                     |
| `jl_apply_generic_site()`       | `gf.c`                       | `Base.println(String)`                                         |
| `do_call()`                     | `interpreter.c`              |                                                                |
| `eval_body()`                   | `interpreter.c`              |                                                                |
| `jl_interpret_toplevel_thunk()` | `interpreter.c`              |                                                                |
| `jl_eval_thunk()`               | `toplevel.c`                 |                                                                |
| `_eval()`                       | `JuliaLowering/src/eval.jl`  |                                                                |
| `__script_exit_eval()`          | `JuliaLowering/src/hooks.jl` |                                                                |
| `jl_apply()`                    | `julia.h`                    |                                                                |
| `jl_toplevel_eval_in()`         | `toplevel.c`                 |                                                                |
| `Core.eval()`                   | `boot.jl`                    |                                                                |
| `exec_options()`                | `client.jl`                  |                                                                |
| `_start()`                      | `client.jl`                  |                                                                |
| `jl_apply()`                    | `julia.h`                    |                                                                |
| `true_main()`                   | `jlapi.c`                    |                                                                |
| `jl_repl_entrypoint()`          | `jlapi.c`                    |                                                                |
| `main()`                        | `cli/loader_exe.c`           |                                                                |

Since our example has just one function call, which has done its job of printing "Hello World!",
the stack now rapidly unwinds back to `main()`.
