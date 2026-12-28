# [gdb debugging tips](@id gdb-debugging-tips)

## Displaying Julia variables

Within `gdb`, any `jl_value_t*` object `obj` can be displayed using

```
(gdb) call jl_(obj)
```

The object will be displayed in the `julia` session, not in the gdb session. This is a useful
way to discover the types and values of objects being manipulated by Julia's C code.

Similarly, if you're debugging some of Julia's internals (e.g., the compiler), you can print
`obj` using

```julia
ccall(:jl_, Cvoid, (Any,), obj)
```

This is a good way to circumvent problems that arise from the order in which julia's output streams
are initialized.

Julia's flisp interpreter uses `value_t` objects; these can be displayed with `call fl_print(fl_ctx, ios_stdout, obj)`.

## Names of Julia's C functions in gdb

Most C functions that Julia exports are compiled with an additional `i` in front of their name (they are listed in
[`jl_exported_funcs.inc`](https://github.com/JuliaLang/julia/blob/master/src/jl_exported_funcs.inc)). For example,
the function `jl_throw` of the source code is called `ijl_throw` in gdb. The function that gdb knows as `jl_throw` is only
a stub in `libjulia` for other programs. Julia itself does not call it, so use the name with the `i` for breakpoints.
The stubs have no type information either, so the name with the `i` is also needed to use the value that such a
function returns.

gdb shows the names of functions compiled by the JIT only if the environment variable `ENABLE_GDBLISTENER` is set to `1`,
or if a debug build of Julia is used.

## Useful Julia variables for Inspecting

While the addresses of many variables, like singletons, can be useful to print for many failures,
there are a number of additional variables (see `julia.h` for a complete list) that are even more
useful.

  * (when in `ijl_apply_generic`) `mfunc` and
    `ijl_uncompress_ir(mfunc->def.method, 0, mfunc->def.method->source)` :: for figuring out a bit about the call-stack
  * `jl_lineno` and `jl_filename` :: for figuring out what line in a test to go start debugging from
    (or figure out how far into a file has been parsed)
  * `$1` :: not really a variable, but still a useful shorthand for referring to the result of the
    last gdb command (such as `print`)
  * `jl_options` :: sometimes useful, since it lists all of the command line options that were successfully
    parsed
  * `jl_uv_stderr` :: because who doesn't like to be able to interact with stdio

## Useful Julia functions for Inspecting those variables

  * `jl_print_task_backtraces(0)` :: Similar to gdb's `thread apply all bt` or lldb's `thread backtrace
    all`. Runs all threads while printing backtraces for all existing tasks.
  * `jl_gdblookup($pc)` :: For looking up the current function and line.
  * `jl_gdblookupci($pc)` :: For looking up the current code instance object. This only works for code that was
    compiled by the JIT, and returns `NULL` for code from a system image. In a frame that is not the innermost one,
    use `$pc - 1`, since `$pc` is the address after the call.
  * `jl_gdbdumpcode(mi)` :: For dumping all of `code_typed/code_llvm/code_asm` when the REPL is not working right.
  * `jlbacktrace()` :: For dumping the current Julia backtrace stack to stderr. Only usable after
    `record_backtrace()` has been called.
  * `jl_dump_llvm_value(Value*)` :: For invoking `Value->dump()` in gdb, where it doesn't work natively.
    For example, `ctx.f` in `emit_call` is the LLVM function that is being generated.
  * `jl_dump_llvm_module(Module*)` :: For invoking `Module->dump()` in gdb, where it doesn't work natively.
  * `Type->dump()` :: only works in lldb. Note: add something like `;1` to prevent lldb from printing
    its prompt over the output
  * `ijl_eval_string("expr")` :: for invoking side-effects to modify the current state or to lookup
    symbols
  * `jl_typeof(jl_value_t*)` :: for extracting the type tag of a Julia value (in gdb, call `macro define jl_typeof jl_typeof`
    first, or pick something short like `ty` for the first arg to define a shorthand)

## Inserting breakpoints for inspection from gdb

In your `gdb` session, set a breakpoint in `jl_breakpoint` like so:

```
(gdb) break jl_breakpoint
```

Then within your Julia code, insert a call to `jl_breakpoint` by adding

```julia
ccall(:jl_breakpoint, Cvoid, (Any,), obj)
```

where `obj` can be any variable or tuple you want to be accessible in the breakpoint.

It's particularly helpful to back up to the `jl_apply` frame, from which you can display the arguments
to a function using, e.g.,

```
(gdb) call jl_(args[0])
```

Another useful frame is `emit_function`, which generates the LLVM IR for a method instance. Its argument `lam` is the
`jl_method_instance_t*`, and `src` is the final `CodeInfo` sent into code generation:

```
(gdb) p jl_(lam)
(gdb) p jl_(src)
```

## Inserting breakpoints upon certain conditions

### Loading a particular file

The files of `Base` are loaded by the C function `jl_load_` during the [bootstrap](@ref debugging-bootstrap). Let's say
the file is `int.jl`. The condition skips the length that is stored in front of the characters of a `String`:

```
(gdb) break ijl_load_ if $_streq((char*)filename + sizeof(size_t), "int.jl")
```

Outside of the bootstrap, `include` is implemented in Julia and does not call this function.

### Calling a particular method

Once the program is stopped at a place where the function is defined, look up the function object and compare it
with the called one:

```
(gdb) set $f = ijl_eval_string("function_to_break")
(gdb) break ijl_apply_generic if F == $f
```

In an optimized build, gdb may not know `F` at this breakpoint. On x86-64 Linux, it is in a register at the first
instruction of the function, so `break *ijl_apply_generic if $rdi == $f` can be used instead. Calls from interpreted code
go through `jl_apply_generic_site`, and calls whose target was found at compile time use neither function.

Since this function is used for every dynamic call, you will make everything 1000x slower if you do this.

## Dealing with signals

Julia requires a few signals to function properly. The profiler uses `SIGUSR2` for sampling and
the garbage collector uses `SIGSEGV` for threads synchronization. If you are debugging some code
that uses the profiler or multiple threads, you may want to let the debugger ignore these signals
since they can be triggered very often during normal operations. The command to do this in GDB
is (replace `SIGSEGV` with `SIGUSR2` or other signals you want to ignore):

```
(gdb) handle SIGSEGV noprint nostop pass
```

The corresponding LLDB command is (after the process is started):

```
(lldb) pro hand -p true -s false -n false SIGSEGV
```

If you are debugging a segfault with threaded code, you can set a breakpoint on `jl_fprint_critical_error`
(`sigdie_handler` should also work on Linux and BSD) in order to only catch the actual segfault
rather than the GC synchronization points.

## [Debugging during Julia's build process (bootstrap)](@id debugging-bootstrap)

Errors that occur during `make` need special handling. Julia is built in several stages. Each of them constructs a system
image in `usr/lib/julia` that the next one starts from: `basecompiler` (the compiler and what it needs of `Base`), `sysbase`
(all of `Base`), and `sys` (with precompiled code). To see what commands are running at the time of failure, use
`make VERBOSE=1`.

At the time of this writing, you can debug build errors during the `basecompiler` phase from the `base`
directory using:

```
julia/base$ gdb --args ../usr/bin/julia-debug -C native -g0 -O1 --output-ji /tmp/basecompiler.ji Base_compiler.jl --dataroot ../usr/share/
```

You can debug the `sysbase` phase using:

```
julia/base$ gdb --args ../usr/bin/julia-debug -C native -J ../usr/lib/julia/basecompiler-debug.so --output-ji /tmp/sysbase.ji sysimg.jl --buildroot ./ --dataroot ../usr/share/
```

By default, any errors will cause Julia to exit, even under gdb. To catch an error "in the act",
set a breakpoint in `ijl_throw` (there are several other useful spots, for specific kinds of failures,
including: `ijl_error`, `ijl_too_few_args`, and `ijl_too_many_args`).

## Examining the function that throws an error

Once an error is caught, a useful technique is to walk up the stack and examine the functions. As an example, take this file
`t1.jl`:

```julia
@noinline half(x::Int) = iseven(x) ? x >> 1 : throw(DomainError(x, "not even"))
@noinline quarter(x) = half(half(x))
quarter(6)
```

and run it with `ENABLE_GDBLISTENER=1 gdb --args julia t1.jl`:

```
(gdb) break ijl_throw
(gdb) run
Thread 1 "julia" hit Breakpoint 1, ijl_throw (e=0x7fffebf66b70) at src/task.c:830
(gdb) p jl_(e)
DomainError(val=3, msg="not even")
$1 = void
(gdb) bt 5
#0  ijl_throw (e=0x7fffebf66b70) at src/task.c:830
#1  0x00007fffecb0033e in julia_half_0 () at t1.jl:1
#2  0x00007fffecb001c2 in julia_quarter_0 () at t1.jl:2
#3  0x00007fffecb00220 in jfptr_quarter_0 ()
#4  0x00007ffff727f5a3 in _jl_invoke_compile (F=0x7fffe6c22b50, args=0x7fffffffa6d8, nargs=1, mfunc=0x7fffebfe6010, ...) at src/gf.c:4989
...
```

The error was thrown in frame #1, by `julia_half_0`. This is the uniqued name for some method of `half`. To find out
which one, go to this frame and look up the code instance:

```
(gdb) frame 1
#1  0x00007fffecb0033e in julia_half_0 () at t1.jl:1
(gdb) p jl_(jl_gdblookupci($pc - 1))
CodeInstance(min_world=0x3087, max_world=0xffffffffffffffff) for MethodInstance half(Int64) from half(Int64)
$2 = void
```

The `def` field of the code instance is usually the method instance, and its `specTypes` field is the type signature:

```
(gdb) set $mi = (jl_method_instance_t*)jl_gdblookupci($pc - 1)->def
(gdb) p jl_($mi->specTypes)
Tuple{typeof(Main.half), Int64}           # <-- type signature for julia_half_0
$3 = void
```

Then, we can look at the lowered code of this function:

```
(gdb) p jl_(ijl_uncompress_ir($mi->def.method, 0, $mi->def.method->source))
Core.CodeInfo(code=Array{Any, 1}(dims=(11,), mem=Memory{Any}(11, 0x7fffebfc1280)[
  Main.iseven,
  Expr(:call, SSAValue(1), Core.SlotNumber(id=2)),
  Core.GotoIfNot(cond=SSAValue(2), dest=7),
...
```

and at the code after type inference and optimization:

```
(gdb) p jl_(jl_gdbcodetyped1($mi, ijl_get_world_counter()))
```

Finally, and perhaps most usefully, we can force the function to be compiled again in order to step
through the codegen process. To do this, set a breakpoint somewhere useful (e.g. `emit_function`, `emit_expr`, `emit_call`,
etc.) and call `jl_gdbdumpcode`:

```
(gdb) break emit_function if lam == $mi
(gdb) call jl_gdbdumpcode($mi)
... # your breakpoint here
```

Without the condition, the breakpoint may first be hit for functions of the compiler that are compiled on the way.

## Debugging precompilation errors

Module precompilation spawns a separate Julia process to precompile each module. Setting a breakpoint
or catching failures in a precompile worker requires attaching a debugger to the worker. The easiest
approach is to set the debugger watch for new process launches matching a given name. For example:

```
(gdb) attach -w -n julia-debug
```

or:

```
(lldb) process attach -w -n julia-debug
```

Then run a script/command to start precompilation. As described earlier, use conditional breakpoints
in the parent process to catch specific file-loading events and narrow the debugging window. (some
operating systems may require alternative approaches, such as following each `fork` from the parent
process)

## Mozilla's Record and Replay Framework (rr)

Julia now works out of the box with [rr](https://rr-project.org/), the lightweight recording and
deterministic debugging framework from Mozilla. This allows you to replay the trace of an execution
deterministically. The replayed execution's address spaces, register contents, syscall data etc
are exactly the same in every run.

A recent version of rr (3.1.0 or higher) is required.

### Reproducing concurrency bugs with rr

rr simulates a single-threaded machine by default. In order to debug concurrent
code you can use `rr record --chaos` which will cause rr to simulate between
one to eight cores, chosen randomly. You might therefore want to set `JULIA_NUM_THREADS=8`
and rerun your code under rr until you have caught your bug.
