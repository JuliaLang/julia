Julia v1.15 Release Notes
=========================

New language features
---------------------

* `@sync`, `Threads.@threads` and `Experimental.@sync` blocks now scope a cancellation source
  (see `Base.CancellationTokenSource`) over their children, so cancelling an enclosing scope
  reaches everything spawned within. Except for `Experimental.@sync`, the blocks' teardown
  awaits internal tasks per the requested cancellation severity ([#60281]).
* Task cancellation is now supported, organized around cancellation tokens:
  `Base.CancellationTokenSource` is a level-triggered, tree-structured cancellation scope
  (cancelling a source cancels its whole subtree, at monotonically escalating severities), and
  `Base.CancellationToken` is its observe/wait view. The token governing a computation is carried
  as a scoped value (`Base.CANCEL_TOKEN`, established with the standard `ScopedValues` API) that
  propagates to child tasks; blocking operations
  (`wait`, `lock`, Channel operations, `sleep`, stream and command I/O, Sockets, FileWatching,
  ...) accept a `cancel` keyword argument defaulting to the scoped token and throw a
  `Base.CancellationRequest` while it is cancelled. Cancellation is uniformly level-triggered:
  cleanup code that must block under a cancelled scope shields itself with `cancel = nothing`
  (or by scoping `Base.CANCEL_TOKEN => nothing` over a whole block). Compute-bound code can opt into cancellation with the
  `Base.@cancel_check` cancellation point.
  A long-running foreign call can be made cancellable with
  `@ccall cancel_handler=(fn, state) ...`: cancelling the governing token runs the
  C-callable `fn(state, severity)` on the thread executing the call, signal-handler-style,
  so it can tell the library to return early (the pending cancellation is then thrown at
  the next cancellation point).
  In interactive sessions, ^C now cancels the current evaluation's cancellation scope
  (instead of throwing an `InterruptException` into whatever code happened to be running),
  and a fresh ^C epoch is re-armed at each prompt; a script that catches a ^C
  cancellation continues under the cancelled scope unless it re-arms one itself
  (`ScopedValues.@with Base.CANCEL_TOKEN => Base.sigint_new_episode!() ...`) ([#60281]).
* In edition 1.15, a function named `..` can be imported without parentheses, as in `import A: ..` or
  `using A: .., x`. Older editions only accept `import A: (..)` ([#29131]).

Language changes
----------------

* On Windows, code loading now requires the names of project, manifest and source files to have
  the same case as the name that is looked up, also when the name does not fit the 8.3 format
  (more than 8 characters before the extension, or more than 3 in it). A file `project.toml` is
  no longer found as `Project.toml`, and a file `mylongpackage.jl` no longer as the entry point of
  `MyLongPackage`. Shorter names were already checked this way, as are all names on macOS.
* `Slices` exposes `dataids` of its parent array to properly identify aliasing in broadcasting ([#49182]).
* Redefining a constant (including a module or a type) with a different value during incremental
  precompilation is an error, as is overwriting a method; the package is then not precompiled. Such
  a redefinition is usually caused by `include`ing a file twice. Explicitly deleting the binding
  with `Base.delete_binding` before defining it again remains permitted ([#65562]).
* The classification of operators that printing uses (`Base.isoperator`, `Base.operator_precedence`
  etc.) comes from JuliaSyntax, and `Base.operator_precedence` returns its precedence levels, which
  are those of before for all operators except `.`, whose precedence is now `18` rather than `17`.
* `==` for tuples throws a `TypeError` if comparing two elements returns neither a `Bool` nor
  `missing`, as it already did for tuples with more than 32 elements and for arrays. Tuples
  with fewer elements used to treat any such result as `true`, so that, for example, two tuples
  of SIMD vectors compared as equal when their elements differed ([#65678]).
* Global variables defined in the LLVM IR of an `llvmcall` must have `internal` or `private`
  linkage, except in code compiled into a system image. Other definitions now throw an error;
  they could previously crash Julia with a duplicate symbol ([#66330]).
* A static parameter can no longer have the name of the global function whose method declares it,
  as in `f(x::f) where f = x`. This used to add the method to `TypeVar` and not to `f` ([#32531]).
* `...` is no longer accepted as the name of a macro, so `@...` is a syntax error, as `macro ...() end`
  already was. A macro that was defined as `macro var"..."() end` can be called as `@var"..."` ([#58892]).
* Closures created in a loop now always see later assignments to a captured variable that is
  declared outside of that loop. They used to keep the value from their own iteration in some loops
  with `break`, `continue`, `try` or `@goto`, and in Julia 1.14 also in simpler ones, such as
  `local x; for i in 1:3; x = i; push!(fs, () -> x); end`. To keep that value, capture a new
  variable instead, with `let x = x` around the closure ([#37690]).

Compiler/Runtime improvements
-----------------------------

* On macOS, Julia now maps package images directly to speed up package loading.
  Julia's backtraces and profiler still work by default. To see package code in
  LLDB, Instruments or macOS crash reports, set `JULIA_PKGIMAGE_DLOPEN=1` before
  starting Julia ([#65219]).
* After a sweep, Julia's default garbage collector now lets any thread reuse the free cells of
  pages that still hold live objects, instead of only the thread that allocated the page. This
  reduces the memory footprint of workloads that allocate many small objects on many threads and
  keep few of them, such as a language server that runs type inference repeatedly ([#63512]).
* `@code_typed` (and IR printing in general) no longer prints the `::Any` annotation on SSA
  values whose call result is unused. Inference deliberately widens the return type of unused
  calls to `Any` to avoid committing a backedge, so the annotation carried no real information
  ([#52772]).
* Julia now starts much faster when loading a system image, even when it is very large, and many
  pages of the image can be shared between processes, reducing memory consumption on machines
  running many instances of Julia ([#64840]).
* Fewer captured variables are boxed: a variable that is always assigned before the closures
  capturing it are created, and never afterwards, is now captured by value also when it is assigned
  in several places, such as in both branches of an `if` ([#15276]). On the other hand, a variable
  that is declared outside of a loop, but assigned and captured in it, is now boxed if a later
  iteration can assign it again. This can make the loop much slower, which `let x = x` around the
  closure avoids.

Command-line option changes
---------------------------

* `--math-mode=ieee` now also applies to the native code of precompiled packages. Sessions with
  this option use package images of their own, so packages are precompiled again when they are
  first loaded with it.
* `--code-coverage=-<paths>` records no coverage for files under the given paths, and
  optimizes their code as if coverage were off, so that instrumenting a test suite does not change
  how its own functions are compiled.
* `--code-coverage=@<paths>` and `--track-allocation=@<paths>` accept a list of paths ([#54698]).
* The experimental `--trim` option has been removed. Existing trim support is still available
  via the new `Compiler.collect_and_infer_code` and `Compiler.write_image!` APIs and via JuliaC.jl
* `--handle-signals=no` starts Julia with one thread by default, and is now an error if more are
  requested. Garbage collection crashed if another thread was running ([#59148]).
* `--math-mode=ieee` now also stops `@simd` loops from reordering and fusing floating-point operations,
  which could make their results depend on the CPU. This makes `sum`, `prod` and `mapreduce` of
  floating-point arrays slower in this mode.

Multi-threading changes
-----------------------

* `--threads=auto`, `--procs=auto`, `JULIA_NUM_THREADS=auto` and the default number of GC threads
  now honour `JULIA_CPU_THREADS`, matching `Sys.EFFECTIVE_CPU_THREADS` ([#64613]).
* With `JULIA_EXCLUSIVE=1`, default-pool threads are pinned to the CPUs of the inherited affinity
  mask, in order, instead of to CPUs `0` to `N-1`. Their number is limited by that mask rather
  than by `Sys.EFFECTIVE_CPU_THREADS` ([#64613]).
* With `JULIA_EXCLUSIVE=1`, a subprocess may now use all the CPUs that Julia was started with, not
  just the CPU of the thread that starts it. Use `setcpuaffinity` to pin a subprocess ([#42338]).
* The floating-point control state (the rounding mode set by `setrounding`, together with the
  exception masks and flush-to-zero bits) is now saved and restored on every task switch, so it
  behaves as task-local state: a new task inherits the state of the task that created it, and a
  task resumes with the state it had when it last yielded, regardless of which thread runs it.
  Type inference, code generation, generated-function generators and finalizers always run under
  the default control state, so for example unmasking floating-point exceptions with
  `feenableexcept` no longer makes compilation fail. The sticky exception status flags are not
  preserved across task switches, nor across any of those runtime entries ([#51277], [#63570]).

Build system changes
--------------------

* `make install` now makes standard library files read-only, like the sources of `Base`
  and the files of installed packages.
* `base/userimg.jl` is no longer supported, and the build now fails if it exists. To build a
  system image with additional code, use PackageCompiler.jl, or run a script on top of an existing
  system image with `julia --sysimage <image> --output-o <file> <script>`.

* Julia no longer builds or ships openlibm, and links against the system libm instead. The
  `USE_SYSTEM_LIBM` and `USE_SYSTEM_OPENLIBM` build options are gone, and `OpenLibm_jll` is no longer
  a standard library. Packages that need it can depend on it as a regular package. Math functions
  that used to resolve to openlibm across the process, including those called with `ccall` or by
  binary dependencies, now come from the system libm, so their results can differ slightly.
  `Base.libm_name` names that library, which is `ucrtbase` on Windows ([#56875]).
* The build system now produces a split image (introduced in [#61649]) by default.  Binary
  distributions of Julia now contain both `lib/julia/sys.{so,dll,dylib}` and its heap image, the
  same name with `.ji` appended, which must be kept in the same directory.  Putting `SPLIT_SYSIMAGE=0` in `Make.user` returns to
  the old behavior ([#64840]).

New library functions
---------------------

* `bitsizeof(x)` returns the declared width in bits of a primitive type, or of the primitive type
  of `x`, excluding the padding that `sizeof` includes. It throws for any other type or value ([#61359]).
* `filterfirst(f, itr)` returns the first element of `itr` for which `f` returns `true` ([#60913]).
* `growat!(a::Vector, i, delta)` grows `a` by `delta` uninitialized elements inserted at index `i` ([#63573]).
* `pkgrevision(m::Module)` returns the git revision a package was added at, as recorded in the manifest, without going through `Pkg.dependencies()` ([#64100]).

New library features
--------------------

* Unary `+` on an `AbstractArray` now applies `+` elementwise, like unary `-`
  does, so `+view(Bool[1, 0], :)` returns an `Int` array rather than the same
  object ([#58295]).
* The new macro `@llvmcall` calls an LLVM intrinsic with the syntax of `@ccall`, like `ccall`
  with the `llvmcall` calling convention. The overload suffix of the intrinsic name may be
  omitted, as in `@llvmcall llvm.sqrt(x::Float64)::Float64`.
* An unquoted `*`, `?` or `[` in a command literal makes a glob, which expands to the matching
  paths when the command is created. Julia calls a `glob` function provided by a package,
  such as Glob.jl, to match the pattern, so globbing works after `using Glob` ([#20401]).
* `unescape_string` accepts a `hex_as_char` keyword argument that decodes a `\x` escape
  sequence as the Unicode code point U+0000 to U+00FF instead of as a raw byte ([#65023]).
* A command literal can copy one of a command's standard streams to another with `N>&M`, as in
  a shell, so that, for example, ``` `cmd >log 2>&1` ``` sends both streams of `cmd` to `log`.
  The redirections of a command are applied in the order they are written ([#20401]).
* `pipeline(cmd; stdout=x, stderr=x)`, with the same object or path string for both, now opens `x`
  once and shares it between both streams, as in ``` `cmd >x 2>&1` ```. Before, the streams
  could overwrite each other's output, and a not-yet-open `PipeEndpoint` received only one of them.
* `Base.enumerate(itr; from=1)` now accepts an optional starting point `from` for the enumeration.
* `IOContext(io, pairs)` accepts a tuple of `:key => value` pairs, and so does the `context` keyword
  argument of `repr(mime, x)`, `Base64.base64encode` and `Base64.stringmime`, as that of `sprint` and
  `repr(x)` already did ([#58461]).

* In a command literal, a redirection to `/dev/null` now means `devnull` on every system,
  including Windows, so that, for example, ``` `cmd 2>/dev/null` ``` is portable.

Standard library changes
------------------------

* Reading from an `IOStream`, such as a file opened with `open`, now throws a `SystemError` when the
  operating system reports an error, instead of treating the error as the end of the file. For
  example, `read(path)` for a directory used to return an empty array on Unix ([#36605]).
* `issubset` (`⊆`), `isdisjoint` and `intersect` now always compare elements with `isequal`, like
  `Set` and the other set functions. Before, they used `==` for some types and lengths of the
  arguments. This changes results that depend on `NaN`, `missing` or the sign of a zero:
  `[NaN] ⊆ [NaN]` is now `true`, and `[0.0] ⊆ [-0.0]` is `false` ([#61893]).
* Reductions with both `dims` and `init`, such as `sum(A; dims=1, init=0)`, now take the element type
  of the result from the reduced values, instead of converting them to the type of `init`. The example
  used to throw an `InexactError` for most arrays of `Float64`. This also means that the sums of an
  `Int32` array with `init=Int32(0)` are now of type `Int`, as they are without `dims`.
* Reading from an `IOStream` that is closed or was not opened for reading now throws an
  `ArgumentError`, like reading from such an `IOBuffer`, instead of returning no data or throwing
  an `EOFError` ([#50584]).

#### Dates

* Adding a period to a range of `Time`s, or subtracting one, now returns a `Vector` instead of a
  range, as broadcasting does. The result was empty if one end of the range passed midnight.

#### InteractiveUtils

#### JuliaSyntaxHighlighting

#### Libdl

#### LinearAlgebra

#### Markdown

* In a list item or block quote, a line that continues a paragraph no longer has to be indented or
  start with `>`, as in CommonMark. A line that follows a list or block quote therefore belongs to
  its last paragraph; leave a blank line between them to begin a new one ([#30198]).

#### Mmap

#### Profile

#### Random

#### REPL

* In shell mode, commands can be joined with `&&`, `||` and `;`, which run them as in a shell,
  so that, for example, `cd build && make` works. In command literals these operators still
  have to be quoted. Shell mode now also requires the characters that command literals reject
  unquoted to be quoted, such as `(`, `)`, `#` and a single `&`.
* Shell mode now runs every command directly, as Julia's command literals do, instead of running
  commands without pipes or redirections through `$SHELL -c` on systems other than Windows. It no
  longer reads the `JULIA_SHELL` environment variable. The new `export NAME=value` and `unset NAME`
  commands in shell mode set and remove environment variables for later commands ([#20401]).
* Pressing `^C` twice at an empty `julia>` prompt now cancels all still-running
  work started by earlier evaluations (e.g. a runaway `@async` task spewing
  output): each REPL evaluation runs under its own cancellation source, linked
  under one session-level source that the repeated press cancels ([#47839]).

#### SharedArrays

#### Sockets

#### Test

#### TOML

#### UUIDs

* `uuid5` now hashes the bytes of `name` as specified by RFC 4122, instead of first processing
  backslash escape sequences in it with `unescape_string`. This changes the result for names
  containing a backslash, which previously could also throw an `ArgumentError`.

External dependencies
---------------------

* On Linux and Windows, the garbage collector now allocates large objects with mimalloc instead of
  the system allocator. Tools that intercept `malloc` no longer see these allocations; build with
  `WITH_MIMALLOC=0` to use the system allocator ([#60568]).

Tooling Improvements
--------------------

Deprecated or removed
---------------------

* The C functions `jl_is_operator`, `jl_is_unary_operator`, `jl_is_unary_and_binary_operator`,
  `jl_is_syntactic_operator` and `jl_operator_precedence` have been removed; use `Base.isoperator`,
  `Base.isunaryoperator`, `Base.isbinaryoperator` and `Base.operator_precedence` instead.

<!--- generated by NEWS-update.jl: -->
