Julia v1.14 Release Notes
=========================

New language features
---------------------

* It is now possible to control which version of the Julia syntax will be used to parse a package by setting the
  `compat.julia` or `julia.edition` key in Project.toml. This feature is similar to the notion of "editions"
  in other language ecosystems and will allow non-breaking evolution of Julia syntax in future versions.
  See the "Editions" page of the manual ([#60018]).
* `ᵅ` (U+U+1D45), `ᵋ` (U+1D4B), `ᶲ` (U+1DB2), `˱` (U+02F1), `˲` (U+02F2), and `ₔ` (U+2094) can now also be used as
  operator suffixes, accessible as `\^alpha`, `\^epsilon`, `\^ltphi`, `\_<`, `\_>`, and `\_schwa` at the REPL
  ([#60285]).
* Latex expansions can now be searched like `\?search<tab>` to show all symbols *containing* rather than starting
    with the search string ([#61464]).
* The `@label` macro can now create labeled blocks that can be exited early with `break name [value]`. Use
  `@label name expr` for named blocks or `@label expr` for anonymous blocks. Anonymous `@label` blocks
  participate in the default break scope: a plain `break` or `break _` exits the innermost breakable scope,
  whether it is a loop or an `@label` block. The `continue` statement also supports labels with
  `continue name` to continue a labeled loop ([#60481]).
* `typegroup` blocks allow defining mutually recursive struct types that reference each other in their
  field types. All types in the group are resolved atomically at the end of the block ([#60569]).
* A macrocall directly inside parens — e.g.  `(@info "msg" x=1)` — may now
  continue its arguments on subsequent lines, so each argument of a long macro
  call can be placed on its own line without switching to the comma separated
  call syntax ([#60181]).
* Primitive types with non-byte-multiple logical widths can now be defined ([#61359]).
* Introduced explicitly wrapping arithmetic operators `+%`, `-%`, `*%` to annotate arithmetic operations
  that are semantically safe to wrap/overflow. Their behavior is currently identical to the default `+`, `-`, `*`
  operators. However, in a future version, there may be opt-in support to detect unannotated wrapping
  in the default operators ([#50790]).

* Support for Unicode 18 ([#63349]). The new subscripts `₝` (U+209D), `₞` (U+209E), `₟` (U+209F),
  and `𝿐` (U+1DFD0) can also be used as operator suffixes, accessible as `\_w`, `\_y`, `\_z`, and `\_pgamma`
  at the REPL ([#63505]).

Language changes
----------------

* The implementation of non-scalar indexed assignment (`A[I...] = X`) now matches its
  documentation, throwing `DimensionMismatch` on incompatible shapes that the previous
  implementation would permit, and allowing non-1-based axes on the right-hand value (`X`)
  that would previously have been forbidden ([#59025]).
* `Type{T} <: S` now holds only if every type `==` to `T` is an instance of `S`, fixing a
  long-standing soundness hole where e.g. `Type{Int} <: DataType` held even though types like
  `Tuple{S} where S<:Int` are `==` (and `isa`) their canonical spelling without being `DataType`s.
  In particular `Type{T}` is no longer a subtype of any single kind: use a union of kinds instead
  (e.g. `Type{Int} <: Union{DataType,UnionAll}` holds). `isa` and dispatch of type *values* are
  unaffected, and a method on `Type{Int}` remains more specific than one on `DataType`
  ([#33136], [#62141]).
* `Base.cconvert(Ptr{T}, v)` for a strided `SubArray` `v` now returns an internal wrapper around
  `cconvert(Ptr{T}, parent(v))` plus a byte offset, instead of returning `v` itself ([#60533]).

* `Core.sizeof` of a `primitive type` now rounds its value bytes up to a multiple of its
  alignment rather than only up to a whole byte, so it always equals `Base.elsize(Array{T})`
  and, up to 64 bits, matches C23's `_BitInt(N)`. For example `primitive type Int24 24 end`
  now has `sizeof` 4 rather than 3. Pointer loads and stores, `read` and `write`, and the layout
  of structs follow the new size: `unsafe_store!` through a `Ptr{Int24}` now writes 4 bytes.
  Such types now report `Base.datatype_haspadding`; the trailing padding is not part of the
  value and does not affect `===` or `objectid` ([#61361]).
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

Compiler/Runtime improvements
-----------------------------

* Syntax lowering is now done by JuliaLowering, a new implementation written in Julia, instead of the
  previous flisp-based implementation. Set the environment variable `JULIA_USE_FLISP_LOWERING=1` to use
  the old implementation ([#63890]).
* Type inference now refines field types through conditional checks and call signatures.
  For example, after `if !isnothing(x.field)`, inference knows `x.field` is not `nothing` within the branch.
  Similarly, after a call like `func(x.field)` where `func(::Int)` is the only matching method, inference
  refines `x.field` to `Int`. This works for immutable struct fields and `const` fields of mutable structs.
  Mutable (non-`const`) fields are not supported due to the lack of per-object memory effect tracking;
  for those, the recommended pattern remains storing the field value in a local variable before the check
  (e.g. `val = x.field; if !isnothing(val) ... end`) ([#41199], [#47574]).
* Stack traces now show full method signatures with argument types for inlined frames, matching the display
  of non-inlined frames ([#53925]).
* Stack traces of errors raised while loading code no longer show the internals of the
  code loading machinery, which are collapsed to the single frame that entered loading.
  Frames for user code that runs during loading are unaffected. Set the
  `JULIA_STACKTRACE_FULL_LOADING` environment variable to `true` to show them ([#52988]).
* Parallel package precompilation now coordinates CPU usage across both the precompile worker processes and
  the LLVM threads each spawns to compile its native image, sharing a single thread budget so idle cores are
  filled during the long tail without oversubscribing the machine when many packages compile at once. The total
  budget can be set with the new `JULIA_PRECOMPILE_THREADS` environment variable ([#61958]).
* Parallel package precompilation no longer attempts packages whose dependencies failed to precompile;
  they are reported as skipped instead, and extensions of a failed package are dropped silently. Pass
  `skip_dependents=false` to `Base.Precompilation.precompilepkgs` to attempt the packages anyway. A new `force`
  keyword recompiles packages whose cache files are already fresh ([#63122]).
* Coverage reports now include code executed by the interpreter, such as top-level statements and method
  bodies run with `--compile=min`. Consequently, LCOV output and `.cov` files may contain source lines that
  were absent in earlier releases ([#62514]).
* Coverage and allocation tracking use separate unordered atomic loads and stores. This avoids the atomic
  read-modify-write overhead reported in [#62424] while keeping concurrent accesses well-defined; execution
  counts may still be inaccurate when the same source line runs on multiple threads ([#62724]).
* `--code-coverage=user` no longer includes inlined Base methods whose module cannot be recovered from debug
  information. This prevents coverage from writing `.cov` files for Base sources into the Julia installation
  ([#62514]).
* Coverage now records only whether each source line ran by default, and reports a count of 1 for executed
  lines in `.cov` files and LCOV tracefiles. Use `--code-coverage-mode=count` to collect execution counts
  instead. The default `hit` mode avoids the load and increment at each instrumentation point ([#62724]).
* Coverage runs can reuse instrumented package images across processes. The counter mode is part of
  the cache identity; `user`, `all`, and `@path` select the same image variants and filter the counters
  reported. Count images can also serve hit requests ([#62724]). `@path` also uses the ordinary image of
  a package when neither it nor its dependencies have source files under the path, so the bundled
  standard library images are not rebuilt with instrumentation ([#63564]).
* `--code-coverage=all` no longer invalidates system-image code at startup. To collect coverage from
  that code, build Julia with `JULIA_COVERAGE_IMAGES=1`, which instruments the system image and bundled
  package images in hit mode. `@path` instruments newly compiled and interpreted code like `user`,
  while also reporting compatible image counters under the selected path ([#62724]).
* Resolved global variable accesses now carry the binding partition they act on through lowered code, instead
  of code generation re-deriving it by scanning a binding's partitions. After optimization, an access that
  previously appeared as a `GlobalRef`, `getglobal` or `setglobal!` may instead appear as a
  `Core.BindingPartition`, as the left-hand side of an assignment to one, or as a call to one of the new
  `Core.getglobal_partition`, `Core.setglobal_partition`, `Core.swapglobal_partition`,
  `Core.modifyglobal_partition`, `Core.replaceglobal_partition`, `Core.setglobalonce_partition`,
  `Core.isdefinedglobal_partition` or `Core.depwarn_binding` builtin function. This does not change the
  meaning of the program, but packages that inspect optimized IR (e.g. from `code_typed`) will encounter
  these new forms. See the "Lowered form" section of the developer documentation for their semantics ([#62452]).
* On macOS, Julia now maps package images directly to speed up package loading.
  Julia's backtraces and profiler still work by default. To see package code in
  LLDB, Instruments or macOS crash reports, set `JULIA_PKGIMAGE_DLOPEN=1` before
  starting Julia ([#65219]).
* After a sweep, Julia's default garbage collector now lets any thread reuse the free cells of
  pages that still hold live objects, instead of only the thread that allocated the page. This
  reduces the memory footprint of workloads that allocate many small objects on many threads and
  keep few of them, such as a language server that runs type inference repeatedly ([#63512]).
* Julia now starts much faster when loading a system image, even when it is very large, and many
  pages of the image can be shared between processes, reducing memory consumption on machines
  running many instances of Julia ([#64840]).

Command-line option changes
---------------------------

* `-P <project>` is now a shorthand for `--project <project>` ([#59867]).
* `--code-coverage=@<path>` and `--track-allocation=@<path>` now restrict tracking to the specified file or
  directory tree. For example, `@/src/Foo` tracks `/src/Foo/x.jl`, but not `/src/Foobar/x.jl`. Specifying the
  filesystem root as `@/` tracks every absolute path. `Base.is_file_tracked` now returns `false` when Julia was
  not started with either `@<path>` option ([#62514]).
* The experimental `--trim` option has been removed. Existing trim support is still available
  via the new `Compiler.collect_and_infer_code` and `Compiler.write_image!` APIs and via JuliaC.jl

Multi-threading changes
-----------------------

* The return type of `fetch(::Task)` is now inferred precisely when inference can determine the code
  the task was created to run (for example `fetch(Threads.@spawn f(x))`), instead of always being
  `Any`. Correspondingly, assigning to the `result` field of a `Task` via property syntax
  (`t.result = v`) now throws an error: the result of a task is determined by the return value of its
  code, and the runtime and the compiler now rely on this correspondence. To pass a value to a
  suspended task, use `schedule(t, val)` or `yieldto(t, val)` ([#59221]).
* New functions `Threads.atomic_fence_heavy` and `Threads.atomic_fence_light` provide support for
  asymmetric atomic fences, speeding up atomic synchronization where one side of the synchronization
  runs significantly less often than the other ([#60311]).
* `Threads.@threads` now supports array comprehensions with syntax like `@threads [f(i) for i in 1:n]`,
  filtered comprehensions like `@threads [f(i) for i in 1:n if condition(i)]`, typed comprehensions
  like `@threads Float64[f(i) for i in 1:n]`, and multi-dimensional comprehensions like
  `@threads [f(i,j) for i in 1:n, j in 1:m]` (preserves dimensions). All scheduling options
  (`:static`, `:dynamic`, `:greedy`) are supported. Results preserve element order for `:static`
  and `:dynamic` scheduling; `:greedy` does not guarantee order. Non-indexable iterators are
  also supported ([#59019]).
* The task scheduler now avoids O(nthreads) wake overhead on every `@spawn`, significantly reducing
  threading overhead particularly on highly oversubscribed machines. Benchmarks show up to 1000x
  reduction in spawn time in such scenarios ([#61826]).
* `Threads.Atomic` now supports the reference form of the `@atomic`, `@atomicswap`, `@atomicreplace`,
  and `@atomiconce` macros (e.g. `@atomic a[]`, `@atomic a[] = v`, `@atomic a[] += 1`), which allows
  the memory ordering to be specified explicitly and makes atomic read-modify-write operations
  syntactically clear ([#62382]).

Build system changes
--------------------

* Builds now install `libjulia-internal.a` (`libjulia-internal-debug.a` for debug builds), a static
  build of the runtime without the JIT, so that tools such as JuliaC.jl can link it with a trimmed
  system image into one executable ([#63618]).

* Stdlib package images for `--check-bounds=yes` are no longer bundled by default, since `Pkg.test`
  no longer forces bounds checking. Nightlies and releases provide these as a separate download.
  Build with `make checkbounds-pkgimages` to create a companion archive, or set
  `JULIA_CHECK_BOUNDS_PKGIMAGES=1` to bundle them ([#60054]).

* `make install` now makes standard library files read-only, like the sources of `Base`
  and the files of installed packages.
* `base/userimg.jl` is no longer supported, and the build now fails if it exists. To build a
  system image with additional code, use PackageCompiler.jl, or run a script on top of an existing
  system image with `julia --sysimage <image> --output-o <file> <script>`.
* The build system now produces a split image (introduced in [#61649]) by default.  Binary
  distributions of Julia now contain both `lib/julia/sys.{so,dll,dylib}` and its heap image, the
  same name with `.ji` appended, which must be kept in the same directory.  Putting `SPLIT_SYSIMAGE=0` in `Make.user` returns to
  the old behavior ([#64840]).

New library functions
---------------------

* `Base.decompose(x::Real)` has been made `public` (but not exported); it is the point
  where rational-valued `Real` subtypes that support hashing hook into the hashing protocol ([#63262]).
* `tap(f)` creates a function that calls `f(x)` for side effects and returns `x` ([#61340]).
* `unsplat(f)` creates a function that bundles its arguments into a tuple and passes them to `f`;
  it is the inverse of `splat` ([#62714]).
* `Base.set_binding_visibility!` sets the declared visibility (`:none`, `:public`, or `:export`) of a name
  in a module, allowing an `export` or `public` declaration to be retracted programmatically ([#62131]).
* `Base.generating_output()` has been made `public` (but not exported) to allow checking whether the current
  process is performing compilation for a pkgimage/sysimage ([#61224]).
* `Base.isfieldatomic(t, s)` has been made `public` (but not exported); it reports whether a field `s` of a
  type `t` is declared `@atomic`.
* `Base.raw_substring` is an unexported, public constructor to build a `SubString` without checking for
  valid string indices.
* `Base.unannotate(::AnnotatedString)` returns the underlying un-annotated string of the input string.
* `Base.include_mapexprs(mod)` is an unexported, public function returning the non-identity
  `mapexpr` functions used by `include(mapexpr, …)` calls while loading the package rooted at
  `mod`, keyed by `(including_module, absolute_path)`. The table is stored inside the package
  image, so it survives precompilation; revision tools (e.g. Revise) use it to re-apply the
  original transform when an `include(mapexpr, …)`-ed file is edited.
* `Sys.matched_sysimage_target()` returns the entry of `Sys.sysimage_target` that was selected for the host CPU when the system image was loaded ([#63762]).
* `bitsizeof(x)` returns the declared width in bits of a primitive type, or of the primitive type
  of `x`, excluding the padding that `sizeof` includes. It throws for any other type or value ([#61359]).

New library features
--------------------

* `IOContext` supports a new boolean `hexunsigned` option that allows for printing unsigned integers in
  decimal instead of hexadecimal ([#60267]).
* `lazy"..."` strings now support a flag `lazy"..."c` that adds `compact` and `limit` flags to the
  `IOContext` for final output-string generation ([#61887]).
* The `StringView` type wraps an `AbstractVector{UInt8}` and interprets it as a UTF-8 encoded string,
  superseding the [StringViews.jl](https://github.com/JuliaStrings/StringViews.jl) package ([#60526]).
* Package precompilation now supports running precompilation in
  a background task and has new interactive keyboard controls:
  `c` to cleanly cancel immediately, `d` to detach, `i` for a profile peek,
  `v` to toggle verbose mode showing elapsed time, CPU%, and memory usage, and `?` for help ([#60943]).
* Instances of an `Enum` can now be given their own docstrings within the `@enum` definition ([#61955]).
* New methods `readdir(path, DirEntry)` and `readdir(::DirEntry, DirEntry)` return directory contents
  along with the type of the entries in a vector of new `DirEntry` objects to provide more efficient `isfile`
  etc. checks. `readdir(::DirEntry)` accepts a `DirEntry` as input and, like `readdir(::AbstractString)`,
  returns a `Vector{String}` of names. `DirEntry` is exported from `Base` ([#55358]).
* New public but unexported functions `Base.Filesystem.trylockfile` and `Base.Filesystem.unlockfile`
  take and release an advisory lock on an open file without waiting ([#63613]).
* New public but unexported function `Base.unsetindex!` unsets the reference from an array
  or a `MemoryRef` to its value, making it as if it was uninitialized.
* Calls to `wait` on one-shot `Timer`s that have already triggered no longer throw `EOFError`. Previously
  only the first `wait` returned and subsequent `wait` calls would throw ([#62539])
* When the display height is too small to show any array entries, the `text/plain` array display
  (used e.g. by the REPL and when logging values with `@info` etc.) now shows as many entries as
  fit on a single line, truncated to the display width, instead of showing no data at all ([#62543]).
* The element type of broadcast expressions now uses regular inference machinery rather than an idiosyncratic
  heuristic. This can help fused or empty broadcasts infer to more precise element types ([#62564]).
* New public but unexported macro `Base.@cpu_supports arch name...`, an analog of GCC/Clang's
  `__builtin_cpu_supports`, tests whether code generation for the current target enables the named
  LLVM target features or CPU model. It is folded to a constant at compile time, separately for each
  multiversioning clone, so the untaken branch of an `if` on it is removed ([#61793]).
* New function `eachentry(dir)` returns a stateful, single-pass iterator yielding filename `String`s
  without first materializing the full listing. `eachentry(dir, DirEntry)` yields `DirEntry` objects
  instead. Useful for very large directories or when iteration may be short-circuited. A do-block form
  `eachentry(f, dir[, DirEntry])` ensures deterministic resource cleanup ([#62164]).
* New public but unexported type `Base.SignalCondition` lets a program wait for, or run a callback on,
  signals such as `SIGTERM` and `SIGHUP`. With `intercept=true` it replaces the signal's usual effect
  while it is open ([#63344]).
* The signal number constants `Base.SIGHUP`, `Base.SIGTERM` etc. are now public and documented, and
  `SIGUSR2`, `SIGALRM`, `SIGCHLD`, `SIGCONT` and `SIGWINCH` were added. `Base.sigrtmin()` and
  `Base.sigrtmax()` give the range of real-time signals where the platform has them ([#63344]).
* `kill(pid::Integer, signum)` sends a signal to any process by its ID, not only to a `Process`
  started by Julia ([#63344]).
* `Base.signal_name(signum)` returns a signal's name, such as `"SIGTERM"` ([#63344]).

Standard library changes
------------------------

* `codepoint(c)` now succeeds for overlong encodings.  `Base.ismalformed`, `Base.isoverlong`, and
  `Base.show_invalid` are now `public` and documented (but not exported) ([#55152]).
* `isspace` now returns `true` for U+2028 (LINE SEPARATOR) and U+2029 (PARAGRAPH SEPARATOR),
  so that it matches the Unicode `White_Space` property. This affects functions that default to
  `isspace`, such as `split`, `strip` and `parse`, as well as word splitting in command literals.
* `parse` and `tryparse` for `Float64`, `Float32` and `Float16` are now written in Julia
  instead of calling the C library: they are faster and give the same results on every
  platform. `Float16` is now rounded directly instead of through `Float32`, so input out of
  its range fails as it does for the other types: `tryparse(Float16, "70000")` returns
  `nothing` instead of `Inf16`.
* The `Precompiling` messages printed while loading name packages without their uuid when the
  name is unambiguous in the environment, name extensions by their parent package, and say which
  dependency is already loaded at a different version when that is why a cache was not reused ([#63185]).
  That log message is now at debug level, with the full list of reasons a cache was not reused, and the
  precompilation output itself explains the reasons a user can act on: a dependency loaded at a different
  version than in the manifest, with how to get the manifest version instead, a package from an environment
  later in the load path whose dependencies have other versions in the active environment, and compilation
  options that differ from the existing caches'.
* Precompile cache file names now also include the `environment_id` that Pkg records in the manifest
  (the project uuid, or a generated one), so containers sharing a depot with different projects mounted
  at the same path keep their caches from overwriting each other. Loading is unaffected, as it checks
  file contents rather than names ([#63268]).
* `libpicosat_jll` is a new standard library that bundles the [PicoSAT](https://github.com/JuliaLang/PicoSAT)
  SAT solver for the package manager's dependency resolver. It is not part of Julia's public interface
  and may stop being bundled in a future release ([#59119]).

#### JuliaSyntaxHighlighting

#### Libdl

* `Libdl.LazyLibrary` is not compatible with `--trim`.
* A new abstract type `Libdl.LazyLibraryCallback` has been added to provide
  an automatic compilation hint for LazyLibrary on-load callbacks under trim.

#### LinearAlgebra

#### Markdown

* Support "raw" or "inline" HTML inside Markdown data ([#60629], [#60632], [#60732]).
* Support autolinks for email addresses ([#60570]).
* Many improvements and bugfixes for rendering Markdown lists in a terminal ([#55456], [#60519]).
* Strikethrough text via `~strike~` or `~~through~~` is now supported by the Markdown parser ([#60537]).
* Many, many bug fixes and minor tweaks; overall behavior is now much closer to CommonMark ([#59977], [#60502]).
* Table columns whose delimiter cell has no `:` (such as `---`) are now left-aligned, as on
  GitHub, instead of right-aligned.

### Mmap

* Refactored for consistent behavior between Windows, Linux, and macOS; also made more robust and avoids surfacing
  system errors in favor of Julia exceptions, addressing several longstanding issues ([#60955]).
* `Mmap.Anonymous` deprecated in favor of new `Mmap.SharedMemory`, which acts like an IO object abstracting over
  a named or anonymous shared memory segment supporting the `open`/`close` convention ([#60955]).

#### Package Manager

##### Resolver

* Pkg now resolves package versions with an exact SAT-based resolver from
  [Resolver.jl](https://github.com/JuliaLang/Resolver.jl). It finds the same solutions as the previous resolver
  where one exists and is typically faster. When the requirements cannot be satisfied it reports each conflict
  with the chain of compat entries behind it, the project file and line to edit in a workspace, and verified
  changes that would fix it. The previous resolver can be selected with `JULIA_PKG_RESOLVER=maxsum`
  ([Pkg.jl#4738](https://github.com/JuliaLang/Pkg.jl/pull/4738), [Pkg.jl#4820](https://github.com/JuliaLang/Pkg.jl/pull/4820)).
* New `[compat-overrides]` project section. An entry replaces every compat constraint on a package, including
  those of the packages that depend on it, e.g. to try a new version that a dependency does not allow yet.
  Only the overrides of the active project (and its workspace) apply ([Pkg.jl#4841](https://github.com/JuliaLang/Pkg.jl/pull/4841)).
* `[compat]` entries for `[extras]` packages are now honored by `Pkg.update` and `Pkg.instantiate`; previously
  they were ignored there and made `Pkg.resolve` error ([Pkg.jl#4840](https://github.com/JuliaLang/Pkg.jl/pull/4840)).

##### Working with environments

* `Pkg.add`, `Pkg.update` and `Pkg.resolve` accept `lazy=true` (`--lazy` in the REPL) to update the project and
  manifest without installing anything new. Run `Pkg.instantiate()` to finish installing ([Pkg.jl#4834](https://github.com/JuliaLang/Pkg.jl/pull/4834)).
* `pkg> add --from env` and `Pkg.add(from=env)` add the direct dependencies of other environments, given as a
  shared environment name (`@v1.13`), a project file or a directory. This makes it easy to populate the default
  environment of a new Julia version from the previous one ([Pkg.jl#4777](https://github.com/JuliaLang/Pkg.jl/pull/4777)).
* `Pkg.instantiate` accepts `update_on_mismatch=true` (`-u`/`--update_on_mismatch` in the REPL) to fall back to
  `Pkg.update()` when the manifest does not match the project or was resolved by a different Julia minor
  version, instead of warning or erroring ([Pkg.jl#4678](https://github.com/JuliaLang/Pkg.jl/pull/4678)).
* `Pkg.why` now prints a tree rather than every path through the dependency graph, which could run to
  thousands of lines. The new `forward` keyword (`--forward`/`-f`) prints the paths top-down from the direct
  dependencies instead ([Pkg.jl#4839](https://github.com/JuliaLang/Pkg.jl/pull/4839)).
* `Pkg.activate` warns when packages already loaded in the session differ in version or path from what the
  newly activated environment specifies ([Pkg.jl#4679](https://github.com/JuliaLang/Pkg.jl/pull/4679)).
* In workspaces, `pkg> test` tab-completes the other workspace projects, `--workspace` completions cover the
  dependencies of every workspace project, and `Pkg.precompile` accepts the name of any of them ([Pkg.jl#4811](https://github.com/JuliaLang/Pkg.jl/pull/4811)).

##### Project and manifest files

* Comments in `Project.toml` are now preserved when Pkg writes the file ([Pkg.jl#4746](https://github.com/JuliaLang/Pkg.jl/pull/4746)).
* Manifests now record an `environment_id` (the project `uuid`, or a generated UUID kept from then on) and,
  when the project has a `name`, an `environment_name`. Julia mixes the id into precompile cache file names
  ([#63268]). Writing them bumps the manifest format to `"2.2"` ([Pkg.jl#4824](https://github.com/JuliaLang/Pkg.jl/pull/4824)).
* A project's `julia.edition` is recorded in the manifest ([Pkg.jl#4520](https://github.com/JuliaLang/Pkg.jl/pull/4520)).

##### Precompilation

* Interactive precompilation supports keyboard controls: `d`/`q`/`]` to detach and let it continue in the
  background, `c` to cancel, `i` for a profile peek, `v` to toggle verbose output and `?`/`h` for help.
  `pkg> precompile --monitor` reattaches, `--stop` stops gracefully and `--cancel` cancels ([Pkg.jl#4602](https://github.com/JuliaLang/Pkg.jl/pull/4602)).
* `pkg> precompile` gained `--noskip`, to attempt packages whose dependencies failed to precompile, and
  `--force`, to recompile packages whose caches are already fresh ([Pkg.jl#4774](https://github.com/JuliaLang/Pkg.jl/pull/4774)).

##### Artifact handling

* Artifact selection hooks (`.pkg/select_artifacts.jl`) can load the dependencies in their package's `[deps]`.
  Pkg runs them against the resolved manifest after installing dependency artifacts, and caches their results
  for the session ([Pkg.jl#4747](https://github.com/JuliaLang/Pkg.jl/pull/4747), [Pkg.jl#3167](https://github.com/JuliaLang/Pkg.jl/pull/3167)).
* During installation Pkg reports when a package has an `Artifacts.toml` but no artifacts match the current
  platform ([Pkg.jl#4646](https://github.com/JuliaLang/Pkg.jl/pull/4646)).

##### Performance and fixes

* Compressed registries are cached uncompressed on disk and memory-mapped, so the first Pkg operation of a
  session is much faster (e.g. `Pkg.status()` from ~125 ms to ~19 ms). `JULIA_PKG_REGISTRY_CACHE=false`
  disables the cache ([Pkg.jl#4797](https://github.com/JuliaLang/Pkg.jl/pull/4797)).
* `Pkg.test` and `Pkg.build` of an installed (not developed) package no longer fail when it points at sibling
  packages of its repository by path, as monorepo subpackages do; those dependencies resolve from the
  registry instead ([Pkg.jl#4861](https://github.com/JuliaLang/Pkg.jl/pull/4861)).

See the [Pkg changelog](https://github.com/JuliaLang/Pkg.jl/blob/master/CHANGELOG.md) for more.

#### Profile

#### Random

#### REPL

* Tab completion now supports `\escape` for `⎋` and `\xmark` for `✗`.
* The Julia REPL now emits OSC 133 semantic prompt markers for terminal integration.
* A `using`/`import` statement that loads several packages, such as `using A, B, C`, now precompiles
  all of them (and the extensions they make loadable) in a single parallel session, rather than one
  session per package ([#63185]).
* When listing completions for a module-qualified name such as `Base.Iterators.<TAB><TAB>`, public
  names are now shown first, followed by non-public names under an `Internal:` header ([#22969], [#63601]).

#### Sockets

* `getsockname` now also accepts a `UDPSocket`, returning the address and port it is bound to ([#63091]).

#### SharedArrays

* Naming of the internal shared memory segment has changed to reduce chance of collisions ([#60955]).
* `unshare!(::SharedArray)` eagerly releases the shared-memory mappings on workers while leaving the
  array available on the host process ([#60955]).
* `close(::SharedArray)` eagerly releases the shared-memory mappings referenced through the
  array on all processes, e.g. so the file backing a file-backed `SharedArray` can be deleted
  immediately ([#62488]).

#### Test

* `@test`, `@test_throws`, and `@test_broken` now support a `context` keyword argument that provides
  additional information displayed on test failure. This is useful for debugging which specific case failed
  in parameterized tests ([#60501]).
* `@test_throws`, `@test_warn`, `@test_nowarn`, `@test_logs`, and `@test_deprecated` now support
  `broken` and `skip` keyword arguments for consistency with `@test` ([#60543]).
* New functions `detect_closure_boxes` and `detect_closure_boxes_all` find methods that allocate `Core.Box`
  in their lowered code, which can indicate performance issues from captured variables in closures ([#60478]).

* `detect_unbound_args` now uses a conservative rule derived from how subtyping assigns values
  to static parameters, instead of older heuristics. It detects previously missed
  possibly-unbound parameters (such as `f(::Type{<:T}) where {T}`, which leaves `T`
  unbound when called with `Union{}`, or `f(::Vector{<:T}) where {T}` with a
  `Vector{Union{}}` argument), and no longer reports methods whose problematic calls are
  all shadowed by more specific methods (such as a `f(::Type{Union{}})` fallback), or
  whose lowered bodies never read the possibly-unbound parameters. Parameters left
  unbound only by calls with `Union{}` type parameters are reported only with the new
  `ambiguous_bottom=true` keyword argument, as for `detect_ambiguities` ([#62405]).

#### Dates

* `unix2datetime` now accepts a keyword argument `localtime=true` to use the host system's local time zone instead of UTC ([#50296]).
* New public (unexported) `Dates.Timestamp{P}` type: a point in time stored as an `Int64` count of `P` (`Second`, `Millisecond`,
  `Microsecond`, or `Nanosecond`) since the Unix epoch. `Timestamp(...)` creates a
  `Timestamp{Nanosecond}`, which covers the years 1677 through 2262. The helpers
  `Dates.unix2timestamp`, `Dates.timestamp2unix`, and `Dates.ISOTimestampFormat` are also public
  but not exported ([#62994]).
* Equal `Date`, `DateTime`, and `Timestamp` values now have equal hashes, as `==` requires ([#62994]).
* New `n` format code for fractional seconds with up to nanosecond precision. A format that used `n`
  as a literal character must now escape it with a backslash. The default `Time` format,
  `ISOTimeFormat`, now uses `n`, so `Time` values with sub-millisecond parts round-trip through
  `string`. The `ns` argument of `Time` now accepts a full fraction of a second, `0` through
  `999999999` ([#62994]).

#### InteractiveUtils

* `less`/`@less` and `edit`/`@edit` are now supported for documented variables ([#53539]).
* A new `@methods` macro lists all methods applicable to a call expression, using the types of
  the given arguments, e.g. `@methods isvalid('a', 1)` or `@methods isvalid(::AbstractChar, ::Integer)` ([#62311]).

#### Dates

#### TOML

* The parsing functions (`TOML.parsefile`, `TOML.parse`, and their `try` variants) can now capture
  the comments of a document into a `TOML.Comments` object via the new `comments` keyword argument,
  and `TOML.print` can write them back out via its new `comments` keyword argument. This allows
  modifying a TOML file without losing its comments ([#62672]).

#### UUIDs

* `uuid5` now hashes the bytes of `name` as specified by RFC 4122, instead of first processing
  backslash escape sequences in it with `unescape_string`. This changes the result for names
  containing a backslash, which previously could also throw an `ArgumentError`.

External dependencies
---------------------

Tooling Improvements
--------------------

Deprecated or removed
---------------------

* Storing into a `Threads.Atomic` with the plain `a[] = v` form (i.e. `setindex!`) is deprecated in
  favor of `@atomic a[] = v`. The plain form makes read-modify-write expressions such as `a[] += 1`
  look atomic even though they expand to a separate, non-atomic load and store; use `@atomic a[] += 1`
  or `Threads.atomic_add!` for an atomic update. Reading with `a[]` is unchanged ([#62382]).

<!--- generated by NEWS-update.jl: -->
