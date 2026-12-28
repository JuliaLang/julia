# Working with LLVM

This is not a replacement for the LLVM documentation, but a collection of tips for working on
LLVM for Julia.

## Overview of Julia to LLVM Interface

Julia dynamically links against LLVM by default. Build with `USE_LLVM_SHLIB=0` to link statically.

The code for lowering Julia AST to LLVM IR or interpreting it directly is in directory `src/`.

| File                             | Description                                                        |
|:-------------------------------- |:------------------------------------------------------------------ |
| `aotcompile.cpp`                 | Compiler C-interface entry and object file emission                |
| `builtins.c`                     | Builtin functions                                                  |
| `ccall.cpp`                      | Lowering [`ccall`](@ref)                                           |
| `cgutils.cpp`                    | Lowering utilities, notably for array and tuple accesses           |
| `codegen.cpp`                    | Top-level of code generation, pass list, lowering builtins         |
| `debuginfo.cpp`                  | Tracks debug information for JIT code                              |
| `disasm.cpp`                     | Handles native object file and JIT code disassembly                |
| `gf.c`                           | Generic functions                                                  |
| `intrinsics.cpp`                 | Lowering intrinsics                                                |
| `jitlayers.cpp`                  | JIT-specific code, ORC compilation layers/utilities                |
| `llvm-alloc-helpers.cpp`         | Julia-specific escape analysis                                     |
| `llvm-alloc-opt.cpp`             | Custom LLVM pass to demote heap allocations to the stack           |
| `llvm-cpufeatures.cpp`           | Custom LLVM pass to lower CPU-based functions (e.g. haveFMA)       |
| `llvm-demote-float16.cpp`        | Custom LLVM pass to lower 16b float ops to 32b float ops           |
| `llvm-final-gc-lowering.cpp`     | Custom LLVM pass to lower GC calls to their final form             |
| `llvm-gc-invariant-verifier.cpp` | Custom LLVM pass to verify Julia GC invariants                     |
| `llvm-julia-licm.cpp`            | Custom LLVM pass to hoist/sink Julia-specific intrinsics           |
| `llvm-late-gc-lowering.cpp`      | Custom LLVM pass to root GC-tracked values                         |
| `llvm-multiversioning.cpp`       | Custom LLVM pass to generate sysimg code on multiple architectures |
| `llvm-propagate-addrspaces.cpp`  | Custom LLVM pass to canonicalize addrspaces                        |
| `llvm-ptls.cpp`                  | Custom LLVM pass to lower TLS operations                           |
| `llvm-remove-addrspaces.cpp`     | Custom LLVM pass to remove Julia addrspaces                        |
| `llvm-remove-ni.cpp`             | Custom LLVM pass to remove Julia non-integral addrspaces           |
| `llvm-simdloop.cpp`              | Custom LLVM pass for [`@simd`](@ref)                               |
| `pipeline.cpp`                   | New pass manager pipeline, pass pipeline parsing                   |
| `sys.c`                          | I/O and operating system utility functions                         |

Some of the `.cpp` files form a group that compile to a single object.

The difference between an intrinsic and a builtin is that a builtin is a first class function
that can be used like any other Julia function. An intrinsic can operate only on unboxed data,
and therefore its arguments must be statically typed.

### [Alias Analysis](@id LLVM-Alias-Analysis)

Julia emits two orthogonal kinds of alias metadata: LLVM's
[Type Based Alias Analysis](https://llvm.org/docs/LangRef.html#tbaa-metadata) describes the
layout/type of the data at a location (see `jl_tbaacache_t` in `src/codegen.cpp` for the
inclusion relationships), while `!alias.scope`/`!noalias` metadata describes the disjoint
memory regions (GC frame, stack, heap data, constant, coverage counters; see
`jl_noaliascache_t`). Codegen tracks both together in `jl_aliasinfo_t`, with some standard
pairings precomputed in `jl_aliascache_t`.

The `-O` option enables LLVM's [Basic Alias Analysis](https://llvm.org/docs/AliasAnalysis.html#the-basic-aa-pass).

## Building Julia with a different version of LLVM

The default version of LLVM is specified in `deps/llvm.version`. You can override it by creating
a file called `Make.user` in the top-level directory and adding a line to it such as:

```
LLVM_VER = 13.0.0
```

Besides the LLVM release numerals, you can also use `DEPS_GIT = llvm` in combination with
`USE_BINARYBUILDER_LLVM = 0` to build against the latest development version of LLVM.

When changing the LLVM major version, the cpufeatures generated headers must also be
regenerated to pick up new CPUs and features. See [Upgrading LLVM](@ref) in the
system image documentation for the procedure.

You can also specify to build a debug version of LLVM, by setting either `LLVM_DEBUG = 1` or
`LLVM_DEBUG = Release` in your `Make.user` file. The former will be a fully unoptimized build
of LLVM and the latter will produce an optimized build of LLVM. Depending on your needs the
latter will suffice and it is quite a bit faster. If you use `LLVM_DEBUG = Release` you will also
want to set `LLVM_ASSERTIONS = 1` to enable diagnostics for different passes. Only `LLVM_DEBUG = 1`
implies that option by default.

## Passing options to LLVM

You can pass options to LLVM via the environment variable [`JULIA_LLVM_ARGS`](@ref JULIA_LLVM_ARGS).
Here are example settings using `bash` syntax:

  * `export JULIA_LLVM_ARGS=-print-after-all` dumps IR after each pass.
  * `export JULIA_LLVM_ARGS=-debug-only=loop-vectorize` dumps LLVM `DEBUG(...)` diagnostics for
    loop vectorizer. If you get warnings about "Unknown command line argument", rebuild LLVM with
    `LLVM_ASSERTIONS = 1`.
  * `export JULIA_LLVM_ARGS=-help` shows a list of available options. `export JULIA_LLVM_ARGS=-help-hidden` shows even more.
  * `export JULIA_LLVM_ARGS="-fatal-warnings -print-options"` is an example how to use multiple options.

### Useful `JULIA_LLVM_ARGS` parameters
  * `-print-after=PASS`: prints the IR after any execution of `PASS`, useful for checking changes done by a pass.
  * `-print-before=PASS`: prints the IR before any execution of `PASS`, useful for checking the input to a pass.
  * `-print-changed`: prints the IR whenever a pass changes the IR, useful for narrowing down which passes are causing problems.
  * `-print-(before|after)=MARKER-PASS`: the Julia pipeline ships with a number of marker passes in the pipeline, which can be used to identify where problems or optimizations are occurring. A marker pass is defined as a pass which appears once in the pipeline and performs no transformations on the IR, and is only useful for targeting print-before/print-after. Currently, the following marker passes exist in the pipeline:
    * BeforeOptimization
    * BeforeEarlySimplification
    * AfterEarlySimplification
    * BeforeEarlyOptimization
    * AfterEarlyOptimization
    * BeforeLoopOptimization
    * BeforeLICM
    * AfterLICM
    * BeforeLoopSimplification
    * AfterLoopSimplification
    * AfterLoopOptimization
    * BeforeScalarOptimization
    * AfterScalarOptimization
    * BeforeVectorization
    * AfterVectorization
    * BeforeIntrinsicLowering
    * AfterIntrinsicLowering
    * BeforeCleanup
    * AfterCleanup
    * AfterOptimization
  * `-time-passes`: prints the time spent in each pass, useful for identifying which passes are taking a long time.
  * `-print-module-scope`: used in conjunction with `-print-(before|after)`, gets the entire module rather than the IR unit received by the pass
  * `-debug`: prints out a lot of debugging information throughout LLVM
  * `-debug-only=NAME`, prints out debugging statements from files with `DEBUG_TYPE` defined to `NAME`, useful for getting additional context about a problem

## Debugging LLVM transformations in isolation

On occasion, it can be useful to debug LLVM's transformations in isolation from
the rest of the Julia system, e.g. because reproducing the issue inside `julia`
would take too long, or because one wants to take advantage of LLVM's tooling
(e.g. bugpoint).

To start with, you can install the developer tools to work with LLVM via:
```
make -C deps install-llvm-tools
```

To get unoptimized IR for the entire system image, pass the
`--output-unopt-bc unopt.bc` option to the system image build process, which will
output the unoptimized IR to an `unopt.bc` file. This file can then be passed to
LLVM tools as usual. `libjulia` can function as an LLVM pass plugin and can be
loaded into LLVM tools, to make julia-specific passes available in this
environment. In addition, it exposes the `-julia` meta-pass, which runs the
entire Julia pass-pipeline over the IR. As an example, to generate a system
image with the old pass manager, one could do:
```

llc -o sys.o opt.bc
cc -shared -o sys.so sys.o
```
To generate a system image with the new pass manager, one could do:
```
./usr/tools/opt -load-pass-plugin=libjulia-codegen.so --passes='julia' -o opt.bc unopt.bc
./usr/tools/llc -o sys.o opt.bc
./usr/tools/cc -shared -o sys.so sys.o
```
This system image can then be loaded by `julia` as usual.

It is also possible to dump an LLVM IR module for just one Julia function,
using:
```julia
fun, T = +, Tuple{Int,Int} # Substitute your function of interest here
optimize = false
open("plus.ll", "w") do file
    code_llvm(file, fun, T; raw=true, dump_module=true, optimize)
end
```
These files can be processed the same way as the unoptimized sysimg IR shown
above, or if you want to see the LLVM IR yourself and get extra verification run, you can use
```
./usr/tools/opt -load-pass-plugin=libjulia-codegen.so --passes='julia' -S -verify-each plus.ll
```
(note on MacOS this would be `libjulia-codegen.dylib` and on Windows `libjulia-codegen.dll`)

## Running the LLVM test suite

To run the llvm tests locally, you need to first install the tools, build julia, then you
can run the tests:
```
make -C deps install-llvm-tools
make -j julia-src-release
make -C test/llvmpasses
```

If you want to run the individual test files directly, via the commands at the top of each
test file, the first step here will have installed the tools into `./usr/tools/opt`. Then
you'll want to manually replace `%s` with the name of the test file.

## Improving LLVM optimizations for Julia

Improving LLVM code generation usually involves either changing Julia lowering to be more friendly
to LLVM's passes, or improving a pass.

If you are planning to improve a pass, be sure to read the [LLVM developer policy](https://llvm.org/docs/DeveloperPolicy.html).
The best strategy is to create a code example in a form where you can use LLVM's `opt` tool to
study it and the pass of interest in isolation.

1. Create an example Julia code of interest.
2. Use `JULIA_LLVM_ARGS=-print-after-all` to dump the IR.
3. Pick out the IR at the point just before the pass of interest runs.
4. Strip the debug metadata and fix up the TBAA metadata by hand.

The last step is labor intensive. Suggestions on a better way would be appreciated.

## The jlcall calling convention

Julia has a generic calling convention for unoptimized code, which looks somewhat
as follows:
```c
jl_value_t *any_unoptimized_call(jl_value_t *, jl_value_t **, int);
```
where the first argument is the boxed function object, the second argument is
an on-stack array of arguments and the third is the number of arguments. Now,
we could perform a straightforward lowering and emit an alloca for the argument
array. However, this would betray the SSA nature of the uses at the call site,
making optimizations (including GC root placement), significantly harder.
Instead, we emit it as follows:
```llvm
call %jl_value_t *@julia.call(jl_value_t *(*)(...) @any_unoptimized_call, %jl_value_t *%arg1, %jl_value_t *%arg2)
```
This allows us to retain the SSA-ness of the
uses throughout the optimizer. GC root placement will later lower this call to
the original C ABI.

## GC root placement

GC root placement is done by an LLVM pass late in the pass pipeline. Doing GC root
placement this late enables LLVM to make more aggressive optimizations around
code that requires GC roots, as well as allowing us to reduce the number of
required GC roots and GC root store operations (since LLVM doesn't understand
our GC, it wouldn't otherwise know what it is and is not allowed to do with
values stored to the GC frame, so it'll conservatively do very little). As an
example, consider an error path
```julia
if some_condition()
    #= Use some variables maybe =#
    error("An error occurred")
end
```
During constant folding, LLVM may discover that the condition is always false,
and can remove the basic block. However, if GC root lowering is done early,
the GC root slots used in the deleted block, as well as any values kept alive
in those slots only because they were used in the error path, would be kept
alive by LLVM. By doing GC root lowering late, we give LLVM the license to do
any of its usual optimizations (constant folding, dead code elimination, etc.),
without having to worry (too much) about which values may or may not be GC
tracked.

However, in order to be able to do late GC root placement, we need to be able to
identify a) which pointers are GC tracked and b) all uses of such pointers. The
goal of the GC placement pass is thus simple:

Minimize the number of needed GC roots/stores to them subject to the constraint
that at every safepoint, any live GC-tracked pointer (i.e. for which there is
a path after this point that contains a use of this pointer) is in some GC slot.

### Representation

The primary difficulty is thus choosing an IR representation that allows us to
identify GC-tracked pointers and their uses, even after the program has been
run through the optimizer. Our design makes use of three LLVM features to achieve
this:
- Custom address spaces
- Operand Bundles
- Non-integral pointers

Custom address spaces allow us to tag every point with an integer that needs
to be preserved through optimizations. The compiler may not insert casts between
address spaces that did not exist in the original program and it must never
change the address space of a pointer on a load/store/etc operation. This allows
us to annotate which pointers are GC-tracked in an optimizer-resistant way. Note
that metadata would not be able to achieve the same purpose. Metadata is supposed
to always be discardable without altering the semantics of the program. However,
failing to identify a GC-tracked pointer alters the resulting program behavior
dramatically - it'll probably crash or return wrong results. We currently use
four different address spaces (their numbers are defined in `src/llvm-codegen-shared.h`):

- GC Tracked Pointers (currently 10): These are pointers to boxed values that may be put
  into a GC frame. It is loosely equivalent to a `jl_value_t*` pointer on the C
  side. N.B. It is illegal to ever have a pointer in this address space that may
  not be stored to a GC slot.
- Derived Pointers (currently 11): These are pointers that are derived from some GC
  tracked pointer. Uses of these pointers generate uses of the original pointer.
  However, they need not themselves be known to the GC. The GC root placement
  pass MUST always find the GC tracked pointer from which this pointer is
  derived and use that as the pointer to root.
- Callee Rooted Pointers (currently 12): This is a utility address space to express the
  notion of a callee rooted value. All values of this address space MUST be
  storable to a GC root (though it is possible to relax this condition in the
  future), but unlike the other pointers need not be rooted if passed to a
  call (they do still need to be rooted if they are live across another safepoint
  between the definition and the call).
- Loaded Pointers (currently 13): These are pointers to data that belongs to a GC
  tracked object, but that may be a separate allocation, such as the elements of a
  `Memory`. The data is not a GC tracked object by itself. These pointers are created
  by the `julia.gc_loaded` intrinsic described below, which names the object. Uses of
  these pointers generate uses of that object.

### Invariants

The GC root placement pass makes use of several invariants, which need
to be observed by the frontend and are preserved by the optimizer.

First, only the following address space casts are allowed:
- 0->{Tracked,Derived,CalleeRooted,Loaded}: It is allowable to decay an untracked pointer to any of the
  others. However, do note that the optimizer has broad license to not root
  such a value. It is never safe to have a value in address space 0 in any part
  of the program if it is (or is derived from) a value that requires a GC root.
  A pointer that has to become a GC root is converted with the
  `julia.pointer_to_objref` intrinsic described below instead.
- Tracked->Derived: This is the standard decay route for interior values. The placement
  pass will look for these to identify the base pointer for any use.
- Tracked->CalleeRooted: Addrspace CalleeRooted serves merely as a hint that a GC root is not
  required. However, do note that the Derived->CalleeRooted decay is prohibited, since
  pointers should generally be storable to a GC slot, even in this address space.
- 0->Loaded: This is only allowed for data that needs no root, for example because it is on
  the stack. For all other data use `julia.gc_loaded`. There are no casts from Loaded to
  another address space.

Now let us consider what constitutes a use:
- Loads whose loaded values are in one of the address spaces
- Stores of a value in one of the address spaces to a location
- Stores to a pointer in one of the address spaces
- Calls for which a value in one of the address spaces is an operand
- Calls in jlcall ABI, for which the argument array contains a value
- Return instructions.

We explicitly allow load/stores and simple calls in address spaces Tracked/Derived. Elements of jlcall
argument arrays must always be in address space Tracked (it is required by the ABI that
they are valid `jl_value_t*` pointers). The same is true for return instructions
(though note that struct return arguments are allowed to have any of the address
spaces). The only allowable use of an address space CalleeRooted pointer is to pass it to
a call (which must have an appropriately typed operand).

Further, we disallow `getelementptr` in addrspace Tracked. This is because unless
the operation is a noop, the resulting pointer will not be validly storable
to a GC slot and may thus not be in this address space. If such a pointer
is required, it should be decayed to addrspace Derived first.

Lastly, we disallow `inttoptr`/`ptrtoint`/`ptrtoaddr` instructions in these address spaces.
Having these instructions would mean that some `i64` values are really GC tracked.
This is problematic, because it breaks that stated requirement that we're able
to identify GC-relevant pointers. This invariant is accomplished using the LLVM
"non-integral pointers" feature, which is new in LLVM 5.0. It prohibits the
optimizer from making optimizations that would introduce these operations. Note
we can still insert static constants at JIT time by using `inttoptr` in address
space 0 and then decaying to the appropriate address space afterwards.

### Supporting [`ccall`](@ref)

One important aspect missing from the discussion so far is the handling of
[`ccall`](@ref). [`ccall`](@ref) has the peculiar feature that the location and
scope of a use do not coincide. As an example consider:
```julia
A = randn(1024)
ccall(:foo, Cvoid, (Ptr{Float64},), A)
```
In lowering, the compiler will insert a conversion from the array to the
pointer which drops the reference to the array value. However, we of course
need to make sure that the array does stay alive while we're doing the
[`ccall`](@ref). To understand how this is done, lets look at a hypothetical
approximate possible lowering of the above code:
```julia
return $(Expr(:foreigncall, Expr(:tuple, :(:foo)), Cvoid, svec(Ptr{Float64}), 0, :(:ccall), Expr(:foreigncall, Expr(:tuple, :(:jl_array_ptr)), Ptr{Float64}, svec(Any), 0, :(:ccall), :(A)), :(A)))
```
The last `:(A)`, is an extra argument list inserted during lowering that informs
the code generator which Julia level values need to be kept alive for the
duration of this [`ccall`](@ref). We then take this information and represent
it in an "operand bundle" at the IR level. An operand bundle is essentially a fake
use that is attached to the call site. At the IR level, this looks like so:
```llvm
call void inttoptr (i64 ... to void (double*)*)(double* %5) [ "jl_roots"(%jl_value_t addrspace(10)* %A) ]
```
The GC root placement pass will treat the `jl_roots` operand bundle as if it were
a regular operand. However, as a final step, after the GC roots are inserted,
it will drop the operand bundle to avoid confusing instruction selection.

If the code generator emits an LLVM intrinsic for the [`ccall`](@ref), as for `memcpy`,
an operand bundle is not enough: the optimizer may replace the intrinsic with other
instructions, such as a load and a store, which do not have the bundle. The intrinsic
is therefore put between `llvm.julia.gc_preserve_begin` and `llvm.julia.gc_preserve_end`,
like the code in a [`GC.@preserve`](@ref) block.

### Supporting [`pointer_from_objref`](@ref)

[`pointer_from_objref`](@ref) is special because it requires the user to take
explicit control of GC rooting. By our above invariants, this function is illegal,
because it performs an address space cast from 10 to 0. However, it can be useful,
in certain situations, so we provide a special intrinsic:
```llvm
declared %jl_value_t *julia.pointer_from_objref(%jl_value_t addrspace(10)*)
```
which is lowered to the corresponding address space cast after GC root lowering.
Do note however that by using this intrinsic, the caller assumes all responsibility
for making sure that the value in question is rooted. Further this intrinsic is
not considered a use, so the GC root placement pass will not provide a GC root
for the function. As a result, the external rooting must be arranged while the
value is still tracked by the system. I.e. it is not valid to attempt to use the
result of this operation to establish a global root - the optimizer may have
already dropped the value.

### Supporting [`unsafe_pointer_to_objref`](@ref)

[`unsafe_pointer_to_objref`](@ref) does the opposite. It takes a raw pointer and establishes
GC ownership at the return of the function.
Note that this is not the same as an address space cast from 0 to Tracked.
In particular, an address space cast is not associated with a well-defined program point.
As such, such an address space cast does not establish rooting (i.e. it is only allowed
on pointers that are *legal* to use in GC slots, but that will be rooted externally for
all uses of the result from such an address space cast).
To address this, we introduce yet another intrinsic:
```llvm
declare ptr addrspace(10) @julia.pointer_to_objref(ptr)
```
The compiler will take care of rooting this object from the point of execution
of the intrinsic. The caller remains responsible for the object being alive when the call is made.
Note that in particular `@julia.pointer_to_objref(@julia.pointer_from_objref(%obj))` is not
legal without additional external rooting.

### Loading references after a type check

Often, an object is only known to contain a reference after a check of its type:
```julia
y isa Tuple{String} ? y[1] : nothing
```
LLVM can move the load of `y[1]` in front of the check if it knows that the memory can be read, for
example because it sees the allocation of `y`. If `y` has another type, the loaded value may be anything.
It is not used, but it can still be alive at a safepoint, and then the GC would mark it.
Therefore, codegen gets the address of such a reference from another intrinsic:
```llvm
declare ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %slot)
declare ptr addrspace(13) @julia.objref_slot.p13(ptr addrspace(13) %slot)
```
It returns its argument, but LLVM does not know that, so it does not know if it can read the result. The first
form is for fields of objects, the second one for elements of a `Memory`. The result may only be used as the
address of loads of this one reference. Numbers, copies and stores use the original address. So if LLVM concludes
from one load that it can read the result, then this slot does hold a reference. For the same reason, codegen only
sets the attribute `dereferenceable(8)` on a call where the object is known to have a reference there: right behind
the load of the object, if its type is the declared type of the field that it was loaded from. The call is not
needed if the type is known wherever the object is defined, for example for an argument of the function. The GC root
placement pass replaces the calls by their argument before it looks for roots.

The comments on `objref_slot_p11_func` and `jl_cgval_t::known_typ` in `src/codegen.cpp` say why simpler forms
do not work. An `addrspacecast` to an address space for references could replace the call one to one, but LLVM
currently assumes that memory can still be read after the cast.

### Keeping values alive in the absence of uses

In certain cases it is necessary to keep an object alive, even though there is
no compiler-visible use of said object. This may be case for low level code
that operates on the memory-representation of an object directly or code that
needs to interface with C code. In order to allow this, we provide the following
intrinsics at the LLVM level:
```
token @llvm.julia.gc_preserve_begin(...)
void @llvm.julia.gc_preserve_end(token)
```
(The `llvm.` in the name is required in order to be able to use the `token`
type). The semantics of these intrinsics are as follows:
At any safepoint that is dominated by a `gc_preserve_begin` call, and that can be
reached from it without passing a corresponding `gc_preserve_end` call (i.e. a call whose argument
is the token returned by the `gc_preserve_begin` call), the values passed as
arguments to that `gc_preserve_begin` will be kept live. If another path to such a
safepoint does pass a `gc_preserve_end`, they will also be kept live between the two. Note that the
`gc_preserve_begin` still counts as a regular use of those values, so the
standard lifetime semantics will ensure that the values will be kept alive
before entering the preserve region.

### Accessing the data of a `Memory`

A `Memory` contains a pointer to its data in address space 0. The data is part of the `Memory`
object, a buffer that the GC frees together with the object, the contents of a `String` that
the object references, or foreign memory. The root placement pass cannot find the `Memory` from
this pointer, because its search for the object behind a pointer ends at a load. If nothing else
uses the `Memory`, the GC can free it at a safepoint between the load of the pointer and the
access to the data. A cast of the pointer to Derived does not help, since it does not name the
object either. The intrinsic `julia.gc_loaded` makes the connection:
```llvm
declare ptr addrspace(13) @julia.gc_loaded(ptr addrspace(10) %obj, ptr %data)
```
The result is `%data` as a Loaded pointer. Each use of the result, or of a pointer computed from
it, is a use of `%obj`. Late GC lowering places the roots, and then replaces the call by an
address space cast of `%data`. For example, `@inbounds v[i]` for a `Vector{Float64}` is emitted
as (shortened)
```llvm
%data = load ptr, ptr addrspace(11) %ref_ptr
%mem = load ptr addrspace(10), ptr addrspace(11) %ref_mem
%base = call ptr addrspace(13) @julia.gc_loaded(ptr addrspace(10) %mem, ptr %data)
%element = getelementptr inbounds i8, ptr addrspace(13) %base, i64 %byteoffset
%x = load double, ptr addrspace(13) %element
```
The object is the `Memory`, and not the `Array` that the pointer was loaded from, because the
`Array` can be given another `Memory` while the pointer is in use.

These rules apply to code that emits the intrinsic:
- `%obj` must be the object that keeps the data alive. For the data of a `Memory` this is always
  the `Memory`, even if a `String` owns the data, since the GC marks the `String` through it.
- `%obj` and `%data` must belong together: they come from the same `MemoryRef`, or `%data` was
  loaded from `%obj`. No pass checks this.
- The arguments only have to be valid where the data is accessed. LLVM may move the call to a
  place where it is not, for example in front of a null check, and there `%obj` can be null and
  `%data` undefined. For this reason, neither the declaration (`gc_loaded_func` in
  `src/codegen.cpp`) nor a call may use `noundef`. `%obj` must not be `nonnull` either, because
  LLVM could then use another value instead of null, and the GC would mark that value.
- `%data` should be the pointer as it was loaded, with the pointer arithmetic applied to the
  result. Then the call does not depend on the index and can be moved out of a loop over the
  elements. `emit_memoryref_ptr` rebuilds the `getelementptr` instructions for this purpose.
- The result must not be returned or stored to memory. A `MemoryRef` that is returned or stored
  consists of the pointer in address space 0 and the `Memory`, and each access calls
  `julia.gc_loaded` again. If the elements are an isbits `Union` or have no size, the `MemoryRef`
  has the number of elements before this one instead of the pointer. An access to a `Union` then
  loads the pointer from the `Memory` first, and elements without a size have no data to access.

The call is `speculatable` and `memory(none)`, so LLVM may remove it, merge it with a call that
has the same two arguments, and move it across safepoints and out of conditional code. This is
valid because rooting does not begin at the call, unlike for `julia.pointer_to_objref`: `%obj`
is a tracked value already, and is rooted where necessary from its own definition to the last
use of the result.

Several passes know the intrinsic:
- Root placement continues the search for the base of a pointer at `%obj`. For a φ-node or
  `select` of Loaded pointers, it inserts another one that selects the object. A Loaded pointer
  that is itself loaded from memory is a deprecated form, which roots the object it is loaded from.
- `AllocOpt` does not treat the call as an escape of `%obj`. When it moves a `Memory` to the stack,
  it replaces the call by a cast, or `%obj` by `null`, since the data then needs no root.
- The write barrier for an element is `julia.field_write_barrier.p13`. It takes the `Memory` as
  the parent, and Loaded pointers as the slots.
- Cancellation lowering treats the call as a pure address computation, which does not end a region
  that can be reset.
- `JuliaLICM` moves the call only when it tries to hoist a write barrier whose slot depends on it.
  All other calls are left to LLVM's own LICM.

Until late GC lowering, LLVM does not know that the result points to the same memory as `%data`,
and it cannot vectorize a loop that contains the call. LICM has to hoist the call first, which
requires that `%obj` and `%data` are available in front of the loop. If their loads cannot be
hoisted, for example because they are conditional and LLVM cannot prove that they are safe to
execute early, the call stays in the loop, and `-pass-remarks-analysis=loop-vectorize` reports
`call instruction cannot be vectorized`.

Do not use `julia.gc_loaded` in these cases:
- For a pointer into a tracked object itself, cast the object to Derived.
- If the result is the address, as for `pointer(v)`, use the pointer in address space 0. As with
  `pointer_from_objref`, the caller then has to keep the object alive, for example with
  `GC.@preserve`. For the arguments of a `ccall`, the `jl_roots` operand bundle does this.
- If an object has to stay alive without a visible use, use `gc_preserve_begin`. To LLVM, the
  `gc_preserve` intrinsics may read and write any memory, so they prevent more optimizations
  than `julia.gc_loaded`.
