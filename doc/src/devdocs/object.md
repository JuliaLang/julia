# Memory layout of Julia Objects

## Object layout (`jl_value_t`)

The `jl_value_t` struct is the name for a block of memory owned by the Julia Garbage Collector,
representing the data associated with a Julia object in memory. Absent any type information, it
is simply an opaque pointer:

```c
typedef struct _jl_value_t jl_value_t;
```

Each `jl_value_t` struct is preceded by a `jl_taggedvalue_t` struct that contains metadata information
about the Julia object, such as its type and garbage collector (gc) reachability:

```c
struct _jl_taggedvalue_t {
    opaque metadata;
    // jl_value_t value;
};
```

The type of any Julia object is an instance of a leaf `jl_datatype_t` object. The `jl_typeof()`
function can be used to query for it:

```c
jl_value_t *jl_typeof(jl_value_t *v);
```

The layout of the object depends on its type. Reflection methods can be used to inspect that layout.
A field can be accessed by calling one of the get-field methods:

```c
jl_value_t *jl_get_nth_field_checked(jl_value_t *v, size_t i);
jl_value_t *jl_get_field(jl_value_t *o, const char *fld);
```

If the field types are known, a priori, to be all pointers, the values can also be extracted directly
as an array access:

```c
jl_value_t *v = jl_data_ptr(value)[n];
```

As an example, a "boxed" `uint16_t` is stored as follows:

```c
struct {
    opaque metadata;
    struct {
        uint16_t data;        // -- 2 bytes
    } jl_value_t;
};
```

This object is created by `jl_box_uint16()`. Note that the `jl_value_t` pointer references the
data portion, not the metadata at the top of the struct.

A value may be stored "unboxed" in many circumstances (just the data, without the metadata, and
possibly not even stored but just kept in registers), so it is unsafe to assume that the address
of a box is a unique identifier. The "egal" test (corresponding to the `===` function in Julia),
should instead be used to compare two unknown objects for equivalence:

```c
int jl_egal(jl_value_t *a, jl_value_t *b);
```

This optimization should be relatively transparent to the API, since the object will be "boxed"
on-demand, whenever a `jl_value_t` pointer is needed.

Note that modification of a `jl_value_t` pointer in memory is permitted only if the object is
mutable. Otherwise, modification of the value may corrupt the program and the result will be undefined.
The mutability property of a value can be queried for with the macro `jl_is_mutable`, which takes the type
of the value:

```c
jl_is_mutable(jl_typeof(v))
```

If the object being stored is a `jl_value_t`, the Julia garbage collector must be notified also.
The preferred form performs the store and the write barrier together, in the correct order:

```c
jl_gc_write(parent, field, type, val);
jl_gc_write_atomic(parent, field, type, val, order); // for an _Atomic field
```

For updates that are not a single assignment, the barrier can be issued on its own, but must
run *before* the store it guards:

```c
void jl_gc_wb(jl_value_t *parent, void *slot, jl_value_t *ptr);
```

Here `slot` is the address of the field being written and `ptr` is the value stored into it.

However, the [Embedding Julia](@ref) section of the manual is also required reading at this point,
for covering other details of boxing and unboxing various types, and understanding the gc interactions.

Mirror structs for some of the built-in types are [defined in `julia.h`](https://github.com/JuliaLang/julia/blob/master/src/julia.h).
The corresponding global `jl_datatype_t` objects are created by [`jl_init_types` in `jltypes.c`](https://github.com/JuliaLang/julia/blob/master/src/jltypes.c).

## Garbage collector mark bits

The garbage collector uses several bits from the metadata portion of the `jl_taggedvalue_t` to track
each object in the system. Further details about this algorithm can be found in the comments of
the [garbage collector implementation in `gc-stock.c`](https://github.com/JuliaLang/julia/blob/master/src/gc-stock.c).

## Object allocation

Most new objects are allocated by `jl_new_structv()`:

```c
jl_value_t *jl_new_struct(jl_datatype_t *type, ...);
jl_value_t *jl_new_structv(jl_datatype_t *type, jl_value_t **args, uint32_t na);
```

Although, [`isbits`](@ref) objects can be also constructed directly from memory:

```c
jl_value_t *jl_new_bits(jl_value_t *bt, const void *src);
```

And some objects have special constructors that must be used instead of the above functions:

Types:

```c
jl_value_t *jl_apply_type(jl_value_t *tc, jl_value_t **params, size_t n);
jl_value_t *jl_apply_array_type(jl_value_t *type, size_t dim);
jl_value_t *jl_apply_tuple_type_v(jl_value_t **p, size_t np);
```

While these are the most commonly used options, there are more low-level constructors too, which
you can find declared in [`julia.h`](https://github.com/JuliaLang/julia/blob/master/src/julia.h).
These are used in `jl_init_types()` to create the initial types needed to bootstrap the creation
of the Julia system image.

Tuples:

A tuple has no special representation: it is laid out like an immutable struct with the same field types.
It can be created with `jl_new_structv()`, from its type and an array of its fields. The type is an instance of
`jl_datatype_t` (for which `jl_tupletype_t` is another name) that is created by `jl_apply_tuple_type_v()`.

As for any other immutable object, a tuple of an [`isbits`](@ref) type may be stored unboxed, or it may not
be stored at all (if it is not being used in a generic context as a `jl_value_t*`).

Simple vectors (`Core.SimpleVector`), which the runtime uses for lists such as the parameters of a type, are a
length followed by an array of pointers to the elements:

```c
jl_svec_t *jl_svec(size_t n, ...);
jl_svec_t *jl_alloc_svec(size_t n);
```

Symbols:

```c
jl_sym_t *jl_symbol(const char *str);
```

Functions:

```c
jl_value_t *jl_new_generic_function(jl_sym_t *name, jl_module_t *module, size_t new_world);
```

Arrays and memory:

```c
jl_genericmemory_t *jl_alloc_genericmemory(jl_value_t *mtype, size_t nel);
jl_array_t *jl_alloc_array_1d(jl_value_t *atype, size_t nr);
jl_array_t *jl_alloc_array_nd(jl_value_t *atype, size_t *dims, size_t ndims);
```

Note that many of these have alternative allocation functions for various special-purposes. The
list here reflects the more common usages, but a more complete list can be found by reading the
[`julia.h` header file](https://github.com/JuliaLang/julia/blob/master/src/julia.h).

A struct whose fields will be filled in afterwards can be allocated with `jl_new_struct_uninit()`,
which zero-initializes its fields:

```c
jl_value_t *jl_new_struct_uninit(jl_datatype_t *type);
```

And at the lowest level, memory is allocated by a call to the garbage collector (declared in
`julia_internal.h`, implemented in `gc-stock.c` for the default GC), which also tags it with its type:

```c
jl_value_t *jl_gc_alloc(jl_ptls_t ptls, size_t sz, void *ty);
```

Here `sz` is the size of the object, not including the type tag.

Note that all objects are allocated in multiples of 4 bytes and aligned to the platform pointer
size. Memory is allocated from a pool for smaller objects, or directly with `malloc()` for large
objects.

!!! sidebar "Singleton Types"
    Singleton types have only one instance and no data fields. Singleton instances have a size of
    0 bytes, and consist only of their metadata. e.g. `nothing::Nothing`.

    See [Singleton Types](@ref man-singleton-types) and [Nothingness and missing values](@ref)
