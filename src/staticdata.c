// This file is a part of Julia. License is MIT: https://julialang.org/license

/*
  saving and restoring system images

  This performs serialization and deserialization of system and package images. It creates and saves a compact binary
  blob, making deserialization "simple" and fast: we "only" need to deal with uniquing, pointer relocation,
  method root insertion, registering with the garbage collector, making note of special internal types, and
  backedges/invalidation. Special objects include things like builtin functions, C-implemented types (those in jltypes.c),
  the metadata for documentation, optimal layouts, integration with native system image generation, and preparing other
  preprocessing directives.

  During serialization, the flow has several steps:

  - step 1 inserts relevant items into `serialization_order`, an `obj` => `id::Int` mapping. `id` is assigned by
    order of insertion. This stage is implemented by `jl_queue_for_serialization` and its callees;
    while it would be simplest to use recursion, this risks stack overflow, so recursion is mimicked
    using a work-queue managed by `jl_serialize_reachable`.

    It's worth emphasizing that the only goal of this stage is to insert objects into `serialization_order`.
    In later stages, such objects get written in order of `id`.

  - step 2 (the biggest of four steps) takes all items in `serialization_order` and actually serializes them ordered
    by `id`. The system is serialized into several distinct streams (see `jl_serializer_state`), a "main stream"
    (the `s` field) as well as parallel streams for writing specific categories of additional internal data (e.g.,
    global data invisible to codegen, as well as deserialization "touch-up" tables, see below). These different streams
    will be concatenated in later steps. Certain key items (e.g., builtin types & functions associated with `INSERT_TAG`
    below, integers smaller than 512) get serialized via a hard-coded tag table.

    Serialization builds "touch up" tables used during deserialization. Pointers and items requiring gc
    registration get encoded as `(location, target)` pairs in `relocs_list` and `gctags_list`, respectively.
    `location` is the site that needs updating (e.g., the address of a pointer referencing an object), and is
    set to `position(s)`, the offset of the object from the beginning of the deserialized blob.
    `target` is a bitfield-encoded index into lists of different categories of data (e.g., mutable data, constant data,
    symbols, functions, etc.) to which the pointer at `location` refers. The different lists and their bitfield flags
    are given by the `RefTags` enum: if `t` is the category tag (one of the `RefTags` enums) and `i` is the index into
    one of the corresponding categorical list, then `index = t << RELOC_TAG_OFFSET + i`. The simplest source for the
    details of this encoding can be found in the pair of functions `get_reloc_for_item` and `get_item_for_reloc`.

    `uniquing` also holds the serialized location of external DataTypes, MethodInstances, and singletons
    in the serialized blob (i.e., new-at-the-time-of-serialization specializations).

    Most of step 2 is handled by `jl_write_values`, followed by special handling of the dedicated parallel streams.

  - step 3 combines the different sections (fields of `jl_serializer_state`) into one

Much of the "real work" during deserialization is done by `get_item_for_reloc`. But a few items require specific
attention:
- uniquing: during deserialization, the target item (an "external" type or MethodInstance) must be checked against
  the running system to see whether such an object already exists (i.e., whether some other previously-loaded package
  or workload has created such types/MethodInstances previously) or whether it needs to be created de-novo.
  In either case, all references at `location` must be updated to the one in the running system.
    `new_dt_objs` is a hash set of newly allocated datatype-reachable objects
- method root insertion: when new specializations generate new roots, these roots must be inserted into
  method root tables
- backedges & invalidation: external edges have to be checked against the running system and any invalidations executed.

Encoding of a pointer:
- in the location of the pointer, we initially write zero padding
- for both relocs_list and gctags_list, we write loc/backrefid (for gctags_list this is handled by the caller of write_gctaggedfield,
  for relocs_list it's handled by write_pointerfield)
- when writing to disk, both call get_reloc_for_item, and its return value (subject to modification by gc bits)
  ends up being written into the data stream (s->s); its position is marked in a bitmap in s->relocs
  (one bitmap per list, one bit per pointer-sized word)

External links:
- location holds the offset
- loc/0 in relocs_list

Glossary

  Julia image (or just "an image")
    Can be a single `.ji` file, a dynamic library, or a split `.ji` and dynamic
    library.  Includes a heap image and, optionally, native code.

  Heap image
    Every Julia image has a section containing the serialized heap written by
    `jl_save_system_image_to_stream`, referred to as the "heap image".

  Non-incremental image (also a "system image")
    A non-incremental image contains a standalone serialized heap.  The `-J`
    command line argument specifies the non-incremental system image used for
    booting Julia.  Outside of the bootstrapping process using a system image is
    mandatory, though a default path is searched.

  Incremental image
    An incremental image is designed to be loaded into a process already
    containing a Julia heap, so it contains relocations that must be fixed up to
    refer to objects in the existing heap.  They are used to sped up package
    loading.

  Native image
    A Julia image that contain native code in addition to the heap image is
    called a "native image".

  Package image
    Usually refers to any incremental Julia image
    (e.g. jl_restore_package_image_from_stream), but can also denote only
    incremental native images, as in the `--pkgimages` command line flag.

*/
#include <stdlib.h>
#include <string.h>
#include <stdio.h> // printf
#include <inttypes.h> // PRIxPTR

#include <zstd.h>

#include "julia.h"
#include "julia_internal.h"
#include "julia_gcext.h"
#include "builtin_proto.h"
#include "processor.h"
#include "serialize.h"

#ifdef _OS_WINDOWS_
#include <memoryapi.h>
#include <io.h>
#else
#include <dlfcn.h>
#include <sys/mman.h>
#include <sys/resource.h>
#endif

#include "valgrind.h"
#include "julia_assert.h"
#include "eytzinger.h"
#include "bitvector.h"

static const size_t WORLD_AGE_REVALIDATION_SENTINEL = 0x1;
JL_DLLEXPORT size_t jl_require_world = ~(size_t)0;
JL_DLLEXPORT _Atomic(size_t) jl_first_image_replacement_world = ~(size_t)0;

// This structure is used to store hash tables for the memoization
// of queries in staticdata.c (currently only `type_in_worklist`).
typedef struct {
    htable_t type_in_worklist;
} jl_query_cache;

static void init_query_cache(jl_query_cache *cache) JL_NOTSAFEPOINT
{
    htable_new(&cache->type_in_worklist, 0);
}

static void destroy_query_cache(jl_query_cache *cache) JL_NOTSAFEPOINT
{
    htable_free(&cache->type_in_worklist);
}

#include "staticdata_utils.c"
#include "precompile_utils.c"

#ifdef __cplusplus
extern "C" {
#endif

// TODO: handle finalizers

#define NUM_TAGS    5

// Whether a package image stores the supertypes it leaves unset (`type_supers`)
// for the loader to publish, instead of leaving them to `jl_datatype_compute_super`
// on first demand. Off: storing them grew the images and slowed loading slightly,
// and saved no measurable time after loading.
#ifndef STORE_TYPE_SUPERS
#define STORE_TYPE_SUPERS 0
#endif

// An array of special references that need to be restored from the sysimg
static void get_tags(jl_value_t **tags[NUM_TAGS])
{
    // Make sure to keep an extra slot at the end to sentinel length
    unsigned int i = 0;
#define INSERT_TAG(sym) tags[i++] = (jl_value_t**)&(sym)
    INSERT_TAG(jl_method_table);
    INSERT_TAG(jl_typeinf_func);
    INSERT_TAG(jl_collect_and_infer_func);
    INSERT_TAG(jl_libdl_dlopen_func);
    // n.b. must update NUM_TAGS when you add something here
#undef INSERT_TAG
    assert(i == NUM_TAGS - 1);
    tags[i] = NULL;
}

// hash of definitions for predefined tagged object
static htable_t symbol_table;
static uintptr_t nsym_tag;
// array of definitions for the predefined tagged object types
// (reverse of symbol_table)
static arraylist_t deser_sym;

static htable_t serialization_order; // to break cycles, mark all objects that are serialized
static htable_t nullptrs;
// FIFO queue for objects to be serialized. Anything requiring fixup upon deserialization
// must be "toplevel" in this queue. For types, parameters and field types must appear
// before the "wrapper" type so they can be properly recached against the running system.
static arraylist_t serialization_queue;
static arraylist_t layout_table;     // cache of `position(s)` for each `id` in `serialization_order`
static arraylist_t object_worklist;  // used to mimic recursion by jl_serialize_reachable

// Track image locations and some associated metadata for all loaded sys / pkgimages.
// (the data of range i is an image_metadata_t* for build_ids[i])
static eyt_tree_t image_tree;
typedef struct {
    uintptr_t base;          // base address of the image
    void *relocs_base;       // reloc_t* for GC sweep
    jl_module_t *top_mod;    // owning top-level module
    size_t idx;              // range index in image_tree (for serialization)
    int coverage_compatible; // counters support the requested coverage mode
    uint32_t *deps;          // bitvector over blobs 0..idx: the sysimage, the images
                             // this one was loaded against, and itself
    _Atomic(size_t) world;   // the world in which the image's methods were activated
                             // (0 until then)
    _Atomic(uint8_t) binding_replaced; // a binding of one of its modules has been replaced
    _Atomic(size_t) deps_unreplaced;   // n_images_replaced at the last check that found
                                     // no replaced bindings in `deps`
} image_metadata_t;

// number of images with `binding_replaced` set
static _Atomic(size_t) n_images_replaced;

// readers use a snapshot without passing a safepoint, so free it after the next collection
static void image_tree_retire(void *snapshot) JL_NOTSAFEPOINT
{
    jl_gc_add_quiescent(jl_current_task->ptls, (void**)snapshot, free);
}

void jl_init_staticdata(void)
{
    eyt_tree_init(&image_tree, image_tree_retire);
}

// HT_NOTFOUND is a valid integer ID, so we store the integer ids mangled.
// This pair of functions mangles/demanges
static size_t from_seroder_entry(void *entry) JL_NOTSAFEPOINT
{
    return (size_t)((char*)entry - (char*)HT_NOTFOUND - 1);
}

static void *to_seroder_entry(size_t idx) JL_NOTSAFEPOINT
{
    return (void*)((char*)HT_NOTFOUND + 1 + idx);
}

static htable_t new_methtables;
//static size_t precompilation_world;

uintptr_t jl_sysimage_start = 0;
uintptr_t jl_sysimage_size = 0;

uintptr_t jl_pkgimage_range_start = 0;
uintptr_t jl_pkgimage_range_size = 0;

#if defined(_P64) && !defined(_OS_WINDOWS_)
#define PKGIMAGE_RANGE_RESERVE ((uintptr_t)1 << 36)
#define PKGIMAGE_RANGE_ALIGN ((uintptr_t)1 << 21) // huge page size
static uv_once_t pkgimage_range_once = UV_ONCE_INIT;
static _Atomic(uintptr_t) pkgimage_range_used;

static void pkgimage_range_init(void) JL_NOTSAFEPOINT
{
    // the reservation counts toward an address space limit
    struct rlimit rl;
    if (getrlimit(RLIMIT_AS, &rl) != 0 || rl.rlim_cur != RLIM_INFINITY)
        return;
    int flags = MAP_PRIVATE | MAP_ANONYMOUS;
#ifdef MAP_NORESERVE
    flags |= MAP_NORESERVE;
#endif
    void *p = mmap(NULL, PKGIMAGE_RANGE_RESERVE, PROT_NONE, flags, -1, 0);
    if (p == MAP_FAILED)
        return;
    jl_pkgimage_range_start = LLT_ALIGN((uintptr_t)p, PKGIMAGE_RANGE_ALIGN);
    jl_pkgimage_range_size = PKGIMAGE_RANGE_RESERVE - PKGIMAGE_RANGE_ALIGN;
}
#endif

#ifndef _OS_WINDOWS_
// Where to map a package image of `size` bytes, or NULL to let the kernel choose.
static char *pkgimage_range_alloc(size_t size) JL_NOTSAFEPOINT
{
#ifdef _P64
    uv_once(&pkgimage_range_once, pkgimage_range_init);
    size = LLT_ALIGN(size, PKGIMAGE_RANGE_ALIGN);
    if (size > jl_pkgimage_range_size)
        return NULL;
    uintptr_t offset = jl_atomic_fetch_add_relaxed(&pkgimage_range_used, size);
    if (offset > jl_pkgimage_range_size - size)
        return NULL;
    return (char*)(jl_pkgimage_range_start + offset);
#else
    return NULL;
#endif
}
#endif

// Query if a Julia object is in a permalloc region (due to part of a sys- pkg-image)
static size_t n_linkage_blobs(void) JL_NOTSAFEPOINT
{
    return eyt_tree_nranges(&image_tree);
}

static image_metadata_t *external_blob_metadata(jl_value_t *v) JL_NOTSAFEPOINT
{
    assert((uintptr_t) v % 4 == 0 && "Object not 4-byte aligned!");
    void *data = eyt_tree_find_data(&image_tree, (uintptr_t)v);
    return data == EYT_NOTFOUND ? NULL : (image_metadata_t*)data;
}

static size_t external_blob_index(jl_value_t *v) JL_NOTSAFEPOINT
{
    image_metadata_t *meta = external_blob_metadata(v);
    return meta ? meta->idx : (size_t)-1;
}

JL_DLLEXPORT size_t jl_external_blob_index(jl_value_t *v) JL_NOTSAFEPOINT
{
    return external_blob_index(v);
}

// bitvector over blobs 0..idx: the sysimage, `depmods`, and itself.
// `depmods` already lists every module the precompile worker had loaded.
static uint32_t *image_deps_new(size_t idx, jl_array_t *depmods) JL_NOTSAFEPOINT
{
    uint32_t *deps = (uint32_t*)calloc_s(bitvector_nwords(idx + 1) * sizeof(uint32_t));
    bitvector_set(deps, 0, 1); // the sysimage
    for (size_t i = 0, ld = depmods ? jl_array_nrows(depmods) : 0; i < ld; i++) {
        image_metadata_t *dep = external_blob_metadata(jl_array_ptr_ref(depmods, i));
        if (dep == NULL || dep->idx >= idx)
            continue;
        bitvector_set(deps, dep->idx, 1);
    }
    bitvector_set(deps, idx, 1);
#ifndef NDEBUG
    // a dependency's own dependencies are among ours
    for (size_t i = 0, ld = depmods ? jl_array_nrows(depmods) : 0; i < ld; i++) {
        image_metadata_t *dep = external_blob_metadata(jl_array_ptr_ref(depmods, i));
        if (dep == NULL || dep->idx >= idx)
            continue;
        for (size_t w = 0, nw = bitvector_nwords(dep->idx + 1); w < nw; w++)
            assert((dep->deps[w] & ~deps[w]) == 0);
    }
#endif
    return deps;
}

// If linkage blob `blob` is a dependency of linkage blob `image` (or the
// sysimage, or `image` itself), the world in which the methods of `blob` were
// activated, else 0. A dependency has been loaded in full, so its world is set.
JL_DLLEXPORT size_t jl_linkage_blob_dep_world(size_t image, size_t blob) JL_NOTSAFEPOINT
{
    if (blob > image)
        return 0;
    void *data = eyt_tree_range_data(&image_tree, image);
    if (data == EYT_NOTFOUND)
        return 0;
    image_metadata_t *meta = (image_metadata_t*)data;
    if (meta->deps == NULL || !bitvector_get(meta->deps, blob))
        return 0;
    image_metadata_t *blobmeta = (image_metadata_t*)eyt_tree_range_data(&image_tree, blob);
    size_t world = jl_atomic_load_relaxed(&blobmeta->world);
    assert(world != 0);
    return world;
}

// Record a binding replacement or new `using` in `m`. Requires world_counter_lock.
// Return whether `m` belongs to an image; dependent images now require full validation.
int jl_image_binding_replaced(jl_module_t *m, size_t new_world) JL_NOTSAFEPOINT
{
    image_metadata_t *meta = external_blob_metadata((jl_value_t*)m);
    if (meta == NULL)
        return 0;
    if (!jl_atomic_load_relaxed(&meta->binding_replaced)) {
        // set before the count, which readers load first
        jl_atomic_store_release(&meta->binding_replaced, 1);
        if (jl_atomic_load_relaxed(&jl_first_image_replacement_world) == ~(size_t)0)
            jl_atomic_store_release(&jl_first_image_replacement_world, new_world);
        jl_atomic_store_release(&n_images_replaced, jl_atomic_load_relaxed(&n_images_replaced) + 1);
    }
    return 1;
}

static int image_binding_replaced(void *meta) JL_NOTSAFEPOINT
{
    return meta != EYT_NOTFOUND && meta != NULL &&
           jl_atomic_load_acquire(&((image_metadata_t*)meta)->binding_replaced);
}

// Check for replaced bindings in the sysimage and the restored image's dependencies.
static int depmods_binding_replaced(jl_array_t *depmods) JL_NOTSAFEPOINT
{
    if (jl_atomic_load_acquire(&n_images_replaced) == 0)
        return 0;
    if (image_binding_replaced(eyt_tree_range_data(&image_tree, 0)))
        return 1;
    for (size_t i = 0, ld = depmods ? jl_array_nrows(depmods) : 0; i < ld; i++) {
        if (image_binding_replaced(external_blob_metadata(jl_array_ptr_ref(depmods, i))))
            return 1;
    }
    return 0;
}

// Check for replaced bindings in `image` and its dependencies, including the sysimage.
// For an unknown image, check whether any image has replaced bindings.
JL_DLLEXPORT int jl_linkage_blob_deps_replaced(size_t image) JL_NOTSAFEPOINT
{
    size_t n = jl_atomic_load_acquire(&n_images_replaced);
    if (n == 0)
        return 0;
    void *data = eyt_tree_range_data(&image_tree, image);
    if (data == EYT_NOTFOUND)
        return 1;
    image_metadata_t *meta = (image_metadata_t*)data;
    if (meta->deps == NULL)
        return 1;
    if (jl_atomic_load_relaxed(&meta->deps_unreplaced) == n)
        return 0;
    for (size_t blob = 0; blob <= image; blob++) {
        if (bitvector_get(meta->deps, blob) &&
            image_binding_replaced(eyt_tree_range_data(&image_tree, blob)))
            return 1;
    }
    jl_atomic_store_relaxed(&meta->deps_unreplaced, n);
    return 0;
}

// Wait for any ongoing replacement to finish invalidation and publish its world before checking.
JL_DLLEXPORT int jl_linkage_blob_deps_replaced_locked(size_t image)
{
    JL_LOCK(&world_counter_lock);
    int replaced = jl_linkage_blob_deps_replaced(image);
    JL_UNLOCK(&world_counter_lock);
    return replaced;
}

JL_DLLEXPORT uint8_t jl_object_in_image(jl_value_t *obj) JL_NOTSAFEPOINT
{
    if (obj == NULL)
        return 0;
    assert((uintptr_t) obj % 4 == 0 && "Object not 4-byte aligned!");
    // the `perm` bit marks every permanent object, so it only rules objects out
    uint8_t in_image = jl_astaggedvalue(obj)->bits.perm != 0 &&
                       eyt_tree_is_in_range(&image_tree, (uintptr_t)obj);
#ifndef NDEBUG
    if (!jl_astaggedvalue(obj)->bits.perm && eyt_tree_is_in_range(&image_tree, (uintptr_t)obj)) {
        // print enough context to identify the object before aborting
        jl_datatype_t *ty = (jl_datatype_t*)jl_typeof(obj);
        jl_safe_printf("jl_object_in_image inconsistency: obj %p header %zx "
                       "in the image tree without the perm bit, typeof %p (%s)\n",
                       (void*)obj, (size_t)jl_astaggedvalue(obj)->header,
                       (void*)ty,
                       jl_is_datatype(ty) ? jl_symbol_name(ty->name->name) : "<?>");
    }
#endif
    assert(jl_astaggedvalue(obj)->bits.perm || !eyt_tree_is_in_range(&image_tree, (uintptr_t)obj));
    return in_image;
}

// Map an object to its "owning" top module
JL_DLLEXPORT jl_value_t *jl_object_top_module(jl_value_t* v) JL_NOTSAFEPOINT
{
    image_metadata_t *meta = external_blob_metadata(v);
    if (meta)
        return (jl_value_t*)meta->top_mod;
    // The object is runtime allocated
    return (jl_value_t*)jl_nothing;
}

// Whether this code instance's image has compatible coverage counters,
// as determined at load time by jl_register_image_coverage.
JL_DLLEXPORT int jl_codeinst_coverage_compatible(jl_code_instance_t *ci) JL_NOTSAFEPOINT
{
    image_metadata_t *meta = external_blob_metadata((jl_value_t*)ci);
    return meta != NULL && meta->coverage_compatible;
}

// hash of definitions for predefined function pointers
// (reverse is jl_builtin_f_addrs)
static htable_t fptr_to_id;

void *native_functions;   // opaque jl_native_code_desc_t blob used for fetching data from LLVM
static jl_value_t *image_code; // svec(codeinfos, ci_order) collected for the image (see jl_collect_and_infer_code), or NULL to save the method caches as they are

// table of struct field addresses to rewrite during saving
static htable_t object_replace;
static htable_t field_replace;
static htable_t bits_replace;
#ifndef NDEBUG
// copies made by the serializer, which may be modified in place
static htable_t image_owned;
// fields deferred until queueing is done (address => owner)
static htable_t deferred_fields;
static int queueing_done;
#endif
// internal arrays whose memory is written only up to the array length (memory => array)
static htable_t memory_trims;

// queued objects whose identity does not matter, keyed by content (idset uses egal),
// so only one object per distinct content is serialized
static jl_genericmemory_t *content_dedup_list;
static jl_genericmemory_t *content_dedup_keyset;
static size_t content_dedup_max;

// Strings and plain immutables are interchangeable with any egal copy. Types and
// singletons are excluded, since the runtime relies on their identity.
static int dedup_by_content(jl_value_t *v, jl_datatype_t *t) JL_NOTSAFEPOINT
{
    if (t == jl_string_type)
        return 1;
    return !t->name->mutabl && !jl_is_type(v) && !jl_is_vararg(v) && !jl_is_datatype_singleton(t);
}


typedef struct {
    ios_t *s;                   // the main stream
    ios_t *const_data;          // GC-invisible internal data (e.g., datatype layouts, list-like typename fields, foreign types, internal arrays)
    ios_t *symbols;             // names (char*) of symbols (some may be referenced by pointer in generated code)
    ios_t *relocs;              // for (de)serializing relocs_list and gctags_list
    ios_t *gvar_record;         // serialized array mapping gvid => spos
    ios_t *fptr_record;         // serialized array mapping fptrid => spos
    arraylist_t memowner_list;  // a list of memory locations that have shared owners
    arraylist_t memref_list;    // a list of memoryref locations
    arraylist_t relocs_list;    // a list of (location, target) pairs, see description at top
    arraylist_t gctags_list;    //      "
    arraylist_t uniquing_types; // a list of locations that reference types that must be de-duplicated
    arraylist_t uniquing_objs;  // a list of locations that reference non-types that must be de-duplicated
    arraylist_t fixup_types;    // a list of locations of types requiring (re)caching
    arraylist_t fixup_objs;     // a list of locations of objects requiring (re)caching
    // mapping from a buildid_idx to a depmods_idx
    jl_array_t *buildid_depmods_idxs;
    // record of build_ids for all external linkages, in order of serialization for the current sysimg/pkgimg
    // conceptually, the base pointer for the jth externally-linked item is determined from
    //     i = findfirst(==(link_ids[j]), build_ids)
    //     blob_base = ((image_metadata_t*)eyt_tree_range_data(&image_tree, i))->base
    // We need separate lists since they are intermingled at creation but split when written.
    jl_array_t *link_ids_relocs;
    jl_array_t *link_ids_gctags;
    jl_array_t *link_ids_gvars;
    jl_array_t *link_ids_external_fnvars;
    jl_array_t *method_roots_list;
    jl_array_t *type_supers;    // (type, supertype) pairs, for the `super` left unset in the image
    jl_array_t *image_backedges; // the caller lists of the callees of the image's code
    htable_t method_roots_index;
    uint64_t worklist_key;
    jl_query_cache *query_cache;
    jl_ptls_t ptls;
    jl_image_t *image;
    int8_t incremental;
} jl_serializer_state;

static jl_value_t *jl_bigint_type = NULL;
static jl_debuginfo_t *jl_nulldebuginfo;
static int gmp_limb_size = 0;

#ifdef _P64
#define RELOC_TAG_OFFSET 61
#define DEPS_IDX_OFFSET 40    // only on 64-bit can we encode the dependency-index as part of the tagged reloc
#else
// this supports up to 8 RefTags, 512MB of pointer data, and 4/2 (64/32-bit) GB of constant data.
#define RELOC_TAG_OFFSET 29
#define DEPS_IDX_OFFSET RELOC_TAG_OFFSET
#endif


// Tags of category `t` are located at offsets `t << RELOC_TAG_OFFSET`
// Consequently there is room for 2^RELOC_TAG_OFFSET pointers, etc
enum RefTags {
    DataRef,            // mutable data
    ConstDataRef,       // constant data (e.g., layouts)
    TagRef,             // items serialized via their tags
    SymbolRef,          // symbols
    FunctionRef,        // functions
    SysimageLinkage,    // reference to the sysimage (from pkgimage)
    ExternalLinkage     // reference to some other pkgimage
};

#define SYS_EXTERNAL_LINK_UNIT sizeof(void*)

// Sub-divisions of some RefTags
const uintptr_t BuiltinFunctionTag = ((uintptr_t)1 << (RELOC_TAG_OFFSET - 1));
// Bit set on FunctionRef when invoke should be set to jl_fptr_args, and should
// not be zeroed when we want to disable native code.
const uintptr_t BuiltinInvokeTag = ((uintptr_t)1 << (RELOC_TAG_OFFSET - 2));


#if RELOC_TAG_OFFSET <= 32
typedef uint32_t reloc_t;
#else
typedef uint64_t reloc_t;
#endif
static void write_reloc_t(ios_t *s, uintptr_t reloc_id) JL_NOTSAFEPOINT
{
    if (sizeof(reloc_t) <= sizeof(uint32_t)) {
        assert(reloc_id < UINT32_MAX);
        write_uint32(s, reloc_id);
    }
    else {
        write_uint64(s, reloc_id);
    }
}

// Reporting to PkgCacheInspector
typedef struct {
    size_t sysdata;
    size_t isbitsdata;
    size_t symboldata;
    size_t tagslist;
    size_t reloclist;
    size_t gvarlist;
    size_t fptrlist;
} pkgcachesizes;

// --- Static Compile ---
static jl_image_buf_t jl_sysimage_buf = { JL_IMAGE_KIND_NONE };

static inline uintptr_t *sysimg_gvars(const char *base, const int32_t *offsets, size_t idx)
{
    return (uintptr_t*)(base + offsets[idx]);
}

JL_DLLEXPORT int jl_running_on_valgrind(void)
{
    return RUNNING_ON_VALGRIND;
}

// --- serializer ---

#define NBOX_C 1024

static int jl_needs_serialization(jl_serializer_state *s, jl_value_t *v) JL_NOTSAFEPOINT
{
    // ignore items that are given a special relocation representation
    if (s->incremental && jl_object_in_image(v))
        return 0;

    if (v == NULL || jl_is_symbol(v) || v == jl_nothing) {
        return 0;
    }
    else if (jl_typetagis(v, jl_int64_tag << 4)) {
        int64_t i64 = *(int64_t*)v + NBOX_C / 2;
        if ((uint64_t)i64 < NBOX_C)
            return 0;
    }
    else if (jl_typetagis(v, jl_int32_tag << 4)) {
        int32_t i32 = *(int32_t*)v + NBOX_C / 2;
        if ((uint32_t)i32 < NBOX_C)
            return 0;
    }
    else if (jl_typetagis(v, jl_uint8_tag << 4)) {
        return 0;
    }
    else if (v == (jl_value_t*)s->ptls->root_task) {
        return 0;
    }

    return 1;
}

static int caching_tag(jl_value_t *v, jl_query_cache *query_cache) JL_NOTSAFEPOINT
{
    if (jl_is_method_instance(v)) {
        jl_method_instance_t *mi = (jl_method_instance_t*)v;
        jl_value_t *m = mi->def.value;
        if (jl_is_method(m) && jl_object_in_image(m))
            return 1 + type_in_worklist(mi->specTypes, query_cache);
    }
    if (jl_is_binding(v)) {
        jl_globalref_t *gr = ((jl_binding_t*)v)->globalref;
        if (!gr)
            return 0;
        if (!jl_object_in_image((jl_value_t*)gr->mod))
            return 0;
        return 1;
    }
    if (jl_is_datatype(v)) {
        jl_datatype_t *dt = (jl_datatype_t*)v;
        if (jl_is_tuple_type(dt) ? !dt->isconcretetype : dt->hasfreetypevars)
            return 0; // aka !is_cacheable from jltypes.c
        if (jl_object_in_image((jl_value_t*)dt->name))
            return 1 + type_in_worklist(v, query_cache);
    }
    jl_value_t *dtv = jl_typeof(v);
    if (jl_is_datatype_singleton((jl_datatype_t*)dtv)) {
        return 1 - type_in_worklist(dtv, query_cache); // these are already recached in the datatype in the image
    }
    return 0;
}

static int needs_recaching(jl_value_t *v, jl_query_cache *query_cache) JL_NOTSAFEPOINT
{
    return caching_tag(v, query_cache) == 2;
}

static int needs_uniquing(jl_value_t *v, jl_query_cache *query_cache) JL_NOTSAFEPOINT
{
    assert(!jl_object_in_image(v));
    return caching_tag(v, query_cache) == 1;
}

// whether `record_field_change` has already registered a replacement for `addr`
static int has_field_change(jl_value_t **addr) JL_NOTSAFEPOINT
{
    return ptrhash_get(&field_replace, (void*)addr) != HT_NOTFOUND;
}

// Write `newval` for the field at `addr` of `owner`. Recorded while queueing, before the
// fields of `owner` are queued.
static void record_field_change(jl_value_t *owner, jl_value_t **addr, jl_value_t *newval) JL_NOTSAFEPOINT
{
    assert(!queueing_done && "field change recorded after queueing");
    void *idx = ptrhash_get(&serialization_order, owner);
    assert((idx == HT_NOTFOUND || idx == (void*)(uintptr_t)-1 || idx == (void*)(uintptr_t)-2) &&
           "field change recorded after its object was queued");
    (void)idx;
    if (has_field_change(addr) || *addr != newval)
        ptrhash_put(&field_replace, (void*)addr, newval);
}

// Leave the field at `addr` of `owner` unset until queueing is done, when its value is
// recorded with `record_deferred_field_change`.
static void defer_field_change(jl_value_t *owner, jl_value_t **addr) JL_NOTSAFEPOINT
{
    assert(!queueing_done && "field change deferred after queueing");
    void *idx = ptrhash_get(&serialization_order, owner);
    assert((idx == HT_NOTFOUND || idx == (void*)(uintptr_t)-1 || idx == (void*)(uintptr_t)-2) &&
           "field change deferred after its object was queued");
    (void)idx;
    ptrhash_put(&field_replace, (void*)addr, NULL);
#ifndef NDEBUG
    ptrhash_put(&deferred_fields, (void*)addr, owner);
#endif
}

// Copy an internal array or memory, so that it can be pruned in place.
static jl_value_t *copy_for_image(jl_value_t *v) JL_CANSAFEPOINT JL_GC_DISABLED
{
    // an empty memory is a shared instance
    if (jl_is_genericmemory(v) && ((jl_genericmemory_t*)v)->length == 0)
        return v;
    jl_value_t *copy = jl_is_array(v) ? (jl_value_t*)jl_array_copy((jl_array_t*)v)
                                      : (jl_value_t*)jl_genericmemory_copy((jl_genericmemory_t*)v);
#ifndef NDEBUG
    ptrhash_put(&image_owned, copy, copy);
#endif
    return copy;
}

static jl_value_t *get_replaceable_field(jl_value_t **addr, int mutabl) JL_CANSAFEPOINT JL_GC_DISABLED
{
    jl_value_t *fld = (jl_value_t*)ptrhash_get(&field_replace, addr);
    if (fld == HT_NOTFOUND) {
        fld = *addr;
        if (mutabl && fld && jl_is_cpointer_type(jl_typeof(fld)) && jl_unbox_voidpointer(fld) != NULL && jl_unbox_voidpointer(fld) != (void*)(uintptr_t)-1) {
            void **nullval = ptrhash_bp(&nullptrs, (void*)jl_typeof(fld));
            if (*nullval == HT_NOTFOUND) {
                void *C_NULL = NULL;
                *nullval = (void*)jl_new_bits(jl_typeof(fld), &C_NULL);
            }
            fld = (jl_value_t*)*nullval;
        }
        return fld;
    }
    return fld;
}

// Rewrite the `cache` field of each MethodInstance (and the `next` chain of the
// CodeInstances it points to) so the image stores exactly the ordered list of
// CodeInstances `cis` collected for the image, converted to a linked list via the
// `next` field, instead of whatever the live runtime cache happened to contain.
// CodeInstances are grouped by their owning MethodInstance, preserving the order
// in which they appear in `cis`. These changes are recorded through the normal
// `field_replace` machinery, so they must be applied before the serialization
// queue pass runs (both queueing and writing consult `get_replaceable_field`).
static void jl_rewrite_mi_caches(jl_code_instance_t **cis, size_t n) JL_GC_DISABLED
{
    htable_t mi_last; // MethodInstance -> last CodeInstance recorded for it
    htable_t seen;    // CodeInstances already placed, to guard against duplicates
    htable_new(&mi_last, 0);
    htable_new(&seen, 0);
    for (size_t i = 0; i < n; i++) {
        jl_code_instance_t *ci = cis[i];
        // ignore any repeated CodeInstance: chaining it twice would corrupt the list
        if (ptrhash_get(&seen, ci) != HT_NOTFOUND)
            continue;
        ptrhash_put(&seen, ci, ci);
        jl_method_instance_t *mi = jl_get_ci_mi(ci);
        // this CodeInstance terminates its MethodInstance's chain, unless a
        // later CodeInstance for the same MethodInstance extends it below
        record_field_change((jl_value_t*)ci, (jl_value_t**)&ci->next, NULL);
        if (jl_options.trim && ci->owner == (jl_value_t*)jl_trim_sym) {
            // this is an "isolated" cache entry for `--trim` inference / AOT
            // replace the owner with `nothing` so that these are available
            // as ordinary cache entries at runtime
            record_field_change((jl_value_t*)ci, (jl_value_t**)&ci->owner, jl_nothing);
        }
        void **bp = ptrhash_bp(&mi_last, mi);
        // Register unconditionally (not via record_field_change) so this
        // cache rebuilds correctly, even if it matches what was there (which would
        // accidentally excise the item with the next write to field_replace).
        if (*bp == HT_NOTFOUND) {
            // first CodeInstance seen for this MethodInstance becomes the head.
            ptrhash_put(&field_replace, (void*)&mi->cache, (void*)ci);
        }
        else {
            // link this CodeInstance after the previous one for the same MethodInstance
            jl_code_instance_t *prev = (jl_code_instance_t*)*bp;
            ptrhash_put(&field_replace, (void*)&prev->next, (void*)ci);
        }
        *bp = ci;
    }
    htable_free(&seen);
    htable_free(&mi_last);
}

static uintptr_t jl_fptr_id(void *fptr)
{
    if (fptr == NULL)
        return 0;
    void *val = ptrhash_get(&fptr_to_id, fptr);
    if (val == HT_NOTFOUND)
        return 0;
    return (uintptr_t)val;
}

static int effects_foldable(uint32_t effects)
{
    // N.B.: This needs to be kept in sync with Core.Compiler.is_foldable(effects, true)
    uint32_t noub = (effects >> 10) & 0x03;
    return ((effects & 0x7) == 0) && // is_consistent(effects)
           (noub == 0 || noub == 2) && // is_noub(effects) || is_noub_if_noinbounds(effects)
           (((effects >> 3) & 0x03) == 0) && // is_effect_free(effects)
           ((effects >> 6) & 0x01) && // is_terminates(effects)
           ((effects >> 14) & 0x01); // is_nortcall(effects)
}


// `jl_queue_for_serialization` adds items to `serialization_order`
#define jl_queue_for_serialization(s, v) jl_queue_for_serialization_((s), (jl_value_t*)(v), 1, 0)
static void jl_queue_for_serialization_(jl_serializer_state *s, jl_value_t *v, int recursive, int immediate) JL_CANSAFEPOINT JL_GC_DISABLED;

static void jl_queue_module_for_serialization(jl_serializer_state *s, jl_module_t *m) JL_CANSAFEPOINT JL_GC_DISABLED
{
    jl_queue_for_serialization(s, m->name);
    jl_queue_for_serialization(s, m->parent);
    if (!jl_options.strip_metadata)
        jl_queue_for_serialization(s, m->file);
    if (jl_options.trim) {
        defer_field_change((jl_value_t*)m, (jl_value_t**)&m->bindings);
        defer_field_change((jl_value_t*)m, (jl_value_t**)&m->bindingkeyset);
        jl_svec_t *table = jl_atomic_load_relaxed(&m->bindings);
        for (size_t i = 0; i < jl_svec_len(table); i++) {
            jl_binding_t *b = (jl_binding_t*)jl_svecref(table, i);
            if ((void*)b == jl_nothing)
                break;
            jl_value_t *val = jl_get_binding_value_in_world(b, jl_atomic_load_relaxed(&jl_world_counter));
            // keep binding objects that are defined in the latest world and ...
            if (val &&
                // ... point to modules ...
                (jl_is_module(val) ||
                 // ... or point to __init__ methods ...
                 !strcmp(jl_symbol_name(b->globalref->name), "__init__") ||
                 // ... or point to Base functions accessed by the runtime
                 (m == jl_base_module && (!strcmp(jl_symbol_name(b->globalref->name), "wait") ||
                                          !strcmp(jl_symbol_name(b->globalref->name), "task_done_hook") ||
                                          !strcmp(jl_symbol_name(b->globalref->name), "_uv_hook_close"))))) {
                jl_queue_for_serialization(s, b);
            }
        }
    }
    else {
        jl_queue_for_serialization(s, jl_atomic_load_relaxed(&m->bindings));
        jl_queue_for_serialization(s, jl_atomic_load_relaxed(&m->bindingkeyset));
    }

    for (size_t i = 0; i < module_usings_length(m); i++) {
        jl_queue_for_serialization(s, module_usings_getmod(m, i));
    }

    if (jl_options.trim || jl_options.strip_ir) {
        record_field_change((jl_value_t*)m, (jl_value_t**)&m->usings_backedges, jl_nothing);
        record_field_change((jl_value_t*)m, (jl_value_t**)&m->scanned_methods, jl_nothing);
    }
    else {
        jl_queue_for_serialization(s, m->usings_backedges);
        jl_queue_for_serialization(s, m->scanned_methods);
    }
}

static int codeinst_may_be_runnable(jl_code_instance_t *ci, int incremental) {
    size_t max_world = jl_atomic_load_relaxed(&ci->max_world);
    if (max_world == ~(size_t)0)
        return 1;
    if (incremental)
        return 0;
    return jl_atomic_load_relaxed(&ci->min_world) <= jl_typeinf_world && jl_typeinf_world <= max_world;
}

static int should_store_source(jl_code_instance_t *ci, jl_value_t *inferred, int incremental, int has_native) JL_CANSAFEPOINT
{
    jl_method_instance_t *mi = jl_get_ci_mi(ci);
    jl_method_t *def = mi->def.method;
    int is_relocatable = !incremental || jl_is_code_info(inferred) ||
        (jl_is_string(inferred) && jl_string_len(inferred) > 0 && jl_string_data(inferred)[jl_string_len(inferred) - 1]);
    int may_discard_trees = !jl_get_type_infer_preserve_ir();
    if (!is_relocatable)
        return 0;
    if (def->source == NULL && def->generator == NULL)
        return 1; // don't delete code from optimized opaque closures that can't be reconstructed (and builtins)
    if (!may_discard_trees) // if allowed to delete
        return 1;
    if (!codeinst_may_be_runnable(ci, incremental)) // delete all code that cannot run
        return 0;
    if (jl_atomic_load_relaxed(&ci->invoke) == jl_fptr_const_return) // delete all code that just returns a constant
        return 0;
    if (jl_ir_inlining_cost(inferred) != UINT16_MAX) // don't delete inlineable code
        return 1;
    if (has_native) {
        if (ci->owner != jl_nothing && ci->owner != (jl_value_t*)jl_trim_sym) // don't delete code for external interpreters
            return 1;
        // delete the code now: if we thought it was worth keeping, it would have been converted to object code
        return effects_foldable(jl_atomic_load_relaxed(&ci->ipo_purity_bits)); // don't delete code we may want for irinterp
    }
    if (ci->owner != jl_nothing)
        return 1;
    return jl_isa_compileable_sig((jl_tupletype_t*)mi->specTypes, mi->sparam_vals, def);
}

// Whether the image being generated will drop the source of a non-inlineable
// CodeInstance of `def` with effects `ipo_effects`, cached by the native interpreter
// (a case of should_store_source that inference can decide).
JL_DLLEXPORT int jl_image_drops_source(jl_method_t *def, uint32_t ipo_effects)
{
    int has_native = jl_options.outputo || jl_options.outputbc || jl_options.outputunoptbc || jl_options.outputasm;
    if (!has_native || jl_get_type_infer_preserve_ir())
        return 0;
    if (def->source == NULL && def->generator == NULL)
        return 0;
    return !effects_foldable(ipo_effects);
}

// Anything that requires uniquing or fixing during deserialization needs to be "toplevel"
// in serialization (i.e., have its own entry in `serialization_order`). Consequently,
// objects that act as containers for other potentially-"problematic" objects must add such "children"
// to the queue.
// Most objects use preorder traversal. But things that need uniquing require postorder:
// you want to handle uniquing of `Dict{String,Float64}` before you tackle `Vector{Dict{String,Float64}}`.
// Uniquing is done in `serialization_order`, so the very first mention of such an object must
// be the "source" rather than merely a cross-reference.
static void jl_insert_into_serialization_queue(jl_serializer_state *s, jl_value_t *v, int recursive, int immediate) JL_CANSAFEPOINT JL_GC_DISABLED
{
    jl_datatype_t *t = (jl_datatype_t*)jl_typeof(v);
    jl_queue_for_serialization_(s, (jl_value_t*)t, 1, immediate);
    const jl_datatype_layout_t *layout = t->layout;

    if ((s->incremental || jl_options.trim) && jl_is_datatype(v)) {
        jl_datatype_t *dt = (jl_datatype_t*)v;
        jl_datatype_t *super = jl_atomic_load_relaxed(&dt->super);
        // leave an instantiation's super unset (unless it already points outside
        // the image): the loading process may hold its own copy with it unset (from
        // another image), and the loader cannot uniquify it in place. When enabled
        // (`STORE_TYPE_SUPERS`), it is stored on the side (`type_supers`), and the
        // loader publishes it once every type is cached, unless
        // `jl_datatype_compute_super` filled it on demand meanwhile. Otherwise that
        // computes it on first demand. A trimmed image drops it too, so that the
        // supertypes nothing else reaches are trimmed
        if (super != NULL && (!s->incremental || !jl_object_in_image((jl_value_t*)super)) &&
                (jl_value_t*)dt != jl_unwrap_unionall(dt->name->wrapper)) {
            record_field_change((jl_value_t*)dt, (jl_value_t**)&dt->super, NULL);
            if (s->type_supers) {
                jl_array_ptr_1d_push(s->type_supers, (jl_value_t*)dt);
                jl_array_ptr_1d_push(s->type_supers, (jl_value_t*)super);
            }
        }
    }

    if (!recursive)
        goto done_fields;

    if (s->incremental && jl_is_datatype(v) && immediate) {
        jl_datatype_t *dt = (jl_datatype_t*)v;
        // ensure all type parameters are recached
        jl_queue_for_serialization_(s, (jl_value_t*)dt->parameters, 1, 1);
#ifndef NDEBUG
        if (jl_is_datatype_singleton(dt) &&
            eyt_tree_is_in_range(&image_tree, (uintptr_t)dt->instance) &&
                jl_astaggedvalue(dt->instance)->bits.perm == 0) {
            jl_safe_printf("singleton instance with no perm bit: type %s.%s\n",
                           jl_symbol_name(dt->name->module->name),
                           jl_symbol_name(dt->name->name));
        }
#endif
        if (jl_is_datatype_singleton(dt) && needs_uniquing(dt->instance, s->query_cache)) {
            assert(jl_needs_serialization(s, dt->instance)); // should be true, since we visited dt
            // do not visit dt->instance for our template object as it leads to unwanted cycles here
            // (it may get serialized from elsewhere though)
            record_field_change((jl_value_t*)dt, &dt->instance, jl_nothing);
        }
        goto done_fields; // for now
    }
    if (jl_is_method_instance(v)) {
        jl_method_instance_t *mi = (jl_method_instance_t*)v;
        if (s->incremental) {
            jl_value_t *def = mi->def.value;
            if (needs_uniquing(v, s->query_cache)) {
                // we only need 3 specific fields of this (the rest are not used)
                jl_queue_for_serialization(s, mi->def.value);
                jl_queue_for_serialization(s, mi->specTypes);
                jl_queue_for_serialization(s, (jl_value_t*)mi->sparam_vals);
                goto done_fields;
            }
            else if (jl_is_method(def) && jl_object_in_image(def)) {
                // we only need 3 specific fields of this (the rest are restored afterward, if valid)
                // in particular, cache is repopulated by jl_mi_cache_insert for all foreign function,
                // so must not be present here
                record_field_change((jl_value_t*)mi, (jl_value_t**)&mi->cache, NULL);
            }
            else {
                assert(!needs_recaching(v, s->query_cache));
            }
            // Any back-edges will be re-validated and added by staticdata.jl, so
            // drop them from the image here
            record_field_change((jl_value_t*)mi, (jl_value_t**)&mi->backedges, NULL);
            // n.b. opaque closures cannot be inspected and relied upon like a
            // normal method since they can get improperly introduced by generated
            // functions, so if they appeared at all, we will probably serialize
            // them wrong and segfault. The jl_code_for_staged function should
            // prevent this from happening, so we do not need to detect that user
            // error now.
        }
        // Only the CodeInstances deliberately selected for the image caches
        // should be reachable through `cache`; jl_rewrite_mi_caches records the
        // chosen ordering for those MethodInstances. Any MethodInstance whose
        // cache was not rewritten gets an empty cache here, rather than leaking
        // whatever the live runtime cache happened to contain. Builtin functions
        // are an exception: their cache is not part of the collected ordering and
        // is not repopulated at load, so keep it. Builtin-like functions are
        //  recognized by their method having neither source nor a generator
        // (cf. the jl_is_builtinfunc computation).
        jl_value_t *midef = mi->def.value;
        int is_builtin = jl_is_method(midef) &&
            ((jl_method_t*)midef)->source == NULL &&
            ((jl_method_t*)midef)->generator == NULL;
        if (image_code && !is_builtin && !has_field_change((jl_value_t**)&mi->cache))
            record_field_change((jl_value_t*)mi, (jl_value_t**)&mi->cache, NULL);
        // don't recurse into all backedges memory (yet)
        // pruned once queueing is done
        jl_value_t *backedges = get_replaceable_field((jl_value_t**)&mi->backedges, 1);
        if (backedges) {
            assert(!jl_options.trim && !jl_options.strip_ir);
            if (jl_backedges_chained((jl_array_t*)backedges))
                backedges = (jl_value_t*)jl_flatten_backedges((jl_array_t*)backedges);
            backedges = copy_for_image(backedges);
            record_field_change((jl_value_t*)mi, (jl_value_t**)&mi->backedges, backedges);
            jl_queue_for_serialization_(s, (jl_value_t*)((jl_array_t*)backedges)->ref.mem, 0, 1);
            size_t i = 0, n = jl_array_nrows(backedges);
            while (i < n) {
                jl_value_t *invokeTypes;
                jl_code_instance_t *caller;
                i = get_next_edge((jl_array_t*)backedges, i, &invokeTypes, &caller);
                if (invokeTypes)
                    jl_queue_for_serialization(s, invokeTypes);
            }
        }
    }
    if (jl_is_binding(v)) {
        jl_binding_t *b = (jl_binding_t*)v;
        if (s->incremental && needs_uniquing(v, s->query_cache)) {
            jl_queue_for_serialization(s, b->globalref->mod);
            jl_queue_for_serialization(s, b->globalref->name);
            goto done_fields;
        }
        if (jl_options.trim || jl_options.strip_ir) {
            record_field_change((jl_value_t*)b, (jl_value_t**)&b->backedges, NULL);
        }
        else {
            // don't recurse into all backedges memory (yet)
            // pruned once queueing is done
            jl_value_t *backedges = get_replaceable_field((jl_value_t**)&b->backedges, 1);
            if (backedges) {
                backedges = copy_for_image(backedges);
                record_field_change((jl_value_t*)b, (jl_value_t**)&b->backedges, backedges);
                jl_queue_for_serialization_(s, (jl_value_t*)((jl_array_t*)backedges)->ref.mem, 0, 1);
                for (size_t i = 0, n = jl_array_nrows(backedges); i < n; i++) {
                    jl_value_t *b = jl_array_ptr_ref(backedges, i);
                    if (!jl_is_code_instance(b) && !jl_is_method_instance(b) && !jl_is_method(b)) // otherwise usually a Binding?
                        jl_queue_for_serialization(s, b);
                }
            }
        }
    }
    if (s->incremental && jl_is_binding_partition(v)) {
        // Drop binding partitions that have been replaced. Their world ages
        // are only meaningful in the current session. The worlds they refer to
        // will not exist after loading this image, so drop them from the chain.
        jl_binding_partition_t *bpart = (jl_binding_partition_t*)v;
        jl_value_t *next = (jl_value_t*)jl_atomic_load_relaxed(&bpart->next);
        while (next && jl_is_binding_partition(next) &&
               jl_atomic_load_relaxed(&((jl_binding_partition_t*)next)->max_world) != ~(size_t)0)
            next = (jl_value_t*)jl_atomic_load_relaxed(&((jl_binding_partition_t*)next)->next);
        record_field_change((jl_value_t*)bpart, (jl_value_t**)&bpart->next, next);
    }
    if (s->incremental && jl_is_globalref(v)) {
        jl_globalref_t *gr = (jl_globalref_t*)v;
        if (jl_object_in_image((jl_value_t*)gr->mod)) {
            record_field_change((jl_value_t*)gr, (jl_value_t**)&gr->binding, NULL);
        }
    }
    if (jl_is_typename(v)) {
        jl_typename_t *tn = (jl_typename_t*)v;
        defer_field_change((jl_value_t*)tn, (jl_value_t**)&tn->cache);
        defer_field_change((jl_value_t*)tn, (jl_value_t**)&tn->linearcache);
        if (s->incremental) {
            assert(!jl_object_in_image((jl_value_t*)tn->module));
            assert(!jl_object_in_image((jl_value_t*)tn->wrapper));
        }
    }
    if (jl_is_mtable(v)) {
        jl_methtable_t *mt = (jl_methtable_t*)v;
        // The contributor tags name this process's linkage blobs, so they are not saved
        record_field_change((jl_value_t*)mt, (jl_value_t**)&mt->contributors, jl_an_empty_memory_any);
        // Any back-edges will be re-validated and added by staticdata.jl, so
        // drop them from the image here
        if (s->incremental || jl_options.trim || jl_options.strip_ir) {
            record_field_change((jl_value_t*)mt, (jl_value_t**)&mt->backedges, jl_an_empty_memory_any);
        }
        else {
            // don't recurse into all backedges memory (yet)
            // pruned once queueing is done
            jl_genericmemory_t *allbackedges = (jl_genericmemory_t*)copy_for_image(
                get_replaceable_field((jl_value_t**)&mt->backedges, 1));
            record_field_change((jl_value_t*)mt, (jl_value_t**)&mt->backedges, (jl_value_t*)allbackedges);
            jl_queue_for_serialization_(s, (jl_value_t*)allbackedges, 0, 1);
            for (size_t i = 0, n = allbackedges->length; i < n; i += 2) {
                jl_value_t *tn = jl_genericmemory_ptr_ref(allbackedges, i);
                jl_queue_for_serialization(s, tn);
                jl_value_t *table = jl_genericmemory_ptr_ref(allbackedges, i + 1);
                if (table && table != jl_nothing) {
                    // per-typename eqtable of sig => callers
                    table = copy_for_image(table);
                    jl_genericmemory_ptr_set(allbackedges, i + 1, table);
                    jl_queue_for_serialization_(s, table, 0, 1);
                    for (size_t j = 0, m = ((jl_genericmemory_t*)table)->length; j < m; j += 2) {
                        jl_value_t *t = jl_genericmemory_ptr_ref(table, j);
                        jl_value_t *callers = jl_genericmemory_ptr_ref(table, j + 1);
                        if (callers == NULL)
                            continue;
                        assert(!jl_is_code_instance(t));
                        jl_queue_for_serialization(s, t);
                        // serialize the callers list without forcing the CodeInstances
                        // in it to be serialized (unreachable ones are pruned later)
                        callers = copy_for_image(callers);
                        jl_genericmemory_ptr_set(table, j + 1, callers);
                        jl_queue_for_serialization_(s, (jl_value_t*)((jl_array_t*)callers)->ref.mem, 0, 1);
                        jl_queue_for_serialization(s, callers);
                    }
                }
            }
        }
    }
    if (jl_is_code_instance(v)) {
        jl_code_instance_t *ci = (jl_code_instance_t*)v;
        jl_method_instance_t *mi = jl_get_ci_mi(ci);
        if (jl_options.strip_ir)
            record_field_change((jl_value_t*)ci, (jl_value_t**)&ci->edges, (jl_value_t*)jl_emptysvec);
        if (jl_options.strip_metadata)
            record_field_change((jl_value_t*)ci, (jl_value_t**)&ci->debuginfo, (jl_value_t*)jl_nulldebuginfo);
        if (s->incremental) {
            // make sure we don't serialize other reachable cache entries of foreign methods
            // Should this now be:
            // if (ci !in ci->defs->cache)
            //     record_field_change((jl_value_t*)ci, (jl_value_t**)&ci->next, NULL);
            // Why are we checking that the method/module this originates from is in_image?
            // and then disconnect this CI?
            if (jl_object_in_image((jl_value_t*)mi->def.value)) {
                // TODO: if (ci in ci->defs->cache)
                record_field_change((jl_value_t*)ci, (jl_value_t**)&ci->next, NULL);
            }
        }
        jl_value_t *inferred = jl_atomic_load_relaxed(&ci->inferred);
        if (inferred && inferred != jl_nothing && !jl_is_uint8(inferred)) { // disregard if there is nothing here to delete (e.g. builtins, unspecialized)
            jl_method_t *def = mi->def.method;
            if (jl_is_method(def)) { // don't delete toplevel code
                int discard = !should_store_source(ci, inferred, s->incremental, native_functions != NULL);
                // inference compresses the source that an image with native code stores (see jl_image_drops_source)
                assert(discard || !native_functions || !jl_is_code_info(inferred) || ci->owner != jl_nothing ||
                       (def->source == NULL && def->generator == NULL) || jl_get_type_infer_preserve_ir() ||
                       jl_ir_inlining_cost(inferred) != UINT16_MAX);
                if (discard) {
                    // keep only the inlining cost, so inference can later decide if it is worth getting the source back
                    if (jl_is_string(inferred) || jl_is_code_info(inferred))
                        inferred = jl_box_uint8(jl_encode_inlining_cost(jl_ir_inlining_cost(inferred)));
                    else
                        inferred = jl_nothing;
                    record_field_change((jl_value_t*)ci, (jl_value_t**)&ci->inferred, inferred);
                }
                else if (s->incremental && jl_is_string(inferred)) {
                    // New roots for external methods
                    if (jl_object_in_image((jl_value_t*)def)) {
                        void **pfound = ptrhash_bp(&s->method_roots_index, def);
                        if (*pfound == HT_NOTFOUND) {
                            *pfound = def;
                            size_t nwithkey = nroots_with_key(def, s->worklist_key);
                            if (nwithkey) {
                                jl_array_ptr_1d_push(s->method_roots_list, (jl_value_t*)def);
                                jl_array_t *newroots = jl_alloc_vec_any(nwithkey);
                                jl_array_ptr_1d_push(s->method_roots_list, (jl_value_t*)newroots);
                                rle_iter_state rootiter = rle_iter_init(0);
                                uint64_t *rletable = NULL;
                                size_t nblocks2 = 0;
                                size_t nroots = jl_array_nrows(def->roots);
                                size_t k = 0;
                                if (def->root_blocks) {
                                    rletable = jl_array_data(def->root_blocks, uint64_t);
                                    nblocks2 = jl_array_nrows(def->root_blocks);
                                }
                                while (rle_iter_increment(&rootiter, nroots, rletable, nblocks2)) {
                                    if (rootiter.key == s->worklist_key) {
                                        jl_value_t *newroot = jl_array_ptr_ref(def->roots, rootiter.i);
                                        jl_queue_for_serialization(s, newroot);
                                        jl_array_ptr_set(newroots, k++, newroot);
                                    }
                                }
                                assert(k == nwithkey);
                            }
                        }
                    }
                }
            }
        }
        if (jl_nulldebuginfo && jl_is_method(mi->def.method)) {
            // debuginfo is only used together with the inferred IR or the native code,
            // so there is no need to keep it if the image contains neither
            jl_value_t *src = get_replaceable_field((jl_value_t**)&ci->inferred, 1);
            if (!(src && (jl_is_string(src) || jl_is_code_info(src)))) {
                int32_t invokeptr_id = 0;
                int32_t specfptr_id = 0;
                if (native_functions)
                    jl_get_function_id(native_functions, ci, &invokeptr_id, &specfptr_id);
                if (invokeptr_id <= 0 && specfptr_id == 0)
                    record_field_change((jl_value_t*)ci, (jl_value_t**)&ci->debuginfo, (jl_value_t*)jl_nulldebuginfo);
            }
        }
    }

    if (immediate) // must be things that can be recursively handled, and valid as type parameters
        assert(jl_is_immutable(t) || jl_is_typevar(v) || jl_is_symbol(v) || jl_is_svec(v) ||
               jl_is_module(v));

    if (layout->npointers == 0) {
        // bitstypes do not require recursion
    }
    else if (jl_is_svec(v)) {
        size_t i, l = jl_svec_len(v);
        jl_value_t **data = jl_svec_data(v);
        for (i = 0; i < l; i++) {
            jl_queue_for_serialization_(s, data[i], 1, immediate);
        }
    }
    else if (jl_is_array(v)) {
        jl_array_t *ar = (jl_array_t*)v;
        jl_value_t *mem = get_replaceable_field((jl_value_t**)&ar->ref.mem, 1);
        jl_queue_for_serialization_(s, mem, 1, immediate);
    }
    else if (jl_is_genericmemory(v)) {
        jl_genericmemory_t *m = (jl_genericmemory_t*)v;
        const char *data = (const char*)m->ptr;
        if (jl_genericmemory_how(m) == JL_GENERICMEMORY_STRINGOWNED) {
            assert(jl_is_string(jl_genericmemory_data_owner_field(m)));
        }
        else if (layout->flags.arrayelem_isboxed) {
            size_t i, l = m->length;
            for (i = 0; i < l; i++) {
                jl_value_t *fld = get_replaceable_field(&((jl_value_t**)data)[i], 1);
                jl_queue_for_serialization_(s, fld, 1, immediate);
            }
        }
        else if (layout->first_ptr >= 0) {
            uint16_t elsz = layout->size;
            size_t i, l = m->length;
            size_t j, np = layout->npointers;
            for (i = 0; i < l; i++) {
                for (j = 0; j < np; j++) {
                    uint32_t ptr = jl_ptr_offset(t, j);
                    jl_value_t *fld = get_replaceable_field(&((jl_value_t**)data)[ptr], 1);
                    jl_queue_for_serialization_(s, fld, 1, immediate);
                }
                data += elsz;
            }
        }
    }
    else if (jl_is_module(v)) {
        jl_queue_module_for_serialization(s, (jl_module_t*)v);
    }
    else if (jl_is_cancel_source(v)) {
        // Write parents - child lists are reconstruct at load time.
        jl_cancel_source_t *cs = (jl_cancel_source_t*)v;
        jl_cancel_parent_link_t *links = jl_cancel_source_links(cs);
        for (size_t i = 0; i < cs->nparents; i++)
            jl_queue_for_serialization_(s, (jl_value_t*)links[i].parent, 1, immediate);
    }
    else if (jl_is_wait_entry(v)) {
        // Entirely transient wait state: the writer resets `task` and every
        // slot, so queue nothing - in particular not the live Task the
        // layout's field walk would otherwise pick up (mirroring the
        // cancel-source case above, which skips its transient
        // waiters_head/walk_lock).
    }
    else if (layout->nfields > 0) {
        if (jl_options.trim) {
            if (jl_is_method(v)) {
                jl_method_t *m = (jl_method_t *)v;
                defer_field_change((jl_value_t*)m, (jl_value_t**)&m->specializations);
                if (jl_is_svec(jl_atomic_load_relaxed(&m->specializations)))
                    defer_field_change((jl_value_t*)m, (jl_value_t**)&m->speckeyset);
            }
            else if (jl_is_mtable(v)) {
                jl_methtable_t *mt = (jl_methtable_t*)v;
                jl_methtable_t *newmt = (jl_methtable_t*)ptrhash_get(&new_methtables, mt);
                if (newmt != HT_NOTFOUND)
                    record_field_change((jl_value_t*)mt, (jl_value_t **)&mt->defs, (jl_value_t*)jl_atomic_load_relaxed(&newmt->defs));
                else
                    record_field_change((jl_value_t*)mt, (jl_value_t **)&mt->defs, jl_nothing);
            }
            else if (jl_is_mcache(v)) {
                jl_methcache_t *mc = (jl_methcache_t*)v;
                jl_value_t *cache = jl_atomic_load_relaxed(&mc->cache);
                if (!jl_typetagis(cache, jl_typemap_entry_type) || ((jl_typemap_entry_t*)cache)->sig != jl_tuple_type) { // aka Builtins (maybe sometimes OpaqueClosure too)
                    record_field_change((jl_value_t*)mc, (jl_value_t **)&mc->cache, jl_nothing);
                }
                record_field_change((jl_value_t*)mc, (jl_value_t **)&mc->leafcache, jl_an_empty_memory_any);
            }
            // TODO: prune any partitions and partition data that has been deleted in the current world
            //else if (jl_is_binding(v)) {
            //    jl_binding_t *b = (jl_binding_t*)v;
            //}
            //else if (jl_is_binding_partition(v)) {
            //    jl_binding_partition_t *bpart = (jl_binding_partition_t*)v;
            //}
        }
        char *data = (char*)jl_data_ptr(v);
        size_t i, np = layout->npointers;
        size_t fldidx = 1;
        for (i = 0; i < np; i++) {
            uint32_t ptr = jl_ptr_offset(t, i);
            size_t offset = jl_ptr_offset(t, i) * sizeof(jl_value_t*);
            while (offset >= (fldidx == layout->nfields ? jl_datatype_size(t) : jl_field_offset(t, fldidx)))
                fldidx++;
            int mutabl = !jl_field_isconst(t, fldidx - 1);
            jl_value_t *fld = get_replaceable_field(&((jl_value_t**)data)[ptr], mutabl);
            jl_queue_for_serialization_(s, fld, 1, immediate);
        }
    }

done_fields: ;

    // We've encountered an item we need to cache
    void **bp = ptrhash_bp(&serialization_order, v);
    assert(*bp == (void*)(uintptr_t)-2);
    arraylist_push(&serialization_queue, (void*) v);
    size_t idx = serialization_queue.len - 1;
    assert(serialization_queue.len < ((uintptr_t)1 << RELOC_TAG_OFFSET) && "too many items to serialize");
    *bp = to_seroder_entry(idx);

    // DataType is very unusual, in that the parameters need to be pre-order (handled
    // above), while the remaining fields are post-order
    if (s->incremental && jl_is_datatype(v) && immediate && recursive) {
        immediate = 0;
        char *data = (char*)jl_data_ptr(v);
        size_t i, np = layout->npointers;
        for (i = 0; i < np; i++) {
            uint32_t ptr = jl_ptr_offset(t, i);
            int mutabl = 1;
            jl_value_t *fld = get_replaceable_field(&((jl_value_t**)data)[ptr], mutabl);
            jl_queue_for_serialization_(s, fld, 1, immediate);
        }
    }
}


static void jl_queue_for_serialization_(jl_serializer_state *s, jl_value_t *v, int recursive, int immediate) JL_GC_DISABLED
{
    if (!jl_needs_serialization(s, v))
        return;
    jl_value_t *replacement = (jl_value_t*)ptrhash_get(&object_replace, v);
    if (replacement != HT_NOTFOUND) {
        jl_queue_for_serialization_(s, replacement, recursive, immediate);
        return;
    }

    jl_datatype_t *t = (jl_datatype_t*)jl_typeof(v);
    // check early from errors, so we have a little bit of contextual state for debugging them
    if (t == jl_task_type) {
        jl_error("Task cannot be serialized");
    }
    if (s->incremental && needs_uniquing(v, s->query_cache) && t == jl_binding_type) {
        jl_binding_t *b = (jl_binding_t*)v;
        if (b->globalref == NULL)
            jl_error("Binding cannot be serialized"); // no way (currently) to recover its identity
    }
    if (jl_is_foreign_type(t) == 1) {
        jl_error("Cannot serialize instances of foreign datatypes");
    }
    if (dedup_by_content(v, t)) {
        jl_value_t *dup = jl_idset_get(content_dedup_list, content_dedup_keyset, v);
        if (dup == NULL) {
            ssize_t idx;
            content_dedup_list = jl_idset_put_key(content_dedup_list, v, &content_dedup_max, &idx);
            content_dedup_keyset = jl_idset_put_idx(content_dedup_list, content_dedup_keyset, idx);
        }
        else if (dup != v) {
            // an egal object is already queued: _backref_id redirects references to it;
            // continue with it so a later immediate request still promotes it
            v = dup;
        }
    }

    // Items that require postorder traversal must visit their children prior to insertion into
    // the worklist/serialization_order (and also before their first use)
    if (s->incremental && !immediate) {
        if (jl_is_datatype(v) && needs_uniquing(v, s->query_cache))
            immediate = 1;
        if (jl_is_datatype_singleton((jl_datatype_t*)t) && needs_uniquing(v, s->query_cache))
            immediate = 1;
    }

    void **bp = ptrhash_bp(&serialization_order, v);
    assert(!immediate || *bp != (void*)(uintptr_t)-2);
    if (*bp == HT_NOTFOUND)
        *bp = (void*)(uintptr_t)-1; // now enqueued
    else if (!s->incremental || !immediate || !recursive || *bp != (void*)(uintptr_t)-1)
        return;

    if (immediate) {
        *bp = (void*)(uintptr_t)-2; // now immediate
        jl_insert_into_serialization_queue(s, v, recursive, immediate);
    }
    else {
        arraylist_push(&object_worklist, (void*)v);
    }
}

// Do a pre-order traversal of the to-serialize worklist, in the identical order
// to the calls to jl_queue_for_serialization would occur in a purely recursive
// implementation, but without potentially running out of stack.
static void jl_serialize_reachable(jl_serializer_state *s) JL_CANSAFEPOINT JL_GC_DISABLED
{
    size_t i, prevlen = 0;
    while (object_worklist.len) {
        // reverse!(object_worklist.items, prevlen:end);
        // prevlen is the index of the first new object
        size_t mid = prevlen + (object_worklist.len - prevlen) / 2;
        for (i = prevlen; i < mid; i++) {
            size_t j = object_worklist.len - i + prevlen - 1;
            void *tmp = object_worklist.items[i];
            object_worklist.items[i] = object_worklist.items[j];
            object_worklist.items[j] = tmp;
        }
        prevlen = --object_worklist.len;
        jl_value_t *v = (jl_value_t*)object_worklist.items[prevlen];
        void **bp = ptrhash_bp(&serialization_order, (void*)v);
        assert(*bp != HT_NOTFOUND && *bp != (void*)(uintptr_t)-2);
        if (*bp == (void*)(uintptr_t)-1) { // might have been eagerly handled for post-order while in the lazy pre-order queue
            *bp = (void*)(uintptr_t)-2;
            jl_insert_into_serialization_queue(s, v, 1, 0);
        }
        else {
            assert(s->incremental);
        }
    }
}

static void ios_ensureroom(ios_t *s, size_t newsize) JL_NOTSAFEPOINT
{
    size_t prevsize = s->size;
    if (prevsize < newsize) {
        ios_trunc(s, newsize);
        assert(s->size == newsize);
        memset(&s->buf[prevsize], 0, newsize - prevsize);
    }
}

static void write_padding(ios_t *s, size_t nb) JL_NOTSAFEPOINT
{
    static const char zeros[16] = {0};
    while (nb > 16) {
        ios_write(s, zeros, 16);
        nb -= 16;
    }
    if (nb != 0)
        ios_write(s, zeros, nb);
}

static void write_pointer(ios_t *s) JL_NOTSAFEPOINT
{
    assert((ios_pos(s) & (sizeof(void*) - 1)) == 0 && "stream misaligned for writing a word-sized value");
    write_uint(s, 0);
}

// Records the buildid holding `v` and returns the tagged offset within the corresponding image
static uintptr_t add_external_linkage(jl_serializer_state *s, jl_value_t *v, jl_array_t *link_ids) JL_CANSAFEPOINT JL_GC_DISABLED
{
    image_metadata_t *meta = external_blob_metadata(v);
    if (meta) {
        size_t i = meta->idx;
        // We found the sysimg/pkg that this item links against
        // Compute the relocation code
        size_t offset = (uintptr_t)v - meta->base;
        assert((offset % SYS_EXTERNAL_LINK_UNIT) == 0);
        offset /= SYS_EXTERNAL_LINK_UNIT;
        assert(n_linkage_blobs() == jl_array_nrows(s->buildid_depmods_idxs));
        size_t depsidx = jl_array_data(s->buildid_depmods_idxs, uint32_t)[i]; // map from build_id_idx -> deps_idx
        assert(depsidx < INT32_MAX);
        if (depsidx < ((uintptr_t)1 << (RELOC_TAG_OFFSET - DEPS_IDX_OFFSET)) && offset < ((uintptr_t)1 << DEPS_IDX_OFFSET))
            // if it fits in a SysimageLinkage type, use that representation
            return ((uintptr_t)SysimageLinkage << RELOC_TAG_OFFSET) + ((uintptr_t)depsidx << DEPS_IDX_OFFSET) + offset;
        // otherwise, we store the image key in `link_ids`
        assert(link_ids && jl_is_array(link_ids));
        jl_array_grow_end(link_ids, 1);
        uint32_t *link_id_data  = jl_array_data(link_ids, uint32_t);  // wait until after the `grow`
        link_id_data[jl_array_nrows(link_ids) - 1] = depsidx;
        assert(offset < ((uintptr_t)1 << RELOC_TAG_OFFSET) && "offset to external image too large");
        return ((uintptr_t)ExternalLinkage << RELOC_TAG_OFFSET) + offset;
    }
    return 0;
}

// Return the integer `id` for `v`. Generically this is looked up in `serialization_order`,
// but symbols, small integers, and a couple of special items (`nothing` and the root Task)
// have special handling.
#define backref_id(s, v, link_ids) _backref_id(s, (jl_value_t*)(v), link_ids)
static uintptr_t _backref_id(jl_serializer_state *s, jl_value_t *v, jl_array_t *link_ids) JL_GC_DISABLED JL_CANSAFEPOINT
{
    assert(v != NULL && "cannot get backref to NULL object");
    if (jl_is_symbol(v)) {
        void **pidx = ptrhash_bp(&symbol_table, v);
        void *idx = *pidx;
        if (idx == HT_NOTFOUND) {
            size_t l = strlen(jl_symbol_name((jl_sym_t*)v));
            write_uint32(s->symbols, l);
            ios_write(s->symbols, jl_symbol_name((jl_sym_t*)v), l + 1);
            size_t offset = ++nsym_tag;
            assert(offset < ((uintptr_t)1 << RELOC_TAG_OFFSET) && "too many symbols");
            idx = to_seroder_entry(offset - 1);
            *pidx = idx;
        }
        return ((uintptr_t)SymbolRef << RELOC_TAG_OFFSET) + from_seroder_entry(idx);
    }
    else if (v == (jl_value_t*)s->ptls->root_task) {
        return (uintptr_t)TagRef << RELOC_TAG_OFFSET;
    }
    else if (v == jl_nothing) {
        return ((uintptr_t)TagRef << RELOC_TAG_OFFSET) + 1;
    }
    else if (jl_typetagis(v, jl_int64_tag << 4)) {
        int64_t i64 = *(int64_t*)v + NBOX_C / 2;
        if ((uint64_t)i64 < NBOX_C)
            return ((uintptr_t)TagRef << RELOC_TAG_OFFSET) + i64 + 2;
    }
    else if (jl_typetagis(v, jl_int32_tag << 4)) {
        int32_t i32 = *(int32_t*)v + NBOX_C / 2;
        if ((uint32_t)i32 < NBOX_C)
            return ((uintptr_t)TagRef << RELOC_TAG_OFFSET) + i32 + 2 + NBOX_C;
    }
    else if (jl_typetagis(v, jl_uint8_tag << 4)) {
        uint8_t u8 = *(uint8_t*)v;
        return ((uintptr_t)TagRef << RELOC_TAG_OFFSET) + u8 + 2 + NBOX_C + NBOX_C;
    }
    if (s->incremental && jl_object_in_image(v)) {
        assert(link_ids);
        uintptr_t item = add_external_linkage(s, v, link_ids);
        assert(item && "no external linkage identified");
        return item;
    }
    void *idx = ptrhash_get(&serialization_order, v);
    if (idx == HT_NOTFOUND) {
        jl_value_t *replacement = (jl_value_t*)ptrhash_get(&object_replace, v);
        if (replacement != HT_NOTFOUND)
            return _backref_id(s, replacement, link_ids);
    }
    if (idx == HT_NOTFOUND && dedup_by_content(v, (jl_datatype_t*)jl_typeof(v))) {
        jl_value_t *dup = jl_idset_get(content_dedup_list, content_dedup_keyset, v);
        if (dup != NULL)
            idx = ptrhash_get(&serialization_order, dup);
    }
    if (idx == HT_NOTFOUND) {
        jl_(jl_typeof(v));
        jl_(v);
    }
    assert(idx != HT_NOTFOUND && "object missed during jl_queue_for_serialization pass");
    assert(idx != (void*)(uintptr_t)-1 && "object missed during jl_insert_into_serialization_queue pass");
    assert(idx != (void*)(uintptr_t)-2 && "object missed during jl_insert_into_serialization_queue pass");
    return ((uintptr_t)DataRef << RELOC_TAG_OFFSET) + from_seroder_entry(idx);
}


static void record_uniquing(jl_serializer_state *s, jl_value_t *fld, uintptr_t offset) JL_NOTSAFEPOINT
{
    if (s->incremental && jl_needs_serialization(s, fld) && needs_uniquing(fld, s->query_cache)) {
        if (jl_is_datatype(fld) || jl_is_datatype_singleton((jl_datatype_t*)jl_typeof(fld)))
            arraylist_push(&s->uniquing_types, (void*)(uintptr_t)offset);
        else if (jl_is_method_instance(fld) || jl_is_binding(fld))
            arraylist_push(&s->uniquing_objs, (void*)(uintptr_t)offset);
        else
            assert(0 && "unknown object type with needs_uniquing set");
    }
}

// Save blank space in stream `s` for a pointer `fld`, storing both location and target
// in `relocs_list`.
static void write_pointerfield(jl_serializer_state *s, jl_value_t *fld) JL_CANSAFEPOINT JL_GC_DISABLED
{
    if (fld != NULL) {
        arraylist_push(&s->relocs_list, (void*)(uintptr_t)ios_pos(s->s));
        arraylist_push(&s->relocs_list, (void*)backref_id(s, fld, s->link_ids_relocs));
        record_uniquing(s, fld, ios_pos(s->s));
    }
    write_pointer(s->s);
}

// Save blank space in stream `s` for a pointer `fld`, storing both location and target
// in `gctags_list`.
static void write_gctaggedfield(jl_serializer_state *s, jl_datatype_t *ref) JL_CANSAFEPOINT JL_GC_DISABLED
{
    // jl_printf(JL_STDOUT, "gctaggedfield: position %p, value 0x%lx\n", (void*)(uintptr_t)ios_pos(s->s), ref);
    arraylist_push(&s->gctags_list, (void*)(uintptr_t)ios_pos(s->s));
    arraylist_push(&s->gctags_list, (void*)backref_id(s, ref, s->link_ids_gctags));
    write_pointer(s->s);
}


// Special handling from `jl_write_values` for modules
static void jl_write_module(jl_serializer_state *s, uintptr_t item, jl_module_t *m) JL_CANSAFEPOINT JL_GC_DISABLED
{
    size_t reloc_offset = ios_pos(s->s);
    size_t tot = sizeof(jl_module_t);
    ios_write(s->s, (char*)m, tot);     // raw memory dump of the `jl_module_t` structure
    // will need to recreate the binding table for this
    arraylist_push(&s->fixup_objs, (void*)reloc_offset);

    // Handle the fields requiring special attention
    jl_module_t *newm = (jl_module_t*)&s->s->buf[reloc_offset];
    newm->name = NULL;
    arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_module_t, name)));
    arraylist_push(&s->relocs_list, (void*)backref_id(s, m->name, s->link_ids_relocs));
    newm->parent = NULL;
    arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_module_t, parent)));
    arraylist_push(&s->relocs_list, (void*)backref_id(s, m->parent, s->link_ids_relocs));
    jl_atomic_store_relaxed(&newm->bindings, NULL);
    arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_module_t, bindings)));
    arraylist_push(&s->relocs_list, (void*)backref_id(s, get_replaceable_field((jl_value_t**)&m->bindings, 1), s->link_ids_relocs));
    jl_atomic_store_relaxed(&newm->bindingkeyset, NULL);
    arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_module_t, bindingkeyset)));
    arraylist_push(&s->relocs_list, (void*)backref_id(s, get_replaceable_field((jl_value_t**)&m->bindingkeyset, 1), s->link_ids_relocs));
    newm->file = NULL;
    arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_module_t, file)));
    arraylist_push(&s->relocs_list, (void*)backref_id(s, jl_options.strip_metadata ? jl_empty_sym : m->file , s->link_ids_relocs));
    if (jl_options.strip_metadata)
        newm->line = 0;
    newm->usings_backedges = NULL;
    arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_module_t, usings_backedges)));
    arraylist_push(&s->relocs_list, (void*)backref_id(s, get_replaceable_field(&m->usings_backedges, 1), s->link_ids_relocs));
    newm->scanned_methods = NULL;
    arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_module_t, scanned_methods)));
    arraylist_push(&s->relocs_list, (void*)backref_id(s, get_replaceable_field(&m->scanned_methods, 1), s->link_ids_relocs));

    // After reload, everything that has happened in this process happened semantically at
    // (for .incremental) or before jl_require_world, so reset this flag.
    jl_atomic_store_relaxed(&newm->export_set_changed_since_require_world, 0);

    // write out the usings list
    memset(&newm->usings._space, 0, sizeof(newm->usings._space));
    if (m->usings.items == &m->usings._space[0]) {
        newm->usings.items = &newm->usings._space[0];
        // Push these relocations here, to keep them in order. This pairs with the `newm->usings.items = ` below.
        arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_module_t, usings.items)));
        arraylist_push(&s->relocs_list, (void*)(((uintptr_t)DataRef << RELOC_TAG_OFFSET) + item));
        size_t i;
        for (i = 0; i < module_usings_length(m); i++) {
            struct _jl_module_using *newm_data = module_usings_getidx(newm, i);
            struct _jl_module_using *data = module_usings_getidx(m, i);
            // TODO: Remove dead entries
            newm_data->min_world = data->min_world;
            newm_data->max_world = data->max_world;
            newm_data->flags = data->flags;
            if (s->incremental) {
                if (data->max_world != ~(size_t)0)
                    newm_data->max_world = 0;
                newm_data->min_world = jl_require_world;
            }
            arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_module_t, usings._space[4*i])));
            arraylist_push(&s->relocs_list, (void*)backref_id(s, data->mod, s->link_ids_relocs));
        }
        newm->usings.items = (void**)offsetof(jl_module_t, usings._space);
    }
    else {
        newm->usings.items = (void**)tot;
        arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_module_t, usings.items)));
        arraylist_push(&s->relocs_list, (void*)(((uintptr_t)DataRef << RELOC_TAG_OFFSET) + item));
        newm = NULL; // `write_*(s->s)` below may invalidate `newm`, so defensively set it to NULL
        size_t i;
        for (i = 0; i < module_usings_length(m); i++) {
            struct _jl_module_using *data = module_usings_getidx(m, i);
            write_pointerfield(s, (jl_value_t*)data->mod);
            if (s->incremental) {
                // TODO: Drop dead ones entirely?
                write_uint(s->s, jl_require_world);
                write_uint(s->s, data->max_world == ~(size_t)0 ? ~(size_t)0 : 1);
            } else {
                write_uint(s->s, data->min_world);
                write_uint(s->s, data->max_world);
            }
            write_uint(s->s, data->flags);
            static_assert(sizeof(struct _jl_module_using) == 4*sizeof(void*), "_jl_module_using mismatch");
            tot += sizeof(struct _jl_module_using);
        }
        for (; i < module_usings_max(m); i++) {
            write_pointer(s->s);
            write_uint(s->s, 0);
            write_uint(s->s, 0);
            write_uint(s->s, 0);
            tot += sizeof(struct _jl_module_using);
        }
    }
    assert(ios_pos(s->s) - reloc_offset == tot);
}

static void record_memoryref(jl_serializer_state *s, size_t reloc_offset, jl_genericmemoryref_t ref) {
    ios_t *f = s->s;
    // make some header modifications in-place
    jl_genericmemoryref_t *newref = (jl_genericmemoryref_t*)&f->buf[reloc_offset];
    const jl_datatype_layout_t *layout = ((jl_datatype_t*)jl_typetagof(ref.mem))->layout;
    if (!layout->flags.arrayelem_isunion && layout->size != 0) {
        newref->ptr_or_offset = (void*)((char*)ref.ptr_or_offset - (char*)ref.mem->ptr); // relocation offset (bytes)
        arraylist_push(&s->memref_list, (void*)reloc_offset); // relocation location
        arraylist_push(&s->memref_list, NULL); // relocation target (ignored)
    }
}

static void record_memoryrefs_inside(jl_serializer_state *s, jl_datatype_t *t, size_t reloc_offset, const char *data)
{
    assert(jl_is_datatype(t));
    size_t i, nf = jl_datatype_nfields(t);
    for (i = 0; i < nf; i++) {
        size_t offset = jl_field_offset(t, i);
        if (jl_field_isptr(t, i))
            continue;
        jl_value_t *ft = jl_field_type_concrete(t, i);
        if (jl_is_uniontype(ft))
            continue;
        // a `Type{Union{}}` field is laid out as the singleton `typeof(Union{})`,
        // so normalize it before recursing (it is otherwise a non-`DataType` kind)
        ft = normalize_typeofbottom_layout_alias(ft);
        if (jl_is_genericmemoryref_type(ft))
            record_memoryref(s, reloc_offset + offset, *(jl_genericmemoryref_t*)(data + offset));
        else
            record_memoryrefs_inside(s, (jl_datatype_t*)ft, reloc_offset + offset, data + offset);
    }
}

static void record_gvars(jl_serializer_state *s, arraylist_t *globals) JL_CANSAFEPOINT JL_GC_DISABLED
{
    for (size_t i = 0; i < globals->len; i++)
        jl_queue_for_serialization(s, globals->items[i]);
}

static void record_external_fns(jl_serializer_state *s, arraylist_t *external_fns) JL_NOTSAFEPOINT
{
    if (!s->incremental) {
        assert(external_fns->len == 0);
        (void) external_fns;
        return;
    }

    // We could call jl_queue_for_serialization here, but that should
    // always be a no-op.
#ifndef JL_NDEBUG
    for (size_t i = 0; i < external_fns->len; i++) {
        jl_code_instance_t *ci = (jl_code_instance_t*)external_fns->items[i];
        assert(jl_atomic_load_relaxed(&ci->flags) & JL_CI_FLAGS_FROM_IMAGE);
    }
#endif
}

jl_value_t *jl_find_ptr = NULL;
// The main function for serializing all the items queued in `serialization_order`
// (They are also stored in `serialization_queue` which is order-preserving, unlike the hash table used
//  for `serialization_order`).
static void jl_write_values(jl_serializer_state *s) JL_CANSAFEPOINT JL_GC_DISABLED
{
    size_t l = serialization_queue.len;

    arraylist_new(&layout_table, 0);
    arraylist_grow(&layout_table, l * 2);
    memset(layout_table.items, 0, l * 2 * sizeof(void*));

    // Serialize all entries
    for (size_t item = 0; item < l; item++) {
        jl_value_t *v = (jl_value_t*)serialization_queue.items[item];           // the object
        JL_GC_PROMISE_ROOTED(v);
        assert(!(s->incremental && jl_object_in_image(v)));
        jl_datatype_t *t = (jl_datatype_t*)jl_typeof(v);
        assert((!jl_is_datatype_singleton(t) || t->instance == v) && "detected singleton construction corruption");
        int mutabl = t->name->mutabl;
        ios_t *f = s->s;
        if (t->smalltag) {
            if (t->layout->npointers == 0 || t == jl_string_type) {
                if (jl_datatype_nfields(t) == 0 || mutabl == 0 || t == jl_string_type) {
                    f = s->const_data;
                }
            }
        }

        // realign stream to expected gc alignment (16 bytes) after tag
        uintptr_t skip_header_pos = ios_pos(f) + sizeof(jl_taggedvalue_t);
        uintptr_t object_id_expected = mutabl &&
                 t != jl_datatype_type &&
                 t != jl_typename_type &&
                 t != jl_string_type &&
                 t != jl_simplevector_type &&
                 t != jl_module_type;
        if (object_id_expected)
            skip_header_pos += sizeof(size_t);
        write_padding(f, LLT_ALIGN(skip_header_pos, 16) - skip_header_pos);

        // write header
        if (object_id_expected)
            write_uint(f, jl_object_id(v));
        if (s->incremental && jl_needs_serialization(s, (jl_value_t*)t) && needs_uniquing((jl_value_t*)t, s->query_cache))
            arraylist_push(&s->uniquing_types, (void*)(uintptr_t)(ios_pos(f)|1));
        if (f == s->const_data)
            write_uint(s->const_data, ((uintptr_t)t->smalltag << 4) | GC_PERM_BITS);
        else
            write_gctaggedfield(s, t);
        size_t reloc_offset = ios_pos(f);
        assert(item < layout_table.len && layout_table.items[item] == NULL);
        layout_table.items[item] = (void*)(reloc_offset | (f == s->const_data)); // store the inverse mapping of `serialization_order` (`id` => object-as-streampos)

        if (s->incremental) {
            if (needs_uniquing(v, s->query_cache)) {
                if (jl_is_binding(v)) {
                    jl_binding_t *b = (jl_binding_t*)v;
                    write_pointerfield(s, (jl_value_t*)b->globalref->mod);
                    write_pointerfield(s, (jl_value_t*)b->globalref->name);
                    continue;
                }
                else if (jl_is_method_instance(v)) {
                    assert(f == s->s);
                    jl_method_instance_t *mi = (jl_method_instance_t*)v;
                    write_pointerfield(s, mi->def.value);
                    write_pointerfield(s, mi->specTypes);
                    write_pointerfield(s, (jl_value_t*)mi->sparam_vals);
                    continue;
                }
                else {
                    assert((jl_is_datatype(v) || jl_is_datatype_singleton(t)) && "unreachable");
                }
            }
            else if (needs_recaching(v, s->query_cache)) {
                arraylist_push(jl_is_datatype(v) ? &s->fixup_types : &s->fixup_objs, (void*)reloc_offset);
            }
        }

        // write data
        if (jl_is_array(v)) {
            assert(f == s->s);
            // Internal data for types in julia.h with `jl_array_t` field(s)
            jl_array_t *ar = (jl_array_t*)v;
            // copy header
            size_t headersize = sizeof(jl_array_t) + jl_array_ndims(ar)*sizeof(size_t);
            ios_write(f, (char*)v, headersize);
            // make some header modifications in-place
            jl_array_t *newa = (jl_array_t*)&f->buf[reloc_offset];
            newa->ref.mem = NULL; // relocation offset
            arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_array_t, ref.mem))); // relocation location
            jl_value_t *mem = get_replaceable_field((jl_value_t**)&ar->ref.mem, 1);
            arraylist_push(&s->relocs_list, (void*)backref_id(s, mem, s->link_ids_relocs)); // relocation target
            record_memoryref(s, reloc_offset + offsetof(jl_array_t, ref), ar->ref);
        }
        else if (jl_is_genericmemory(v)) {
            assert(f == s->s);
            // Internal data for types in julia.h with `jl_genericmemory_t` field(s)
            jl_genericmemory_t *m = (jl_genericmemory_t*)v;
            const jl_datatype_layout_t *layout = t->layout;
            size_t len = m->length;
            jl_array_t *trimmed = (jl_array_t*)ptrhash_get(&memory_trims, m);
            if (trimmed != HT_NOTFOUND)
                len = jl_array_nrows(trimmed);
            // if (jl_genericmemory_how(m) == JL_GENERICMEMORY_STRINGOWNED) {
            //     jl_value_t *owner = jl_genericmemory_data_owner_field(m);
            //     write_uint(f, len);
            //     write_pointerfield(s, owner);
            //     write_pointerfield(s, owner);
            //     jl_genericmemory_t *new_mem = (jl_genericmemory_t*)&f->buf[reloc_offset];
            //     assert(new_mem->ptr == NULL);
            //     new_mem->ptr = (void*)((char*)m->ptr - (char*)owner); // relocation offset
            // }
            // else
            {
                size_t datasize = len * layout->size;
                size_t tot = datasize;
                int isbitsunion = layout->flags.arrayelem_isunion;
                if (isbitsunion)
                    tot += len;
                size_t headersize = sizeof(jl_genericmemory_t);
                // copy header
                ios_write(f, (char*)v, headersize);
                ((jl_genericmemory_t*)&f->buf[reloc_offset])->length = len;
                // write data
                if (!layout->flags.arrayelem_isboxed && layout->first_ptr < 0) {
                    // set owner to NULL
                    write_pointer(f);
                    // Non-pointer eltypes get encoded in the const_data section
                    size_t alignment_amt = JL_SMALL_BYTE_ALIGNMENT;
                    if (tot >= ARRAY_CACHE_ALIGN_THRESHOLD)
                        alignment_amt = JL_CACHE_BYTE_ALIGNMENT;
                    uintptr_t data = LLT_ALIGN(ios_pos(s->const_data), alignment_amt);
                    write_padding(s->const_data, data - ios_pos(s->const_data));
                    // write data and relocations
                    jl_genericmemory_t *new_mem = (jl_genericmemory_t*)&f->buf[reloc_offset];
                    new_mem->ptr = NULL; // relocation offset
                    data /= sizeof(void*);
                    assert(data < ((uintptr_t)1 << RELOC_TAG_OFFSET) && "offset to constant data too large");
                    arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_genericmemory_t, ptr))); // relocation location
                    arraylist_push(&s->relocs_list, (void*)(((uintptr_t)ConstDataRef << RELOC_TAG_OFFSET) + data)); // relocation target
                    jl_value_t *et = jl_tparam1(t);
                    if (jl_is_cpointer_type(et)) {
                        // reset Ptr fields to C_NULL (but keep MAP_FAILED / INVALID_HANDLE)
                        const intptr_t *data = (const intptr_t*)m->ptr;
                        size_t i;
                        for (i = 0; i < len; i++) {
                            if (data[i] != -1)
                                write_pointer(s->const_data);
                            else
                                ios_write(s->const_data, (char*)&data[i], sizeof(data[i]));
                        }
                    }
                    else {
                        if (isbitsunion) {
                            ios_write(s->const_data, (char*)m->ptr, datasize);
                            ios_write(s->const_data, jl_genericmemory_typetagdata(m), len);
                        }
                        else {
                            ios_write(s->const_data, (char*)m->ptr, tot);
                        }
                    }
                    if (len == 0) { // TODO: should we have a zero-page, instead of writing each type's fragment separately?
                        write_padding(s->const_data, layout->size ? layout->size : isbitsunion);
                    }
                    else if (jl_genericmemory_how(m) == JL_GENERICMEMORY_STRINGOWNED) {
                        assert(jl_is_string(jl_genericmemory_data_owner_field(m)));
                        write_padding(s->const_data, 1);
                    }
                }
                else {
                    // Pointer eltypes are encoded in the mutable data section
                    headersize = LLT_ALIGN(headersize, JL_SMALL_BYTE_ALIGNMENT);
                    size_t data = LLT_ALIGN(ios_pos(f), JL_SMALL_BYTE_ALIGNMENT);
                    write_padding(f, data - ios_pos(f));
                    assert(reloc_offset + headersize == ios_pos(f));
                    jl_genericmemory_t *new_mem = (jl_genericmemory_t*)&f->buf[reloc_offset];
                    new_mem->ptr = (void*)headersize; // relocation offset
                    arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_genericmemory_t, ptr))); // relocation location
                    arraylist_push(&s->relocs_list, (void*)(((uintptr_t)DataRef << RELOC_TAG_OFFSET) + item)); // relocation target
                    if (!layout->flags.arrayelem_isboxed) {
                        // copy all of the data first
                        const char *data = (const char*)m->ptr;
                        ios_write(f, data, datasize);
                        // the rewrite all of the embedded pointers to null+relocation
                        uint16_t elsz = layout->size;
                        size_t j, np = layout->first_ptr < 0 ? 0 : layout->npointers;
                        size_t i;
                        for (i = 0; i < len; i++) {
                            for (j = 0; j < np; j++) {
                                size_t offset = i * elsz + jl_ptr_offset(t, j) * sizeof(jl_value_t*);
                                jl_value_t *fld = get_replaceable_field((jl_value_t**)&data[offset], 1);
                                size_t fld_pos = reloc_offset + headersize + offset;
                                if (fld != NULL) {
                                    arraylist_push(&s->relocs_list, (void*)(uintptr_t)fld_pos); // relocation location
                                    arraylist_push(&s->relocs_list, (void*)backref_id(s, fld, s->link_ids_relocs)); // relocation target
                                    record_uniquing(s, fld, fld_pos);
                                }
                                memset(&f->buf[fld_pos], 0, sizeof(fld)); // relocation offset (none)
                            }
                        }
                    }
                    else {
                        jl_value_t **data = (jl_value_t**)m->ptr;
                        size_t i;
                        for (i = 0; i < len; i++) {
                            jl_value_t *e = get_replaceable_field(&data[i], 1);
                            write_pointerfield(s, e);
                        }
                    }
                }
            }
        }
        else if (jl_typeis(v, jl_module_type)) {
            assert(f == s->s);
            jl_write_module(s, item, (jl_module_t*)v);
        }
        else if (jl_typetagis(v, jl_task_tag << 4)) {
            abort(); // unreachable
        }
        else if (jl_is_svec(v)) {
            assert(f == s->s);
            ios_write(f, (char*)v, sizeof(void*));
            size_t ii, l = jl_svec_len(v);
            assert(l > 0 || (jl_svec_t*)v == jl_emptysvec);
            for (ii = 0; ii < l; ii++) {
                write_pointerfield(s, jl_svecref(v, ii));
            }
        }
        else if (jl_is_string(v)) {
            ios_write(f, (char*)v, sizeof(void*) + jl_string_len(v));
            write_uint8(f, '\0'); // null-terminated strings for easier C-compatibility
        }
        else if (jl_is_cancel_source(v)) {
            // Variable-sized. Store parents, reset children (reconstructed on load).
            assert(f == s->s);
            jl_cancel_source_t *cs = (jl_cancel_source_t*)v;
            write_pointerfield(s, jl_nothing); // child_head (weak; reset)
            write_pointerfield(s, jl_nothing); // waiters_head (transient; reset)
            write_pointerfield(s, jl_nothing); // walk_lock (transient; reset)
            write_uint8(f, jl_atomic_load_relaxed(&cs->state));
            write_padding(f, offsetof(jl_cancel_source_t, nparents) - 3 * sizeof(void*) - sizeof(uint8_t));
            ios_write(f, (char*)&cs->nparents, sizeof(uint16_t));
            write_padding(f, sizeof(jl_cancel_source_t) - offsetof(jl_cancel_source_t, nparents) - sizeof(uint16_t)); // incl. dead_count + reg_count (transient; reset)
            jl_cancel_parent_link_t *links = jl_cancel_source_links(cs);
            for (size_t i = 0; i < cs->nparents; i++) {
                write_pointerfield(s, (jl_value_t*)links[i].parent);
                write_pointerfield(s, jl_nothing); // next (weak; reset)
                write_pointer(f);                  // pprev (reset; set by relink)
            }
            // relink under the parents on load
            arraylist_push(&s->fixup_objs, (void*)reloc_offset);
        }
        else if (jl_is_wait_entry(v)) {
            // Variable-sized; entirely transient wait state - reset on write.
            assert(f == s->s);
            jl_wait_entry_t *w = (jl_wait_entry_t*)v;
            write_pointerfield(s, jl_nothing); // task (transient; reset)
            ios_write(f, (char*)&w->nslots, sizeof(uint32_t));
            write_padding(f, sizeof(jl_wait_entry_t) - offsetof(jl_wait_entry_t, nslots) - sizeof(uint32_t));
            for (size_t i = 0; i < w->nslots; i++) {
                write_pointerfield(s, jl_nothing); // owner (transient; reset)
                write_pointerfield(s, jl_nothing); // next (transient; reset)
                write_padding(f, sizeof(uint64_t)); // aux (transient; reset)
            }
        }
        else if (jl_is_foreign_type(t) == 1) {
            abort(); // unreachable
        }
        else if (jl_datatype_nfields(t) == 0) {
            // The object has no fields, so we just snapshot its byte representation
            assert(t->layout->npointers == 0);
            ios_write(f, (char*)v, jl_datatype_size(t));
        }
        else if (jl_bigint_type && jl_typetagis(v, jl_bigint_type)) {
            // foreign types require special handling
            assert(f == s->s);
            jl_value_t *sizefield = jl_get_nth_field(v, 1);
            int32_t sz = jl_unbox_int32(sizefield);
            int32_t nw = (sz == 0 ? 1 : (sz < 0 ? -sz : sz));
            size_t nb = nw * gmp_limb_size;
            ios_write(f, (char*)&nw, sizeof(int32_t));
            ios_write(f, (char*)&sz, sizeof(int32_t));
            uintptr_t data = LLT_ALIGN(ios_pos(s->const_data), 8);
            write_padding(s->const_data, data - ios_pos(s->const_data));
            data /= sizeof(void*);
            assert(data < ((uintptr_t)1 << RELOC_TAG_OFFSET) && "offset to constant data too large");
            arraylist_push(&s->relocs_list, (void*)(reloc_offset + 8)); // relocation location
            arraylist_push(&s->relocs_list, (void*)(((uintptr_t)ConstDataRef << RELOC_TAG_OFFSET) + data)); // relocation target
            void *pdata = jl_unbox_voidpointer(jl_get_nth_field(v, 2));
            ios_write(s->const_data, (char*)pdata, nb);
            write_pointer(f);
        }
        else {
            // Generic object::DataType serialization by field
            const char *data = (const char*)v;
            size_t i, nf = jl_datatype_nfields(t);
            size_t tot = 0;
            for (i = 0; i < nf; i++) {
                size_t offset = jl_field_offset(t, i);
                const char *slot = data + offset;
                write_padding(f, offset - tot);
                tot = offset;
                size_t fsz = jl_field_size(t, i);
                jl_value_t *replace = (jl_value_t*)ptrhash_get(&bits_replace, (void*)slot);
                if (replace != HT_NOTFOUND && fsz > 0) {
                    assert(t->name->mutabl && !jl_field_isptr(t, i));
                    jl_value_t *rty = jl_typeof(replace);
                    size_t sz = jl_datatype_size(rty);
                    ios_write(f, (const char*)replace, sz);
                    jl_value_t *ft = jl_field_type_concrete(t, i);
                    int isunion = jl_is_uniontype(ft);
                    unsigned nth = 0;
                    if (!jl_find_union_component(ft, rty, &nth))
                        assert(0 && "invalid field assignment to isbits union");
                    assert(sz <= fsz - isunion);
                    write_padding(f, fsz - sz - isunion);
                    if (isunion)
                        write_uint8(f, nth);
                }
                else if (!jl_field_isconst(t, i) && jl_is_cpointer_type(jl_field_type_concrete(t, i)) && *(intptr_t*)slot != -1) {
                    // reset non-const Ptr fields to C_NULL (but keep MAP_FAILED / INVALID_HANDLE)
                    assert(!jl_field_isptr(t, i));
                    write_pointer(f);
                }
                else if (fsz > 0) {
                    ios_write(f, slot, fsz);
                }
                tot += fsz;
            }

            size_t np = t->layout->npointers;
            size_t fldidx = 1;
            for (i = 0; i < np; i++) {
                size_t offset = jl_ptr_offset(t, i) * sizeof(jl_value_t*);
                while (offset >= (fldidx == nf ? jl_datatype_size(t) : jl_field_offset(t, fldidx)))
                    fldidx++;
                int mutabl = !jl_field_isconst(t, fldidx - 1);
                jl_value_t *fld = get_replaceable_field((jl_value_t**)&data[offset], mutabl);
                size_t fld_pos = offset + reloc_offset;
                if (fld != NULL) {
                    arraylist_push(&s->relocs_list, (void*)(uintptr_t)(fld_pos)); // relocation location
                    arraylist_push(&s->relocs_list, (void*)backref_id(s, fld, s->link_ids_relocs)); // relocation target
                    record_uniquing(s, fld, fld_pos);
                }
                memset(&f->buf[fld_pos], 0, sizeof(fld)); // relocation offset (none)
            }

            // Need do a tricky fieldtype walk an record all memoryref we find inlined in this value
            record_memoryrefs_inside(s, t, reloc_offset, data);

            // A few objects need additional handling beyond the generic serialization above
            if (s->incremental && jl_typetagis(v, jl_typemap_entry_type)) {
                assert(f == s->s);
                jl_typemap_entry_t *newentry = (jl_typemap_entry_t*)&s->s->buf[reloc_offset];
                if (jl_atomic_load_relaxed(&newentry->max_world) == ~(size_t)0) {
                    if (jl_atomic_load_relaxed(&newentry->min_world) > 1) {
                        jl_atomic_store_relaxed(&newentry->min_world, ~(size_t)0);
                        jl_atomic_store_relaxed(&newentry->max_world, WORLD_AGE_REVALIDATION_SENTINEL);
                        arraylist_push(&s->fixup_objs, (void*)reloc_offset);
                    }
                }
                else {
                    // garbage newentry - delete it :(
                    jl_atomic_store_relaxed(&newentry->min_world, 1);
                    jl_atomic_store_relaxed(&newentry->max_world, 0);
                }
            }
            else if (s->incremental && jl_is_binding_partition(v)) {
                jl_binding_partition_t *newbpart = (jl_binding_partition_t*)&s->s->buf[reloc_offset];
                size_t max_world = jl_atomic_load_relaxed(&newbpart->max_world);
                if (max_world == ~(size_t)0) {
                    // Still valid. Will be considered to be defined in jl_require_world
                    // after reload, which is the first world before new code runs.
                    // We use this as a quick check to determine whether a binding was
                    // invalidated. If a binding was first defined in or before
                    // jl_require_world, then we can assume that all precompile processes
                    // will have seen it consistently.
                    jl_atomic_store_relaxed(&newbpart->min_world, jl_require_world);
                }
                else {
                    // The world will not be reachable after loading
                    jl_atomic_store_relaxed(&newbpart->min_world, 1);
                    jl_atomic_store_relaxed(&newbpart->max_world, 0);
                }
            }
            else if (jl_is_unionall(v)) {
                assert(f == s->s);
                // hidden field: the memoized facts are structural, so they stay valid
                write_padding(f, offsetof(jl_unionall_t, flags) - tot);
                write_uint32(f, jl_atomic_load_relaxed(&((jl_unionall_t*)v)->flags));
                write_padding(f, sizeof(jl_unionall_t) - offsetof(jl_unionall_t, flags) - sizeof(uint32_t));
            }
            else if (jl_is_method(v)) {
                assert(f == s->s);
                write_padding(f, sizeof(jl_method_t) - tot); // hidden fields
                jl_method_t *m = (jl_method_t*)v;
                jl_method_t *newm = (jl_method_t*)&f->buf[reloc_offset];
                if (s->incremental) {
                    if (jl_atomic_load_relaxed(&newm->primary_world) > 1) {
                        jl_atomic_store_relaxed(&newm->primary_world, ~(size_t)0); // min-world
                        // Keep METHOD_SIG_NO_LOSERS across serialization, but re-derive other bits on activation
                        int dispatch_status = jl_atomic_load_relaxed(&newm->dispatch_status);
                        jl_atomic_store_relaxed(&newm->dispatch_status, dispatch_status & METHOD_SIG_NO_LOSERS);
                        arraylist_push(&s->fixup_objs, (void*)reloc_offset);
                    }
                }
                else {
                    newm->nroots_sysimg = m->roots ? jl_array_len(m->roots) : 0;
                }
            }
            else if (jl_is_method_instance(v)) {
                assert(f == s->s);
                jl_method_instance_t *newmi = (jl_method_instance_t*)&f->buf[reloc_offset];
                jl_atomic_store_relaxed(&newmi->flags, 0);
                if (s->incremental) {
                    jl_atomic_store_relaxed(&newmi->dispatch_status, 0);
                }
            }
            else if (jl_is_code_instance(v)) {
                assert(f == s->s);

                // Handle the native-code pointers
                jl_code_instance_t *ci = (jl_code_instance_t*)v;
                jl_code_instance_t *newci = (jl_code_instance_t*)&f->buf[reloc_offset];

                if (s->incremental) {
                    if (jl_atomic_load_relaxed(&ci->max_world) == ~(size_t)0) {
                        //assert(jl_atomic_load_relaxed(&ci->edges) != jl_emptysvec); // some code (such as !==) might add a method lookup restriction but not keep the edges
                        jl_atomic_store_release(&newci->min_world, ~(size_t)0);
                        jl_atomic_store_release(&newci->max_world, WORLD_AGE_REVALIDATION_SENTINEL);
                        arraylist_push(&s->fixup_objs, (void*)reloc_offset);
                    }
                    else {
                        // garbage object - delete it :(
                        jl_atomic_store_release(&newci->min_world, 1);
                        jl_atomic_store_release(&newci->max_world, 0);
                    }
                }
                newci->time_infer_total = 0;
                newci->time_infer_cache_saved = 0;
                newci->time_infer_self = 0;
                jl_atomic_store_relaxed(&newci->time_compile, 0.0);
                jl_atomic_store_relaxed(&newci->invoke, NULL);
                // preserve only JL_CI_FLAGS_NATIVE_CACHE_VALID and JL_CI_FLAGS_UNIQUE_BACKEDGES bits
                jl_atomic_store_relaxed(&newci->flags, jl_atomic_load_relaxed(&newci->flags) & (JL_CI_FLAGS_NATIVE_CACHE_VALID | JL_CI_FLAGS_UNIQUE_BACKEDGES));
                jl_atomic_store_relaxed(&newci->specptr.fptr, NULL);
                uintptr_t fptr_type = JL_INVOKE_SPECSIG;
                int8_t builtin_id = 0;
                if (jl_atomic_load_relaxed(&ci->invoke) == jl_fptr_const_return) {
                    fptr_type = JL_INVOKE_CONST;
                }
                else {
                    if (jl_is_method(jl_get_ci_mi(ci)->def.method)) {
                        builtin_id = jl_fptr_id(jl_atomic_load_relaxed(&ci->specptr.fptr));
                        if (builtin_id) { // found in the table of builtins
                            assert(builtin_id >= 2);
                            fptr_type = (uintptr_t)JL_INVOKE_ARGS | BuiltinInvokeTag;
                        }
                        else {
                            int32_t invokeptr_id = 0;
                            int32_t specfptr_id = 0;
                            jl_get_function_id(native_functions, ci, &invokeptr_id, &specfptr_id); // see if we generated code for it
                            if (invokeptr_id) {
                                if (invokeptr_id < 0) {
                                    fptr_type = (jl_invoke_api_t)-invokeptr_id;
                                    assert(fptr_type != JL_INVOKE_SPECSIG);
                                } else {
                                    ios_ensureroom(s->fptr_record, invokeptr_id * sizeof(void*));
                                    ios_seek(s->fptr_record, (invokeptr_id - 1) * sizeof(void*));
                                    write_reloc_t(s->fptr_record, (reloc_t)~reloc_offset);
#ifdef _P64
                                    if (sizeof(reloc_t) < 8)
                                        write_padding(s->fptr_record, 8 - sizeof(reloc_t));
#endif
                                }
                                if (specfptr_id) {
                                    assert(specfptr_id > invokeptr_id && specfptr_id > 0);
                                    ios_ensureroom(s->fptr_record, specfptr_id * sizeof(void*));
                                    ios_seek(s->fptr_record, (specfptr_id - 1) * sizeof(void*));
                                    write_reloc_t(s->fptr_record, reloc_offset);
#ifdef _P64
                                    if (sizeof(reloc_t) < 8)
                                        write_padding(s->fptr_record, 8 - sizeof(reloc_t));
#endif
                                }
                            }
                        }
                    }
                }
                jl_atomic_store_relaxed(&newci->invoke, NULL); // relocation offset
                if (fptr_type != JL_INVOKE_SPECSIG) {
                    assert(fptr_type < BuiltinFunctionTag && "too many functions to serialize");
                    arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_code_instance_t, invoke))); // relocation location
                    arraylist_push(&s->relocs_list, (void*)(((uintptr_t)FunctionRef << RELOC_TAG_OFFSET) + fptr_type)); // relocation target
                }
                if (builtin_id >= 2) {
                    arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_code_instance_t, specptr.fptr))); // relocation location
                    arraylist_push(&s->relocs_list, (void*)(((uintptr_t)FunctionRef << RELOC_TAG_OFFSET) + BuiltinFunctionTag + builtin_id - 2)); // relocation target
                }
            }
            else if (jl_is_datatype(v)) {
                assert(f == s->s);
                jl_datatype_t *dt = (jl_datatype_t*)v;
                jl_datatype_t *newdt = (jl_datatype_t*)&f->buf[reloc_offset];

                if (dt->layout != NULL) {
                    size_t nf = dt->layout->nfields;
                    size_t np = dt->layout->npointers;
                    size_t fieldsize = 0;
                    uint8_t is_foreign_type = dt->layout->flags.fielddesc_type == JL_FIELDDESC_FOREIGN;
                    if (!is_foreign_type) {
                        fieldsize = jl_fielddesc_size(dt->layout->flags.fielddesc_type);
                    }
                    char *flddesc = (char*)dt->layout;
                    size_t fldsize = sizeof(jl_datatype_layout_t) + nf * fieldsize;
                    if (!is_foreign_type && dt->layout->first_ptr != -1)
                        fldsize += np * jl_fielddesc_ptr_size(dt->layout->flags.fielddesc_type);
                    uintptr_t layout = LLT_ALIGN(ios_pos(s->const_data), sizeof(void*));
                    write_padding(s->const_data, layout - ios_pos(s->const_data)); // realign stream
                    newdt->layout = NULL; // relocation offset
                    layout /= sizeof(void*);
                    arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_datatype_t, layout))); // relocation location
                    arraylist_push(&s->relocs_list, (void*)(((uintptr_t)ConstDataRef << RELOC_TAG_OFFSET) + layout)); // relocation target
                    ios_write(s->const_data, flddesc, fldsize);
                    if (is_foreign_type) {
                        // make sure we have space for the extra hidden pointers
                        // zero them since they will need to be re-initialized externally
                        assert(fldsize == sizeof(jl_datatype_layout_t));
                        jl_fielddescdyn_t dyn = {0, 0};
                        ios_write(s->const_data, (char*)&dyn, sizeof(jl_fielddescdyn_t));
                    }
                }
            }
            else if (jl_is_typename(v)) {
                assert(f == s->s);
                jl_typename_t *tn = (jl_typename_t*)v;
                jl_typename_t *newtn = (jl_typename_t*)&f->buf[reloc_offset];
                if (tn->atomicfields != NULL) {
                    size_t nb = (jl_svec_len(tn->names) + 31) / 32 * sizeof(uint32_t);
                    uintptr_t layout = LLT_ALIGN(ios_pos(s->const_data), sizeof(void*));
                    write_padding(s->const_data, layout - ios_pos(s->const_data)); // realign stream
                    newtn->atomicfields = NULL; // relocation offset
                    layout /= sizeof(void*);
                    arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_typename_t, atomicfields))); // relocation location
                    arraylist_push(&s->relocs_list, (void*)(((uintptr_t)ConstDataRef << RELOC_TAG_OFFSET) + layout)); // relocation target
                    ios_write(s->const_data, (char*)tn->atomicfields, nb);
                }
                if (tn->constfields != NULL) {
                    size_t nb = (jl_svec_len(tn->names) + 31) / 32 * sizeof(uint32_t);
                    uintptr_t layout = LLT_ALIGN(ios_pos(s->const_data), sizeof(void*));
                    write_padding(s->const_data, layout - ios_pos(s->const_data)); // realign stream
                    newtn->constfields = NULL; // relocation offset
                    layout /= sizeof(void*);
                    arraylist_push(&s->relocs_list, (void*)(reloc_offset + offsetof(jl_typename_t, constfields))); // relocation location
                    arraylist_push(&s->relocs_list, (void*)(((uintptr_t)ConstDataRef << RELOC_TAG_OFFSET) + layout)); // relocation target
                    ios_write(s->const_data, (char*)tn->constfields, nb);
                }
            }
            else if (jl_is_globalref(v)) {
                assert(f == s->s);
                jl_globalref_t *gr = (jl_globalref_t*)v;
                if (s->incremental && jl_object_in_image((jl_value_t*)gr->mod)) {
                    // will need to populate the binding field later
                    arraylist_push(&s->fixup_objs, (void*)reloc_offset);
                }
            }
            else if (jl_is_genericmemoryref(v)) {
                assert(f == s->s);
                record_memoryref(s, reloc_offset, *(jl_genericmemoryref_t*)v);
            }
            else {
                write_padding(f, jl_datatype_size(t) - tot);
            }
        }
    }
}

// In deserialization, create Symbols and set up the
// index for backreferencing
static void jl_read_symbols(jl_serializer_state *s)
{
    assert(deser_sym.len == 0);
    uintptr_t base = (uintptr_t)&s->symbols->buf[0];
    uintptr_t end = base + s->symbols->size;
    while (base < end) {
        uint32_t len = jl_load_unaligned_i32((void*)base);
        base += 4;
        const char *str = (const char*)base;
        base += len + 1;
        //printf("symbol %3d: %s\n", len, str);
        jl_sym_t *sym = _jl_symbol(str, len);
        arraylist_push(&deser_sym, (void*)sym);
    }
}


// In serialization, extract the appropriate serializer position for RefTags-encoded index `reloc_item`.
// Used for hard-coded tagged items, `relocs_list`, and `gctags_list`
static uintptr_t get_reloc_for_item(uintptr_t reloc_item, size_t reloc_offset)
{
    enum RefTags tag = (enum RefTags)(reloc_item >> RELOC_TAG_OFFSET);
    if (tag == DataRef) {
        // first serialized segment
        // need to compute the final relocation offset via the layout table
        assert(reloc_item < layout_table.len);
        uintptr_t reloc_base = (uintptr_t)layout_table.items[reloc_item];
        assert(reloc_base != 0 && "layout offset missing for relocation item");
        if (reloc_base & 1) {
            // convert to a ConstDataRef
            tag = ConstDataRef;
            reloc_base &= ~(uintptr_t)1;
            assert(LLT_ALIGN(reloc_base, sizeof(void*)) == reloc_base);
            reloc_base /= sizeof(void*);
            assert(reloc_offset == 0);
        }
        // write reloc_offset into s->s at pos
        return ((uintptr_t)tag << RELOC_TAG_OFFSET) + reloc_base + reloc_offset;
    }
    else {
        // just write the item reloc_id directly
#ifndef JL_NDEBUG
        assert(reloc_offset == 0 && "offsets for relocations to builtin objects should be precomposed in the reloc_item");
        size_t offset = (reloc_item & (((uintptr_t)1 << RELOC_TAG_OFFSET) - 1));
        switch (tag) {
        case ConstDataRef:
            break;
        case SymbolRef:
            assert(offset < nsym_tag && "corrupt relocation item id");
            break;
        case TagRef:
            assert(offset < 2 * NBOX_C + 258 && "corrupt relocation item id");
            break;
        case FunctionRef:
            if (offset & BuiltinFunctionTag) {
                offset &= ~BuiltinFunctionTag;
                assert(offset < jl_n_builtins && "unknown function pointer id");
            }
            else {
                assert((offset & ~BuiltinInvokeTag) < JL_INVOKE_SPECSIG &&
                       "unknown function pointer id");
            }
            break;
        case SysimageLinkage:
            break;
        case ExternalLinkage:
            break;
        default:
            assert(0 && "corrupt relocation item id");
            abort();
        }
#endif
        return reloc_item; // pre-composed relocation + offset
    }
}

// Compute target location at deserialization
static inline uintptr_t get_item_for_reloc(jl_serializer_state *s, uintptr_t base, uintptr_t reloc_id, jl_array_t *link_ids, int *link_index) JL_CANSAFEPOINT
{
    enum RefTags tag = (enum RefTags)(reloc_id >> RELOC_TAG_OFFSET);
    size_t offset = (reloc_id & (((uintptr_t)1 << RELOC_TAG_OFFSET) - 1));
    switch (tag) {
    case DataRef:
        assert(offset <= s->s->size);
        return (uintptr_t)base + offset;
    case ConstDataRef:
        offset *= sizeof(void*);
        assert(offset <= s->const_data->size);
        return (uintptr_t)s->const_data->buf + offset;
    case SymbolRef:
        assert(offset < deser_sym.len && deser_sym.items[offset] && "corrupt relocation item id");
        return (uintptr_t)deser_sym.items[offset];
    case TagRef: {
        // for the purpose of this function, we only access boxes we know are perm-alloc
        jl_value_t *jl_box_int64(int64_t) JL_NOTSAFEPOINT;
        jl_value_t *jl_box_int32(int32_t) JL_NOTSAFEPOINT;
        if (offset == 0)
            return (uintptr_t)s->ptls->root_task;
        if (offset == 1)
            return (uintptr_t)jl_nothing;
        offset -= 2;
        if (offset < NBOX_C)
            return (uintptr_t)jl_box_int64((int64_t)offset - NBOX_C / 2);
        offset -= NBOX_C;
        if (offset < NBOX_C)
            return (uintptr_t)jl_box_int32((int32_t)offset - NBOX_C / 2);
        offset -= NBOX_C;
        if (offset < 256)
            return (uintptr_t)jl_box_uint8(offset);
        // offset -= 256;
        assert(0 && "corrupt relocation item id");
        jl_unreachable(); // terminate control flow if assertion is disabled.
    }
    case FunctionRef: {
        if (offset & BuiltinFunctionTag) {
            offset &= ~BuiltinFunctionTag;
            assert(offset < jl_n_builtins && "unknown function pointer ID");
            return (uintptr_t)jl_builtin_f_addrs[offset];
        }
        jl_invoke_api_t type = (jl_invoke_api_t)(offset & ~BuiltinInvokeTag);
        uintptr_t fptr = (uintptr_t)jl_invoke_api_callptr(type);
        assert(fptr && "corrupt relocation item id");
        // If use_sysimage_native_code != yes, zero out the invoke pointer for
        // CodeInstances with native code, but not if invoke is jl_fptr_args and
        // the specptr is a builtin.
        if (s->image->fptrs.nptrs == 0 && jl_jlcall_specptr_is_native(type) &&
            !(offset & BuiltinInvokeTag))
            return 0;
        return fptr;
    }
    case SysimageLinkage: {
#ifdef _P64
        size_t depsidx = offset >> DEPS_IDX_OFFSET;
        offset &= ((size_t)1 << DEPS_IDX_OFFSET) - 1;
#else
        size_t depsidx = 0;
#endif
        assert(s->buildid_depmods_idxs && depsidx < jl_array_len(s->buildid_depmods_idxs));
        size_t i = jl_array_data(s->buildid_depmods_idxs, uint32_t)[depsidx];
        image_metadata_t *meta = (image_metadata_t*)eyt_tree_range_data(&image_tree, i);
        assert((void*)meta != EYT_NOTFOUND);
        return meta->base + offset*SYS_EXTERNAL_LINK_UNIT;
    }
    case ExternalLinkage: {
        assert(link_ids);
        assert(link_index);
        assert(0 <= *link_index && *link_index < jl_array_len(link_ids));
        uint32_t depsidx = jl_array_data(link_ids, uint32_t)[*link_index];
        *link_index += 1;
        assert(depsidx < jl_array_len(s->buildid_depmods_idxs));
        size_t i = jl_array_data(s->buildid_depmods_idxs, uint32_t)[depsidx];
        image_metadata_t *meta = (image_metadata_t*)eyt_tree_range_data(&image_tree, i);
        assert((void*)meta != EYT_NOTFOUND);
        return meta->base + offset*SYS_EXTERNAL_LINK_UNIT;
    }
    }
    abort();
}


static void jl_finish_relocs(char *base, size_t size, arraylist_t *list)
{
    for (size_t i = 0; i < list->len; i += 2) {
        size_t pos = (size_t)list->items[i];
        size_t item = (size_t)list->items[i + 1];   // item is tagref-encoded
        uintptr_t *pv = (uintptr_t*)(base + pos);
        assert(pos < size && pos != 0);
        *pv = get_reloc_for_item(item, *pv);
    }
}

// Number of bitmap words covering a sysimg stream of `size` bytes, one bit per word.
static inline size_t jl_relocbitmap_len(size_t size) JL_NOTSAFEPOINT
{
    size_t nbits = sizeof(uintptr_t) * 8;
    return (size / sizeof(void*) + nbits - 1) / nbits;
}

// Pointer fields are about half of all words of the sysimg stream, so one bit per word
// is smaller than a list of positions.
static void jl_write_relocbitmap(ios_t *s, size_t size, arraylist_t *list)
{
    size_t nbits = sizeof(uintptr_t) * 8;
    size_t nmap = jl_relocbitmap_len(size);
    uintptr_t *bitmap = (uintptr_t*)calloc_s(nmap * sizeof(uintptr_t));
    size_t last_external = 0;
    (void)last_external;
    for (size_t i = 0; i < list->len; i += 2) {
        size_t pos = (size_t)list->items[i];
        assert(pos < size && pos % sizeof(void*) == 0);
        size_t word = pos / sizeof(void*);
        uintptr_t bit = (uintptr_t)1 << (word % nbits);
        assert(!(bitmap[word / nbits] & bit) && "duplicate relocation position");
        bitmap[word / nbits] |= bit;
        if (((uintptr_t)list->items[i + 1] >> RELOC_TAG_OFFSET) == ExternalLinkage) {
            assert(pos > last_external && "the reader consumes link_ids in address order");
            last_external = pos;
        }
    }
    ios_write(s, (const char*)bitmap, nmap * sizeof(uintptr_t));
    free(bitmap);
}

static void jl_write_offsetlist(ios_t *s, size_t size, arraylist_t *list)
{
    for (size_t i = 0; i < list->len; i += 2) {
        size_t last_pos = i ? (size_t)list->items[i - 2] : 0;
        size_t pos = (size_t)list->items[i];
        assert(pos < size && pos != 0);
        // write pos as compressed difference.
        size_t pos_diff = pos - last_pos;
        while (pos_diff) {
            assert(pos_diff >= 0);
            if (pos_diff <= 127) {
                write_int8(s, pos_diff);
                break;
            }
            else {
                // Extract the next 7 bits
                int8_t ns = pos_diff & (int8_t)0x7F;
                pos_diff >>= 7;
                // Set the high bit if there's still more
                ns |= (!!pos_diff) << 7;
                write_int8(s, ns);
            }
        }
    }
    write_int8(s, 0);
}


static void jl_write_arraylist(ios_t *s, arraylist_t *list)
{
    write_uint(s, list->len);
    ios_write(s, (const char*)list->items, list->len * sizeof(void*));
}

static inline void jl_reloc_word(jl_serializer_state *s, uintptr_t base, uintptr_t *pv, jl_array_t *link_ids, int *link_index, uint8_t bits) JL_CANSAFEPOINT
{
    uintptr_t v = *pv;
    // Most relocations point into this image's own data.
    if ((v >> RELOC_TAG_OFFSET) == DataRef) {
        size_t offset = v & (((uintptr_t)1 << RELOC_TAG_OFFSET) - 1);
        assert(offset <= s->s->size);
        v = base + offset;
    }
    else {
        v = get_item_for_reloc(s, base, v, link_ids, link_index);
    }
    if (bits && v && ((jl_datatype_t*)v)->smalltag)
        v = (uintptr_t)((jl_datatype_t*)v)->smalltag << 4; // TODO: should we have a representation that supports sweep without a relocation step?
    *pv = v | bits;
}

// Index of the lowest set bit of a nonzero word.
static inline int jl_lowest_bit(uintptr_t x) JL_NOTSAFEPOINT
{
#if defined(__riscv) && __riscv_xlen == 64 && !defined(__riscv_zbb)
    // No ctz instruction without Zbb, and GCC lowers `__builtin_ctzll` to a libgcc call.
    static const uint8_t debruijn[64] = {
         0,  1,  2, 53,  3,  7, 54, 27,  4, 38, 41,  8, 34, 55, 48, 28,
        62,  5, 39, 46, 44, 42, 22,  9, 24, 35, 59, 56, 49, 18, 29, 11,
        63, 52,  6, 26, 37, 40, 33, 47, 61, 45, 43, 21, 23, 58, 17, 10,
        51, 25, 36, 32, 60, 20, 57, 16, 50, 31, 19, 15, 30, 14, 13, 12,
    };
    return debruijn[((x & -x) * 0x022fdd63cc95386dULL) >> 58];
#else
    return __builtin_ctzll(x);
#endif
}

// Apply the gctags and relocs bitmaps in one pass over the sysimg stream, one block of
// `nbits` words at a time. Relocating a header only reads the `smalltag` of its type, which
// is not relocated itself, so the two need no ordering. Returns the size of one bitmap.
static size_t jl_read_relocbitmaps(jl_serializer_state *s) JL_CANSAFEPOINT
{
    uintptr_t base = (uintptr_t)s->s->buf;
    size_t nbits = sizeof(uintptr_t) * 8;
    size_t nmap = jl_relocbitmap_len(s->s->size);
    ios_t *relocs = s->relocs;
    assert(relocs->bpos + 2 * nmap * sizeof(uintptr_t) <= relocs->size);
    const uintptr_t *tags = (const uintptr_t*)(relocs->buf + relocs->bpos);
    const uintptr_t *ptrs = tags + nmap;
    assert((uintptr_t)tags % sizeof(uintptr_t) == 0);
    int tags_link_index = 0;
    int ptrs_link_index = 0;
    for (size_t i = 0; i < nmap; i++) {
        uintptr_t t = tags[i];
        uintptr_t p = ptrs[i];
        assert(!(t & p) && "header and pointer-field bitmaps overlap");
        uintptr_t *pv = (uintptr_t*)(base + i * nbits * sizeof(void*));
        for (; t; t &= t - 1)
            jl_reloc_word(s, base, pv + jl_lowest_bit(t), s->link_ids_gctags, &tags_link_index, GC_PERM_BITS);
        for (; p; p &= p - 1)
            jl_reloc_word(s, base, pv + jl_lowest_bit(p), s->link_ids_relocs, &ptrs_link_index, 0);
    }
    relocs->bpos += 2 * nmap * sizeof(uintptr_t);
    assert(!s->link_ids_gctags || tags_link_index == jl_array_len(s->link_ids_gctags));
    assert(!s->link_ids_relocs || ptrs_link_index == jl_array_len(s->link_ids_relocs));
    return nmap * sizeof(uintptr_t);
}

static void jl_read_memreflist(jl_serializer_state *s)
{
    uintptr_t base = (uintptr_t)s->s->buf;
    uintptr_t last_pos = 0;
    ios_t *relocs = s->relocs;
    uint8_t *current = (uint8_t *)(relocs->buf + relocs->bpos);
    while (1) {
        // Read the offset of the next object
        size_t pos_diff = 0;
        size_t cnt = 0;
        while (1) {
            assert((char *)current < (char *)(relocs->buf + relocs->size));
            int8_t c = *current++;

            pos_diff |= ((size_t)c & 0x7F) << (7 * cnt++);
            if ((c >> 7) == 0)
                break;
        }
        if (pos_diff == 0)
            break;

        uintptr_t pos = last_pos + pos_diff;
        last_pos = pos;
        jl_genericmemoryref_t *pv = (jl_genericmemoryref_t*)(base + pos);
        size_t offset = (size_t)pv->ptr_or_offset;
        pv->ptr_or_offset = (void*)((char*)pv->mem->ptr + offset);
    }
    relocs->bpos = (char *)current - relocs->buf;
}


static void jl_read_arraylist(ios_t *s, arraylist_t *list)
{
    size_t list_len = read_uint(s);
    arraylist_new(list, 0);
    arraylist_grow(list, list_len);
    ios_read(s, (char*)list->items, list_len * sizeof(void*));
}

// Persistent set of image objects that reference non-image objects.
// Used to track GC reachability for mutable objects in the images,
// treating them as a third, "permanent" GC generation.
arraylist_t image_remset;
jl_mutex_t image_remset_lock;

// jl_write_value and jl_read_value are used for storing Julia objects that are adjuncts to
// the image proper. For example, new methods added to external callables require
// insertion into the appropriate method table.
#define jl_write_value(s, v) _jl_write_value((s), (jl_value_t*)(v))
static void _jl_write_value(jl_serializer_state *s, jl_value_t *v) JL_CANSAFEPOINT JL_GC_DISABLED
{
    if (v == NULL) {
        write_reloc_t(s->s, 0);
        return;
    }
    uintptr_t item = backref_id(s, v, NULL);
    uintptr_t reloc = get_reloc_for_item(item, 0);
    write_reloc_t(s->s, reloc);
}

static jl_value_t *jl_read_value(jl_serializer_state *s) JL_CANSAFEPOINT
{
    uintptr_t base = (uintptr_t)s->s->buf;
    uintptr_t offset = *(reloc_t*)(base + (uintptr_t)s->s->bpos);
    s->s->bpos += sizeof(reloc_t);
    if (offset == 0)
        return NULL;
    return (jl_value_t*)get_item_for_reloc(s, base, offset, NULL, NULL);
}

// The next two, `jl_read_offset` and `jl_delayed_reloc`, are essentially a split version
// of `jl_read_value` that allows usage of the relocation data rather than passing NULL
// to `get_item_for_reloc`.
// This works around what would otherwise be an order-dependency conundrum: objects
// that may require relocation data have to be inserted into `serialization_order`,
// and that may include some of the adjunct data that gets serialized via
// `jl_write_value`. But we can't interpret them properly until we read the relocation
// data, and that happens after we pull items out of the serialization stream.
static uintptr_t jl_read_offset(jl_serializer_state *s)
{
    uintptr_t base = (uintptr_t)&s->s->buf[0];
    uintptr_t offset = *(reloc_t*)(base + (uintptr_t)s->s->bpos);
    s->s->bpos += sizeof(reloc_t);
    return offset;
}

static jl_value_t *jl_delayed_reloc(jl_serializer_state *s, uintptr_t offset) JL_GC_DISABLED JL_CANSAFEPOINT
{
    if (!offset)
        return NULL;
    uintptr_t base = (uintptr_t)s->s->buf;
    int link_index = 0;
    jl_value_t *ret = (jl_value_t*)get_item_for_reloc(s, base, offset, s->link_ids_relocs, &link_index);
    assert(!s->link_ids_relocs || link_index < jl_array_len(s->link_ids_relocs));
    return ret;
}


static void jl_update_all_fptrs(jl_serializer_state *s, jl_image_t *image)
{
    jl_image_fptrs_t fvars = image->fptrs;
    // make these NULL now so we skip trying to restore GlobalVariable pointers later
    image->gvars_base = NULL;
    if (fvars.nptrs == 0)
        return;

    memcpy(image->jl_small_typeof, &jl_small_typeof, sizeof(jl_small_typeof));

    int img_fvars_max = s->fptr_record->size / sizeof(void*);
    size_t i;
    uintptr_t base = (uintptr_t)&s->s->buf[0];
    // These will become MethodInstance references, but they start out as a list of
    // offsets into `s` for CodeInstances
    jl_code_instance_t **linfos = (jl_code_instance_t**)&s->fptr_record->buf[0];
    uint32_t clone_idx = 0;
    for (i = 0; i < img_fvars_max; i++) {
        reloc_t offset = *(reloc_t*)&linfos[i];
        linfos[i] = NULL;
        if (offset != 0) {
            int specfunc = 1;
            if (offset & ((uintptr_t)1 << (8 * sizeof(reloc_t) - 1))) {
                // if high bit is set, this is the func wrapper, not the specfunc
                specfunc = 0;
                offset = ~offset;
            }
            jl_code_instance_t *codeinst = (jl_code_instance_t*)(base + offset);
            assert(jl_is_method(jl_get_ci_mi(codeinst)->def.method) && jl_atomic_load_relaxed(&codeinst->invoke) != jl_fptr_const_return);
            assert(specfunc ? jl_atomic_load_relaxed(&codeinst->invoke) != NULL : jl_atomic_load_relaxed(&codeinst->invoke) == NULL);
            linfos[i] = codeinst;
            void *fptr = fvars.ptrs[i];
            for (; clone_idx < fvars.nclones; clone_idx++) {
                uint32_t idx = fvars.clone_idxs[clone_idx] & jl_sysimg_val_mask;
                if (idx < i)
                    continue;
                if (idx == i)
                    fptr = fvars.clone_ptrs[clone_idx];
                break;
            }
            if (specfunc) {
                uint8_t flags = jl_atomic_load_relaxed(&codeinst->flags);
                flags |= JL_CI_FLAGS_INVOKE_MATCHES_SPECPTR | JL_CI_FLAGS_FROM_IMAGE;
                if (jl_callptr_invoke_api(jl_atomic_load_relaxed(&codeinst->invoke)) ==
                    JL_INVOKE_SPECSIG)
                    flags |= JL_CI_FLAGS_SPECPTR_SPECIALIZED;
                jl_atomic_store_relaxed(&codeinst->specptr.fptr, fptr);
                jl_atomic_store_relaxed(&codeinst->flags, flags);
            }
            else {
                jl_atomic_store_relaxed(&codeinst->invoke, (jl_callptr_t)fptr);
            }
        }
    }
    // Tell LLVM about the native code
    jl_register_fptrs(image->base, &fvars, linfos, img_fvars_max);
}

static uint32_t write_gvars(jl_serializer_state *s, arraylist_t *globals, arraylist_t *external_fns) JL_CANSAFEPOINT JL_GC_DISABLED
{
    size_t len = globals->len + external_fns->len;
    ios_ensureroom(s->gvar_record, len * sizeof(reloc_t));
    for (size_t i = 0; i < globals->len; i++) {
        void *g = globals->items[i];
        uintptr_t item = backref_id(s, g, s->link_ids_gvars);
        uintptr_t reloc = get_reloc_for_item(item, 0);
        write_reloc_t(s->gvar_record, reloc);
        record_uniquing(s, (jl_value_t*)g, ((i << 2) | 2)); // mark as gvar && !tag
    }
    for (size_t i = 0; i < external_fns->len; i++) {
        jl_code_instance_t *ci = (jl_code_instance_t*)external_fns->items[i];
        assert(ci && (jl_atomic_load_relaxed(&ci->flags) & JL_CI_FLAGS_SPECPTR_SPECIALIZED));
        uintptr_t item = backref_id(s, (void*)ci, s->link_ids_external_fnvars);
        uintptr_t reloc = get_reloc_for_item(item, 0);
        write_reloc_t(s->gvar_record, reloc);
    }
    return globals->len;
}

// Pointer relocation for native-code referenced global variables
static void jl_update_all_gvars(jl_serializer_state *s, jl_image_t *image, uint32_t external_fns_begin) JL_CANSAFEPOINT
{
    if (image->gvars_base == NULL)
        return;
    uintptr_t base = (uintptr_t)s->s->buf;
    size_t i = 0;
    size_t l = s->gvar_record->size / sizeof(reloc_t);
    reloc_t *gvars = (reloc_t*)&s->gvar_record->buf[0];
    int gvar_link_index = 0;
    int external_fns_link_index = 0;
    assert(l == image->ngvars);
    for (i = 0; i < l; i++) {
        uintptr_t offset = gvars[i];
        uintptr_t v = 0;
        if (i < external_fns_begin) {
            v = get_item_for_reloc(s, base, offset, s->link_ids_gvars, &gvar_link_index);
        }
        else {
            v = get_item_for_reloc(s, base, offset, s->link_ids_external_fnvars, &external_fns_link_index);
        }
        uintptr_t *gv = sysimg_gvars(image->gvars_base, image->gvars_offsets, i);
        *gv = v;
    }
    assert(!s->link_ids_gvars || gvar_link_index == jl_array_len(s->link_ids_gvars));
    assert(!s->link_ids_external_fnvars || external_fns_link_index == jl_array_len(s->link_ids_external_fnvars));
}

static void jl_root_new_gvars(jl_serializer_state *s, jl_image_t *image, uint32_t external_fns_begin) JL_CANSAFEPOINT
{
    if (image->gvars_base == NULL)
        return;
    size_t i = 0;
    size_t l = s->gvar_record->size / sizeof(reloc_t);
    for (i = 0; i < l; i++) {
        uintptr_t *gv = sysimg_gvars(image->gvars_base, image->gvars_offsets, i);
        uintptr_t v = *gv;
        if (i < external_fns_begin) {
            if (!jl_is_binding(v))
                v = (uintptr_t)jl_as_global_root((jl_value_t*)v, 1);
        }
        else {
            jl_code_instance_t *codeinst = (jl_code_instance_t*) v;
            assert(codeinst && (jl_atomic_load_relaxed(&codeinst->flags) & JL_CI_FLAGS_SPECPTR_SPECIALIZED) && jl_atomic_load_relaxed(&codeinst->specptr.fptr));
            v = (uintptr_t)jl_atomic_load_relaxed(&codeinst->specptr.fptr);
        }
        *gv = v;
    }
}

// Write `replacement` in place of every reference to `v`. Recorded before `v` is queued.
static void record_object_change(jl_value_t *v, jl_value_t *replacement) JL_NOTSAFEPOINT
{
    assert(!queueing_done && "object change recorded after queueing");
    assert(ptrhash_get(&serialization_order, v) == HT_NOTFOUND &&
           "object change recorded after its object was queued");
    ptrhash_put(&object_replace, v, replacement);
}

// Write `newval` for a field deferred by `defer_field_change`. `newval` must only refer
// to queued objects.
static void record_deferred_field_change(jl_serializer_state *s, jl_value_t **addr, jl_value_t *newval) JL_CANSAFEPOINT JL_GC_DISABLED
{
    assert(queueing_done && "deferred field change recorded while queueing");
    assert(ptrhash_get(&field_replace, (void*)addr) == NULL && "field change recorded for a field that was not deferred");
#ifndef NDEBUG
    int deferred = ptrhash_remove(&deferred_fields, (void*)addr);
    assert(deferred && "field change recorded twice for a deferred field");
    size_t len = serialization_queue.len;
#endif
    jl_queue_for_serialization_(s, newval, 0, 1);
    assert(serialization_queue.len <= len + 1 && "deferred value refers to an object that is not queued");
    ptrhash_put(&field_replace, (void*)addr, newval);
}

// Code below helps slim down the images by
// removing cached types not referenced in the stream
static void jl_prune_type_cache_hash(jl_serializer_state *s, jl_typename_t *tn) JL_CANSAFEPOINT JL_GC_DISABLED
{
    jl_svec_t *cache = jl_atomic_load_relaxed(&tn->cache);
    size_t l = jl_svec_len(cache), i;
    size_t sz = 0;
    if (l == 0) {
        // don't rehash an empty cache to HT_N_INLINE
        record_deferred_field_change(s, (jl_value_t**)&tn->cache, (jl_value_t*)cache);
        return;
    }
    jl_svec_t *kept = jl_svec_copy(cache);
    for (i = 0; i < l; i++) {
        jl_value_t *ti = jl_svecref(kept, i);
        if (ti == jl_nothing)
            continue;
        if (ptrhash_get(&serialization_order, ti) == HT_NOTFOUND)
            jl_svecset(kept, i, jl_nothing);
        else
            sz += 1;
    }
    // leave the table at most 2/3 full
    sz += (sz + 1) / 2;
    if (sz < HT_N_INLINE)
        sz = HT_N_INLINE;
    record_deferred_field_change(s, (jl_value_t**)&tn->cache, (jl_value_t*)cache_rehash_set(kept, sz));
}

static void jl_prune_type_cache_linear(jl_serializer_state *s, jl_typename_t *tn) JL_CANSAFEPOINT JL_GC_DISABLED
{
    jl_svec_t *cache = jl_atomic_load_relaxed(&tn->linearcache);
    size_t l = jl_svec_len(cache), ins = 0, i;
    jl_svec_t *kept = jl_alloc_svec(l);
    for (i = 0; i < l; i++) {
        jl_value_t *ti = jl_svecref(cache, i);
        if (ti == jl_nothing)
            break;
        if (ptrhash_get(&serialization_order, ti) != HT_NOTFOUND)
            jl_svecset(kept, ins++, ti);
    }
    while (ins < l)
        jl_svecset(kept, ins++, jl_nothing);
    record_deferred_field_change(s, (jl_value_t**)&tn->linearcache, (jl_value_t*)kept);
}

// Write the memory of an internal array, which nothing else references, only up to its
// length instead of with all its spare capacity.
static void trim_array_memory(jl_array_t *a) JL_GC_DISABLED
{
    if (a == NULL || jl_array_ndims(a) != 1)
        return;
    jl_genericmemory_t *mem = a->ref.mem;
    if (a->ref.ptr_or_offset == mem->ptr && jl_array_nrows(a) < mem->length)
        ptrhash_put(&memory_trims, mem, a);
}

// Add the backedge from `callee` to `caller` to the caller list of `callee` in `table`.
static void image_backedge_add(jl_array_t *table, htable_t *lists, jl_value_t *invokesig,
                               jl_method_instance_t *callee, jl_code_instance_t *caller) JL_CANSAFEPOINT JL_GC_DISABLED
{
    if (!jl_is_method_instance(callee) || !jl_is_method(callee->def.method))
        return;
    void **bp = ptrhash_bp(lists, callee);
    jl_array_t *callers = (jl_array_t*)*bp;
    if (callers == HT_NOTFOUND) {
        callers = jl_alloc_vec_any(1); // the first slot links to the callee's other backedges at load
        *ptrhash_bp(lists, callee) = callers;
        jl_array_ptr_1d_push(table, (jl_value_t*)callee);
        jl_array_ptr_1d_push(table, (jl_value_t*)callers);
    }
    // the edges of `caller` are the tail of the list: skip one already there
    size_t i = jl_array_nrows(callers);
    while (i > 1 && jl_array_ptr_ref(callers, i - 1) == (jl_value_t*)caller) {
        jl_value_t *sig = i > 2 ? jl_array_ptr_ref(callers, i - 2) : NULL;
        if (sig != NULL && jl_is_code_instance(sig))
            sig = NULL;
        if (sig == invokesig || (sig != NULL && invokesig != NULL && jl_types_equal(sig, invokesig)))
            return;
        i -= sig ? 2 : 1;
    }
    push_edge(callers, invokesig, caller);
}

// The backedges that the code of the image needs on its callees (cf. `ForwardToBackedgeIterator`),
// as one list of callers for each callee. Loading links each list to its callee.
static jl_array_t *jl_collect_image_backedges(jl_serializer_state *s) JL_CANSAFEPOINT JL_GC_DISABLED
{
    jl_array_t *table = jl_alloc_vec_any(0);
    htable_t lists;
    htable_new(&lists, 0);
    for (size_t q = 0; q < serialization_queue.len; q++) {
        jl_code_instance_t *caller = (jl_code_instance_t*)serialization_queue.items[q];
        if (!jl_is_code_instance(caller) || jl_atomic_load_relaxed(&caller->max_world) != ~(size_t)0)
            continue;
        if (!jl_is_method(jl_get_ci_mi(caller)->def.method))
            continue;
        jl_svec_t *edges = (jl_svec_t*)get_replaceable_field((jl_value_t**)&caller->edges, 0);
        if (edges == NULL || !jl_is_svec(edges))
            continue;
        size_t i = 0, n = jl_svec_len(edges);
        while (i < n) {
            jl_value_t *item = jl_svecref(edges, i);
            if (jl_typetagis(item, jl_possibly_ambiguous_type) || jl_is_method(item) || jl_is_binding(item)) {
                i += 1;
            }
            else if (jl_is_long(item)) {
                i += 2;
            }
            else if (jl_is_code_instance(item)) {
                image_backedge_add(table, &lists, NULL, jl_get_ci_mi((jl_code_instance_t*)item), caller);
                i += 1;
            }
            else if (jl_is_method_instance(item)) {
                image_backedge_add(table, &lists, NULL, (jl_method_instance_t*)item, caller);
                i += 1;
            }
            else {
                jl_value_t *callee = i + 1 < n ? jl_svecref(edges, i + 1) : NULL;
                i += 2;
                if (callee == NULL)
                    continue;
                if (jl_is_code_instance(callee))
                    callee = (jl_value_t*)jl_get_ci_mi((jl_code_instance_t*)callee);
                if (jl_is_method_instance(callee))
                    image_backedge_add(table, &lists, item, (jl_method_instance_t*)callee, caller);
            }
        }
    }
    htable_free(&lists);
    // lay the lists out in one memory, each with its callee in the first slot
    size_t nlists = jl_array_nrows(table) / 2, total = 0;
    for (size_t i = 0; i < nlists; i++)
        total += jl_array_nrows((jl_array_t*)jl_array_ptr_ref(table, 2 * i + 1));
    jl_genericmemory_t *mem = jl_alloc_memory_any(total);
    jl_array_t *image_lists = jl_alloc_vec_any(nlists);
    size_t offset = 0;
    for (size_t i = 0; i < nlists; i++) {
        jl_array_t *callers = (jl_array_t*)jl_array_ptr_ref(table, 2 * i + 1);
        size_t n = jl_array_nrows(callers);
        jl_array_t *list = jl_alloc_vec_any(0);
        list->ref.mem = mem;
        list->ref.ptr_or_offset = (void*)((jl_value_t**)mem->ptr + offset);
        list->dimsize[0] = n;
        jl_genericmemory_ptr_set(mem, offset, jl_array_ptr_ref(table, 2 * i));
        for (size_t j = 1; j < n; j++)
            jl_genericmemory_ptr_set(mem, offset + j, jl_array_ptr_ref(callers, j));
        jl_array_ptr_set(image_lists, i, list);
        offset += n;
    }
    return image_lists;
}

static void jl_prune_mi_backedges(jl_array_t *backedges) JL_CANSAFEPOINT JL_GC_DISABLED
{
    if (backedges == NULL)
        return;
    assert(ptrhash_has(&image_owned, backedges) && "pruning an array not made for the image");
    size_t i = 0, ins = 0, n = jl_array_nrows(backedges);
    while (i < n) {
        jl_value_t *invokeTypes;
        jl_code_instance_t *caller;
        i = get_next_edge(backedges, i, &invokeTypes, &caller);
        if (ptrhash_get(&serialization_order, caller) != HT_NOTFOUND)
            ins = set_next_edge(backedges, ins, invokeTypes, caller);
    }
    jl_array_del_end(backedges, n - ins);
    trim_array_memory(backedges);
}

static void jl_prune_tn_backedges(jl_genericmemory_t *table) JL_CANSAFEPOINT JL_GC_DISABLED
{
    assert(ptrhash_has(&image_owned, table) && "pruning a table not made for the image");
    _Atomic(jl_value_t*) *tab = (_Atomic(jl_value_t*)*)table->ptr;
    for (size_t i = 0, n = table->length; i < n; i += 2) {
        jl_array_t *callers = (jl_array_t*)jl_atomic_load_relaxed(&tab[i + 1]);
        if (callers == NULL || jl_array_nrows(callers) == 0)
            continue; // empty or deleted slot
        assert(ptrhash_has(&image_owned, callers) && "pruning an array not made for the image");
        size_t j, ins = 0, l = jl_array_nrows(callers);
        for (j = 0; j < l; j++) {
            jl_value_t *ci = jl_array_ptr_ref(callers, j);
            if (ptrhash_get(&serialization_order, ci) != HT_NOTFOUND)
                jl_array_ptr_set(callers, ins++, ci);
        }
        jl_array_del_end(callers, l - ins);
        trim_array_memory(callers);
        if (ins == 0) {
            // no caller is being serialized: drop the entry (cf. `jl_eqtable_pop`)
            jl_gc_write_atomic(table, tab[i], jl_value_t, jl_nothing, relaxed); // clear the key
            jl_gc_write_atomic(table, tab[i + 1], jl_value_t, NULL, relaxed); // and the value
        }
    }
}

static void jl_prune_mt_backedges(jl_genericmemory_t *allbackedges) JL_CANSAFEPOINT JL_GC_DISABLED
{
    assert(ptrhash_has(&image_owned, allbackedges) && "pruning a table not made for the image");
    for (size_t i = 0, n = allbackedges->length; i < n; i += 2) {
        jl_value_t *tn = jl_genericmemory_ptr_ref(allbackedges, i);
        jl_value_t *table = jl_genericmemory_ptr_ref(allbackedges, i + 1);
        if (tn && tn != jl_nothing && table && table != jl_nothing)
            jl_prune_tn_backedges((jl_genericmemory_t*)table);
    }
}

static void jl_prune_binding_backedges(jl_array_t *backedges) JL_CANSAFEPOINT JL_GC_DISABLED
{
    if (backedges == NULL)
        return;
    assert(ptrhash_has(&image_owned, backedges) && "pruning an array not made for the image");
    size_t i = 0, ins = 0, n = jl_array_nrows(backedges);
    for (i = 0; i < n; i++) {
        jl_value_t *b = jl_array_ptr_ref(backedges, i);
        if (ptrhash_get(&serialization_order, b) != HT_NOTFOUND) {
            jl_array_ptr_set(backedges, ins, b);
            ins++;
        }
    }
    jl_array_del_end(backedges, n - ins);
    trim_array_memory(backedges);
}

static void jl_prune_idset(jl_serializer_state *s, jl_value_t **pkeys, jl_value_t **pkeyset, uint_t (*key_hash)(size_t, jl_value_t*)) JL_CANSAFEPOINT JL_GC_DISABLED
{
    jl_svec_t *keys = (jl_svec_t*)*pkeys;
    jl_genericmemory_t *keyset = (jl_genericmemory_t*)*pkeyset;
    size_t l = jl_svec_len(keys), i;
    arraylist_t keys_list;
    arraylist_new(&keys_list, 0);
    for (i = 0; i < l; i++) {
        jl_value_t *k = jl_svecref(keys, i);
        if (k == jl_nothing)
            continue;
        if (ptrhash_get(&serialization_order, k) != HT_NOTFOUND)
            arraylist_push(&keys_list, k);
    }
    _Atomic(jl_genericmemory_t*)keyset2;
    jl_atomic_store_relaxed(&keyset2, (jl_genericmemory_t*)jl_an_empty_memory_any);
    jl_svec_t *keys2 = jl_alloc_svec_uninit(keys_list.len);
    for (i = 0; i < keys_list.len; i++) {
        jl_binding_t *ref = (jl_binding_t*)keys_list.items[i];
        jl_svecset(keys2, i, ref);
        // a set without an index (none of its keys has a hash) stays without one
        if (keyset != (jl_genericmemory_t*)jl_an_empty_memory_any)
            jl_smallintset_insert(&keyset2, NULL, key_hash, i, (jl_value_t*)keys2);
    }
    arraylist_free(&keys_list);
    // the pruned keys are not serialized
    record_deferred_field_change(s, pkeys, (jl_value_t*)keys2);
    record_deferred_field_change(s, pkeyset, (jl_value_t*)jl_atomic_load_relaxed(&keyset2));
}

static void jl_prune_method_specializations(jl_serializer_state *s, jl_method_t *m) JL_CANSAFEPOINT JL_GC_DISABLED
{
    jl_value_t *specializations = jl_atomic_load_relaxed(&m->specializations);
    if (!jl_is_svec(specializations)) {
        // a single specialization (without a keyset)
        if (ptrhash_get(&serialization_order, specializations) == HT_NOTFOUND)
            specializations = (jl_value_t*)jl_emptysvec;
        record_deferred_field_change(s, (jl_value_t**)&m->specializations, specializations);
        return;
    }
    jl_prune_idset(s, (jl_value_t**)&m->specializations, (jl_value_t**)&m->speckeyset, speccache_hash);
}

static void jl_prune_module_bindings(jl_serializer_state *s, jl_module_t *m) JL_CANSAFEPOINT JL_GC_DISABLED
{
    jl_prune_idset(s, (jl_value_t**)&m->bindings, (jl_value_t**)&m->bindingkeyset, bindingkey_hash);
}

static void strip_slotnames(jl_array_t *slotnames, int n)
{
    // replace slot names with `?`, except unused_sym since the compiler looks at it
    jl_sym_t *questionsym = jl_symbol("?");
    int i;
    for (i = 0; i < n; i++) {
        jl_value_t *s = jl_array_ptr_ref(slotnames, i);
        if (s != (jl_value_t*)jl_unused_sym)
            jl_array_ptr_set(slotnames, i, questionsym);
    }
}

static jl_value_t *strip_codeinfo_meta(jl_method_t *m, jl_value_t *ci_, jl_code_instance_t *codeinst) JL_CANSAFEPOINT
{
    jl_code_info_t *ci = NULL;
    JL_GC_PUSH1(&ci);
    int compressed = 0;
    if (!jl_is_code_info(ci_)) {
        compressed = 1;
        ci = jl_uncompress_ir(m, codeinst, (jl_value_t*)ci_);
    }
    else {
        // strip a copy
        ci = jl_copy_code_info((jl_code_info_t*)ci_);
        jl_gc_write(ci, ci->slotnames, jl_array_t, jl_array_copy(ci->slotnames));
    }
    strip_slotnames(ci->slotnames, jl_array_len(ci->slotnames));
    jl_gc_write(ci, ci->debuginfo, jl_debuginfo_t, jl_nulldebuginfo);
    jl_value_t *ret = (jl_value_t*)ci;
    if (compressed)
        ret = (jl_value_t*)jl_compress_ir(m, ci);
    JL_GC_POP();
    return ret;
}

static void strip_specializations_(jl_method_instance_t *mi) JL_CANSAFEPOINT
{
    assert(jl_is_method_instance(mi));
    jl_code_instance_t *codeinst = jl_atomic_load_relaxed(&mi->cache);
    while (codeinst) {
        jl_value_t *inferred = jl_atomic_load_relaxed(&codeinst->inferred);
        if (inferred && inferred != jl_nothing && !jl_is_uint8(inferred)) {
            if (jl_options.strip_ir) {
                record_field_change((jl_value_t*)codeinst, (jl_value_t**)&codeinst->inferred, jl_nothing);
            }
            else if (jl_options.strip_metadata) {
                jl_value_t *stripped = strip_codeinfo_meta(mi->def.method, inferred, codeinst);
                record_field_change((jl_value_t*)codeinst, (jl_value_t**)&codeinst->inferred, stripped);
            }
        }
        // n.b. `edges` and `debuginfo` are stripped in jl_insert_into_serialization_queue,
        // which covers every serialized CodeInstance regardless of how it is reached
        codeinst = jl_atomic_load_relaxed(&codeinst->next);
    }
    if (jl_options.trim || jl_options.strip_ir) {
        record_field_change((jl_value_t*)mi, (jl_value_t**)&mi->backedges, NULL);
    }
}

static int strip_all_codeinfos__(jl_typemap_entry_t *def, void *_env) JL_CANSAFEPOINT
{
    jl_method_t *m = def->func.method;
    if (m->source) {
        int stripped_ir = 0;
        if (jl_options.strip_ir) {
            int should_strip_ir = jl_options.trim;
            if (!should_strip_ir) {
                if (jl_atomic_load_relaxed(&m->unspecialized)) {
                    jl_code_instance_t *unspec = jl_atomic_load_relaxed(&jl_atomic_load_relaxed(&m->unspecialized)->cache);
                    if (unspec && jl_atomic_load_relaxed(&unspec->invoke)) {
                        // we have a generic compiled version, so can remove the IR
                        should_strip_ir = 1;
                    }
                }
            }
            if (!should_strip_ir) {
                int mod_setting = jl_get_module_compile(m->module);
                if (!(mod_setting == JL_OPTIONS_COMPILE_OFF || mod_setting == JL_OPTIONS_COMPILE_MIN)) {
                    // if the method is declared not to be compiled, keep IR for interpreter
                    should_strip_ir = 1;
                }
            }
            if (should_strip_ir) {
                record_field_change((jl_value_t*)m, &m->source, jl_nothing);
                record_field_change((jl_value_t*)m, (jl_value_t**)&m->roots, NULL);
                stripped_ir = 1;
            }
        }
        if (jl_options.strip_metadata) {
            if (!stripped_ir) {
                record_field_change((jl_value_t*)m, &m->source, strip_codeinfo_meta(m, m->source, NULL));
            }
            jl_array_t *slotnames = jl_uncompress_argnames(m->slot_syms);
            JL_GC_PUSH1(&slotnames);
            int tostrip = jl_array_len(slotnames);
            // for keyword methods, strip only nargs to keep the keyword names at the end for reflection
            if (jl_tparam0(jl_unwrap_unionall(m->sig)) == (jl_value_t*)jl_kwcall_type)
                tostrip = m->nargs;
            strip_slotnames(slotnames, tostrip);
            record_field_change((jl_value_t*)m, &m->slot_syms, jl_compress_argnames(slotnames));
            JL_GC_POP();
        }
    }
    if (jl_options.strip_metadata) {
        record_field_change((jl_value_t*)m, (jl_value_t**)&m->file, (jl_value_t*)jl_empty_sym);
        ptrhash_put(&bits_replace, &m->line, jl_box_int32(0));
        record_field_change((jl_value_t*)m, (jl_value_t**)&m->debuginfo, (jl_value_t*)jl_nulldebuginfo);
    }
    jl_value_t *specializations = jl_atomic_load_relaxed(&m->specializations);
    if (!jl_is_svec(specializations)) {
        strip_specializations_((jl_method_instance_t*)specializations);
    }
    else {
        size_t i, l = jl_svec_len(specializations);
        for (i = 0; i < l; i++) {
            jl_value_t *mi = jl_svecref(specializations, i);
            if (mi != jl_nothing)
                strip_specializations_((jl_method_instance_t*)mi);
        }
    }
    if (jl_atomic_load_relaxed(&m->unspecialized))
        strip_specializations_(jl_atomic_load_relaxed(&m->unspecialized));
    if (jl_options.strip_ir && m->root_blocks)
        record_field_change((jl_value_t*)m, (jl_value_t**)&m->root_blocks, NULL);
    return 1;
}

static int strip_all_codeinfos_mt(jl_methtable_t *mt, void *_env) JL_CANSAFEPOINT
{
    return jl_typemap_visitor(jl_atomic_load_relaxed(&mt->defs), strip_all_codeinfos__, NULL);
}

static void jl_strip_all_codeinfos(jl_array_t *mod_array) JL_CANSAFEPOINT
{
    jl_foreach_reachable_mtable(strip_all_codeinfos_mt, mod_array, NULL);
}

static int strip_module(jl_module_t *m, jl_sym_t *docmeta_sym) JL_CANSAFEPOINT
{
    size_t world = jl_atomic_load_relaxed(&jl_world_counter);
    jl_svec_t *table = jl_atomic_load_relaxed(&m->bindings);
    for (size_t i = 0; i < jl_svec_len(table); i++) {
        jl_binding_t *b = (jl_binding_t*)jl_svecref(table, i);
        if ((void*)b == jl_nothing)
            break;
        jl_sym_t *name = b->globalref->name;
        jl_value_t *v = jl_get_binding_value_in_world(b, world);
        if (v) {
            if (jl_is_module(v)) {
                jl_module_t *child = (jl_module_t*)v;
                if (child != m && child->parent == m && child->name == name) {
                    // this is the original/primary binding for the submodule
                    if (!strip_module(child, docmeta_sym))
                        return 0;
                }
            }
        }
        if (name == docmeta_sym) {
            if (jl_atomic_load_relaxed(&b->value))
                record_field_change((jl_value_t*)b, (jl_value_t**)&b->value, jl_nothing);
            // TODO: this is a pretty stupidly unsound way to do this, but it is way to late here to do this correctly (by calling delete_binding and getting an updated world age then dropping all partitions from older worlds)
            jl_binding_partition_t *bp = jl_atomic_load_relaxed(&b->partitions);
            // The last partition's `next` holds a backreference to `b`, so stop
            // when we reach something that is no longer a partition.
            while (bp && jl_is_binding_partition((jl_value_t*)bp)) {
                if (jl_bkind_is_defined_constant(jl_binding_kind(bp))) {
                    // XXX: bp->kind = PARTITION_KIND_UNDEF_CONST;
                    record_field_change((jl_value_t*)bp, (jl_value_t**)&bp->restriction, NULL);
                }
                bp = jl_atomic_load_relaxed(&bp->next);
            }
        }
    }
    return 1;
}


static void jl_strip_all_docmeta(jl_array_t *mod_array) JL_CANSAFEPOINT
{
    jl_sym_t *docmeta_sym = NULL;
    if (jl_base_module) {
        jl_value_t *docs = jl_get_global(jl_base_module, jl_symbol("Docs"));
        if (docs && jl_is_module(docs)) {
            docmeta_sym = (jl_sym_t*)jl_get_global((jl_module_t*)docs, jl_symbol("META"));
        }
    }
    if (!docmeta_sym)
        return;
    for (size_t i = 0; i < jl_array_nrows(mod_array); i++) {
        jl_module_t *m = (jl_module_t*)jl_array_ptr_ref(mod_array, i);
        assert(jl_is_module(m));
        if (m->parent == m) // some toplevel modules (really just Base) aren't actually
            strip_module(m, docmeta_sym);
    }
}

// --- entry points ---

jl_genericmemory_t *jl_global_roots_list;
jl_genericmemory_t *jl_global_roots_keyset;
static size_t jl_global_roots_max; // slot just past the last key of jl_global_roots_list
jl_mutex_t global_roots_lock;

jl_mutex_t precompile_field_replace_lock;
jl_svec_t *precompile_field_replace JL_GLOBALLY_ROOTED;

static inline jl_value_t *get_checked_fieldindex(const char *name, jl_datatype_t *st, jl_value_t *v, jl_value_t *arg, int mutabl) JL_CANSAFEPOINT
{
    if (mutabl) {
        if (st == jl_module_type)
            jl_error("cannot assign variables in other modules");
        if (!st->name->mutabl)
            jl_errorf("%s: immutable struct of type %s cannot be changed", name, jl_symbol_name(st->name->name));
    }
    size_t idx;
    if (jl_is_long(arg)) {
        idx = jl_unbox_long(arg) - 1;
        if (idx >= jl_datatype_nfields(st))
            jl_bounds_error(v, arg);
    }
    else if (jl_is_symbol(arg)) {
        idx = jl_field_index(st, (jl_sym_t*)arg, 1);
        arg = jl_box_long(idx);
    }
    else {
        jl_value_t *ts[2] = {(jl_value_t*)jl_long_type, (jl_value_t*)jl_symbol_type};
        jl_value_t *t = jl_type_union(ts, 2);
        jl_type_error(name, t, arg);
    }
    if (mutabl && jl_field_isconst(st, idx)) {
        jl_errorf("%s: const field .%s of type %s cannot be changed", name,
                jl_symbol_name((jl_sym_t*)jl_svecref(jl_field_names(st), idx)), jl_symbol_name(st->name->name));
    }
    return arg;
}

JL_DLLEXPORT void jl_set_precompile_field_replace(jl_value_t *val, jl_value_t *field, jl_value_t *newval)
{
    if (!jl_generating_output())
        return;
    jl_datatype_t *st = (jl_datatype_t*)jl_typeof(val);
    jl_value_t *idx = get_checked_fieldindex("setfield!", st, val, field, 1);
    JL_GC_PUSH1(&idx);
    size_t idxval = jl_unbox_long(idx);
    jl_value_t *ft = jl_field_type_concrete(st, idxval);
    if (!jl_isa(newval, ft))
        jl_type_error("setfield!", ft, newval);
    JL_LOCK(&precompile_field_replace_lock);
    if (precompile_field_replace == NULL) {
        precompile_field_replace = jl_alloc_svec(3);
        jl_svecset(precompile_field_replace, 0, jl_alloc_vec_any(0));
        jl_svecset(precompile_field_replace, 1, jl_alloc_vec_any(0));
        jl_svecset(precompile_field_replace, 2, jl_alloc_vec_any(0));
    }
    jl_array_ptr_1d_push((jl_array_t*)jl_svecref(precompile_field_replace, 0), val);
    jl_array_ptr_1d_push((jl_array_t*)jl_svecref(precompile_field_replace, 1), idx);
    jl_array_ptr_1d_push((jl_array_t*)jl_svecref(precompile_field_replace, 2), newval);
    JL_GC_POP();
    JL_UNLOCK(&precompile_field_replace_lock);
}


JL_DLLEXPORT int jl_is_globally_rooted(jl_value_t *val JL_MAYBE_UNROOTED) JL_NOTSAFEPOINT
{
    if (jl_is_datatype(val)) {
        jl_datatype_t *dt = (jl_datatype_t*)val;
        if (jl_unwrap_unionall(dt->name->wrapper) == val)
            return 1;
        return (jl_is_tuple_type(val) ? dt->isconcretetype : !dt->hasfreetypevars); // aka is_cacheable from jltypes.c
    }
    if (jl_is_bool(val) || jl_is_symbol(val) ||
            val == (jl_value_t*)jl_any_type || val == (jl_value_t*)jl_bottom_type || val == (jl_value_t*)jl_core_module)
        return 1;
    if (val == ((jl_datatype_t*)jl_typeof(val))->instance)
        return 1;
    return 0;
}

static jl_value_t *extract_wrapper(jl_value_t *t JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT JL_GLOBALLY_ROOTED
{
    t = jl_unwrap_unionall(t);
    if (jl_is_datatype(t))
        return ((jl_datatype_t*)t)->name->wrapper;
    return NULL;
}

JL_DLLEXPORT jl_value_t *jl_as_global_root(jl_value_t *val, int insert)
{
    if (jl_is_globally_rooted(val))
        return val;
    jl_value_t *tw = extract_wrapper(val);
    if (tw && (val == tw || jl_egal(val, tw)))
        return tw;
    if (jl_is_uint8(val))
        return jl_box_uint8(jl_unbox_uint8(val));
    if (jl_is_int32(val)) {
        int32_t n = jl_unbox_int32(val);
        if ((uint32_t)(n+512) < 1024)
            return jl_box_int32(n);
    }
    else if (jl_is_int64(val)) {
        uint64_t n = jl_unbox_uint64(val);
        if ((uint64_t)(n+512) < 1024)
            return jl_box_int64(n);
    }
    // check table before acquiring lock to reduce writer contention
    jl_value_t *rval = jl_idset_get(jl_global_roots_list, jl_global_roots_keyset, val);
    if (rval)
        return rval;
    JL_LOCK(&global_roots_lock);
    rval = jl_idset_get(jl_global_roots_list, jl_global_roots_keyset, val);
    if (rval) {
        val = rval;
    }
    else if (insert) {
        ssize_t idx;
        jl_global_roots_list = jl_idset_put_key(jl_global_roots_list, val, &jl_global_roots_max, &idx);
        jl_global_roots_keyset = jl_idset_put_idx(jl_global_roots_list, jl_global_roots_keyset, idx);
    }
    else {
        val = NULL;
    }
    JL_UNLOCK(&global_roots_lock);
    return val;
}

// Companion to jl_collect_methtable_from_mod: method tables owned by the worklist
// are serialized without their contents, since all of their (currently valid)
// methods were collected as extext methods, to be re-added and re-activated on
// load by jl_activate_methods, which also restores their dispatch status.
static int jl_prune_internal_mtable(jl_methtable_t *mt, void *env)
{
    (void)env;
    if (jl_object_in_image((jl_value_t*)mt))
        return 1;
    record_field_change((jl_value_t*)mt, (jl_value_t**)&mt->defs, jl_nothing);
    jl_methcache_t *mc = mt->cache;
    record_field_change((jl_value_t*)mc, (jl_value_t**)&mc->cache, jl_nothing);
    record_field_change((jl_value_t*)mc, (jl_value_t**)&mc->leafcache, jl_an_empty_memory_any);
    return 1;
}

// Write a section to the image. The first `skip` bytes of `sec` are not copied:
// Used only when sysimg is written; every other caller passes 0.
//
// If the image stream cannot be grown to fit the section, fail rather than return
// with a truncated section.
static void write_section(ios_t *f, ios_t *sec, size_t align, size_t skip, const char *name) JL_CANSAFEPOINT
{
    size_t payload = sec->size - skip;
    // write_uint writes sizeof(uintptr_t) bytes
    size_t payload_start = LLT_ALIGN(ios_pos(f) + sizeof(uintptr_t), align);
    write_uint(f, payload);
    write_padding(f, LLT_ALIGN(ios_pos(f), align) - ios_pos(f));
    ios_seek(sec, skip);
    ios_copyall(f, sec);
    if ((size_t)ios_pos(f) != payload_start + payload) {
        jl_printf(
            JL_STDERR,
            "ERROR: failed to write system image: the %s section needs %" PRIu64 " bytes at offset %" PRIu64 " "
            "but the stream reached only %" PRIu64 " (out of memory)\n",
            name, (uint64_t)payload, (uint64_t)payload_start, (uint64_t)ios_pos(f)
        );
        jl_exit(1);
    }
    ios_close(sec);
}

// In addition to the system image (where `worklist = NULL`), this can also save incremental images with external linkage
static void jl_save_system_image_to_stream(ios_t *f, jl_array_t *mod_array,
                                           jl_array_t *module_init_order, jl_array_t *worklist, jl_array_t *extext_methods,
                                           jl_array_t *extext_records, jl_array_t *new_ext, jl_query_cache *query_cache) JL_CANSAFEPOINT
{
    htable_new(&serialization_order, 25000);
    htable_new(&field_replace, 0);
    htable_new(&bits_replace, 0);
    htable_new(&object_replace, 0);
#ifndef NDEBUG
    htable_new(&image_owned, 0);
    htable_new(&deferred_fields, 0);
    queueing_done = 0;
#endif
    htable_new(&memory_trims, 0);
    // the replacements recorded below are only reachable from these tables
    int en = jl_gc_enable(0);
    if (worklist)
        jl_foreach_reachable_mtable(jl_prune_internal_mtable, mod_array, NULL);
    jl_nulldebuginfo = (jl_debuginfo_t*)jl_get_global(jl_core_module, jl_symbol("NullDebugInfo"));
    // strip metadata and IR when requested
    if (jl_options.strip_metadata || jl_options.strip_ir) {
        if (jl_options.strip_metadata && jl_nulldebuginfo == NULL)
            jl_errorf("Core.NullDebugInfo required for --strip-metadata option");
        // FIXME: stripping should not rely on objects being installed in the
        // (JIT) cache to be reached for stripping / pruning in this step
        // the AOT-compiled CodeInstances etc. are (partially) provided up-front
        // to the serializer and may not be in the cache at all in this process
        jl_strip_all_codeinfos(mod_array);
        jl_strip_all_docmeta(mod_array);
    }
    // collect needed methods and replace method tables that are in the tags array
    htable_new(&new_methtables, 0);
    arraylist_t MIs;
    arraylist_new(&MIs, 0);
    arraylist_t gvars;
    arraylist_new(&gvars, 0);
    arraylist_t external_fns;
    arraylist_new(&external_fns, 0);
    // prepare hash table with any fields the user wanted us to rewrite during serialization
    if (precompile_field_replace) {
        jl_array_t *vals = (jl_array_t*)jl_svecref(precompile_field_replace, 0);
        jl_array_t *fields = (jl_array_t*)jl_svecref(precompile_field_replace, 1);
        jl_array_t *newvals = (jl_array_t*)jl_svecref(precompile_field_replace, 2);
        size_t i, l = jl_array_nrows(vals);
        assert(jl_array_nrows(fields) == l && jl_array_nrows(newvals) == l);
        for (i = 0; i < l; i++) {
            jl_value_t *val = jl_array_ptr_ref(vals, i);
            size_t field = jl_unbox_long(jl_array_ptr_ref(fields, i));
            jl_value_t *newval = jl_array_ptr_ref(newvals, i);
            jl_datatype_t *st = (jl_datatype_t*)jl_typeof(val);
            size_t offs = jl_field_offset(st, field);
            char *fldaddr = (char*)val + offs;
            if (jl_field_isptr(st, field)) {
                record_field_change(val, (jl_value_t**)fldaddr, newval);
            }
            else if (jl_field_size(st, field) > 0) {
                // replace the bits
                ptrhash_put(&bits_replace, (void*)fldaddr, newval);
                // and any pointers inside
                jl_datatype_t *rty = (jl_datatype_t*)jl_typeof(newval);
                const jl_datatype_layout_t *layout = rty->layout;
                size_t j, np = layout->npointers;
                for (j = 0; j < np; j++) {
                    uint32_t ptr = jl_ptr_offset(rty, j);
                    record_field_change(val, (jl_value_t**)fldaddr + ptr, *(((jl_value_t**)newval) + ptr));
                }
            }
        }
    }

    if (image_code) {
        // Rewrite each MethodInstance's cache to the ordered list of
        // CodeInstances selected for this image (see jl_rewrite_mi_caches).
        jl_array_t *ci_order = (jl_array_t*)jl_svecref(image_code, 1);
        jl_rewrite_mi_caches(jl_array_data(ci_order, jl_code_instance_t*), jl_array_nrows(ci_order));
    }
    if (native_functions) {
        size_t num_gvars, num_external_fns;
        jl_get_llvm_gv_inits(native_functions, &num_gvars, NULL);
        arraylist_grow(&gvars, num_gvars);
        jl_get_llvm_gv_inits(native_functions, &num_gvars, gvars.items);
        jl_get_llvm_external_fns(native_functions, &num_external_fns, NULL);
        arraylist_grow(&external_fns, num_external_fns);
        jl_get_llvm_external_fns(native_functions, &num_external_fns,
                                 (jl_code_instance_t *)external_fns.items);
        if (jl_options.trim) {
            // Record MethodInstances for user-provided code
            jl_array_t *codeinfos = (jl_array_t*)jl_svecref(image_code, 0);
            for (size_t i = 0; i < jl_array_nrows(codeinfos); i++) {
                jl_value_t *item = jl_array_ptr_ref(codeinfos, i);
                if (jl_is_code_instance(item))
                    arraylist_push(&MIs, jl_get_ci_mi((jl_code_instance_t*)item));
            }

            // Record MethodInstances for built-ins (used when dynamically dispatching to a
            // built-in, e.g., in the Core._apply_iterate implementation)
            for (size_t i = 0; i < jl_n_builtins; i++) {
                jl_value_t *builtin = jl_builtin_instances[i];
                if (builtin == NULL)
                    continue;
                jl_method_instance_t *mi = jl_builtin_method_lookup(builtin);
                arraylist_push(&MIs, mi);
            }
        }
    }
    if (jl_options.trim) {
        jl_rebuild_methtables(&MIs, &new_methtables);
    }

    nsym_tag = 0;
    htable_new(&symbol_table, 0);
    htable_new(&fptr_to_id, jl_n_builtins);
    uintptr_t i;
    for (i = 0; i < jl_n_builtins; i++) {
        ptrhash_put(&fptr_to_id, (void*)(uintptr_t)jl_builtin_f_addrs[i], (void*)(i + 2));
    }
    content_dedup_list = jl_alloc_memory_any(0);
    content_dedup_keyset = jl_alloc_memory_any(0);
    content_dedup_max = 0;
    htable_new(&nullptrs, 0);
    arraylist_new(&object_worklist, 0);
    arraylist_new(&serialization_queue, 0);
    ios_t sysimg, const_data, symbols, relocs, gvar_record, fptr_record;
    ios_mem(&sysimg, 0);
    ios_mem(&const_data, 0);
    ios_mem(&symbols, 0);
    ios_mem(&relocs, 0);
    ios_mem(&gvar_record, 0);
    ios_mem(&fptr_record, 0);
    jl_serializer_state s = {0};
    s.query_cache = query_cache;
    s.incremental = !(worklist == NULL);
    s.s = &sysimg;
    s.const_data = &const_data;
    s.symbols = &symbols;
    s.relocs = &relocs;
    s.gvar_record = &gvar_record;
    s.fptr_record = &fptr_record;
    s.ptls = jl_current_task->ptls;
    arraylist_new(&s.memowner_list, 0);
    arraylist_new(&s.memref_list, 0);
    arraylist_new(&s.relocs_list, 0);
    arraylist_new(&s.gctags_list, 0);
    arraylist_new(&s.uniquing_types, 0);
    arraylist_new(&s.uniquing_objs, 0);
    arraylist_new(&s.fixup_types, 0);
    arraylist_new(&s.fixup_objs, 0);
    s.buildid_depmods_idxs = image_to_depmodidx(mod_array);
    s.link_ids_relocs = jl_alloc_array_1d(jl_array_int32_type, 0);
    s.link_ids_gctags = jl_alloc_array_1d(jl_array_int32_type, 0);
    s.link_ids_gvars = jl_alloc_array_1d(jl_array_int32_type, 0);
    s.link_ids_external_fnvars = jl_alloc_array_1d(jl_array_int32_type, 0);
    s.method_roots_list = NULL;
    s.type_supers = NULL;
    s.image_backedges = NULL;
    htable_new(&s.method_roots_index, 0);
    jl_value_t **_tags[NUM_TAGS];
    jl_value_t ***tags = s.incremental ? NULL : _tags;
    if (worklist) {
        s.method_roots_list = jl_alloc_vec_any(0);
        if (STORE_TYPE_SUPERS)
            s.type_supers = jl_alloc_vec_any(0);
        s.worklist_key = jl_worklist_key(worklist);
    }
    else {
        get_tags(_tags);
    }

    jl_bigint_type = jl_base_module ? jl_get_global(jl_base_module, jl_symbol("BigInt")) : NULL;
    if (jl_bigint_type) {
        gmp_limb_size = jl_unbox_long(jl_get_global((jl_module_t*)jl_get_global(jl_base_module, jl_symbol("GMP")),
                                                    jl_symbol("BITS_PER_LIMB"))) / 8;
    }
    jl_genericmemory_t *global_roots_list = NULL;
    jl_genericmemory_t *global_roots_keyset = NULL;

    { // step 1: record values (recursively) that need to go in the image
        size_t i;
        if (worklist == NULL) {
            // write `Core.ARGS` empty
            jl_array_t *args = jl_core_module ? (jl_array_t*)jl_get_global(jl_core_module, jl_symbol("ARGS")) : NULL;
            if (args != NULL && jl_array_len(args) != 0)
                record_object_change((jl_value_t*)args, (jl_value_t*)jl_alloc_array_1d(jl_typeof(args), 0));
            for (i = 0; tags[i] != NULL; i++) {
                jl_value_t *tag = *tags[i];
                jl_queue_for_serialization(&s, tag);
            }
            for (i = 0; i < jl_n_builtins; i++)
                jl_queue_for_serialization(&s, jl_builtin_instances[i]);
#define XX(name, type) jl_queue_for_serialization(&s, (jl_value_t*)jl_##name);
            JL_EXPORTED_DATA_POINTERS(XX)
#undef XX
#define XX(name, type) jl_queue_for_serialization(&s, (jl_value_t*)jl_##name);
            JL_CONST_GLOBAL_VARS(XX)
#undef XX
            jl_queue_for_serialization(&s, s.ptls->root_task->tls);
            // only the modules with an `__init__`
            jl_queue_for_serialization(&s, module_init_order);
        }
        else {
            // Queue the worklist itself as the first item we serialize
            jl_queue_for_serialization(&s, worklist);
            jl_queue_for_serialization(&s, module_init_order);
        }
        // step 1.1: as needed, serialize the data needed for insertion into the running system
        if (extext_methods) {
            // Queue method extensions and their activation records
            jl_queue_for_serialization(&s, extext_methods);
            jl_queue_for_serialization(&s, extext_records);
            // Queue the new specializations
            jl_queue_for_serialization(&s, new_ext);
        }
        jl_serialize_reachable(&s);
        // step 1.2: ensure all gvars are part of the sysimage too
        record_gvars(&s, &gvars);
        record_external_fns(&s, &external_fns);
        if (jl_options.trim)
            record_gvars(&s, &MIs);
        jl_serialize_reachable(&s);
        // Beyond this point, all content should already have been visited, so now we can prune
        // the rest and add some internal root arrays.
        // step 1.3: include some other special roots
        if (s.incremental) {
            // Queue the stored supertypes, now that nothing is on the recursion stack
            // (a supertype's parameters can reach back to the type). They can reach
            // more types whose supertypes are stored, so this repeats until the list
            // stops growing.
            if (s.type_supers) {
                for (i = 1; i < jl_array_nrows(s.type_supers); i += 2) {
                    jl_queue_for_serialization(&s, jl_array_ptr_ref(s.type_supers, i));
                    jl_serialize_reachable(&s);
                }
                jl_queue_for_serialization(&s, s.type_supers);
            }
            // Queue the new roots array
            jl_queue_for_serialization(&s, s.method_roots_list);
            jl_serialize_reachable(&s);
            // Queue the backedges of the code, now that all of it is known
            s.image_backedges = jl_collect_image_backedges(&s);
            jl_queue_for_serialization(&s, s.image_backedges);
            jl_serialize_reachable(&s);
        }
        // step 1.4: prune (garbage collect) special weak references from the jl_global_roots_list
        if (worklist == NULL) {
            global_roots_list = jl_alloc_memory_any(0);
            global_roots_keyset = jl_alloc_memory_any(0);
            size_t global_roots_max = 0;
            for (size_t i = 0; i < jl_global_roots_list->length; i++) {
                jl_value_t *val = jl_genericmemory_ptr_ref(jl_global_roots_list, i);
                if (val && ptrhash_get(&serialization_order, val) != HT_NOTFOUND) {
                    ssize_t idx;
                    global_roots_list = jl_idset_put_key(global_roots_list, val, &global_roots_max, &idx);
                    global_roots_keyset = jl_idset_put_idx(global_roots_list, global_roots_keyset, idx);
                }
            }
            jl_queue_for_serialization(&s, global_roots_list);
            jl_queue_for_serialization(&s, global_roots_keyset);
            jl_serialize_reachable(&s);
        }
#ifndef NDEBUG
        queueing_done = 1;
#endif
        // step 1.5: prune (garbage collect) some special weak references known caches
        for (i = 0; i < serialization_queue.len; i++) {
            jl_value_t *v = (jl_value_t*)serialization_queue.items[i];
            if (jl_is_method(v)) {
                jl_method_t *m = (jl_method_t*)v;
                if (jl_options.trim)
                    jl_prune_method_specializations(&s, m);
                trim_array_memory((jl_array_t*)get_replaceable_field((jl_value_t**)&m->roots, 1));
                trim_array_memory((jl_array_t*)get_replaceable_field((jl_value_t**)&m->root_blocks, 1));
            }
            else if (jl_is_module(v)) {
                if (jl_options.trim)
                    jl_prune_module_bindings(&s, (jl_module_t*)v);
            }
            else if (jl_is_typename(v)) {
                jl_typename_t *tn = (jl_typename_t*)v;
                jl_prune_type_cache_hash(&s, tn);
                jl_prune_type_cache_linear(&s, tn);
            }
            else if (jl_is_method_instance(v)) {
                jl_method_instance_t *mi = (jl_method_instance_t*)v;
                // a uniqued MethodInstance writes no backedges
                if (has_field_change((jl_value_t**)&mi->backedges)) {
                    jl_prune_mi_backedges((jl_array_t*)get_replaceable_field((jl_value_t**)&mi->backedges, 1));
                }
            }
            else if (jl_is_binding(v)) {
                jl_binding_t *b = (jl_binding_t*)v;
                // a uniqued binding writes no backedges
                if (has_field_change((jl_value_t**)&b->backedges)) {
                    jl_prune_binding_backedges((jl_array_t*)get_replaceable_field((jl_value_t**)&b->backedges, 1));
                }
            }
            else if (jl_is_mtable(v)) {
                jl_methtable_t *mt = (jl_methtable_t*)v;
                jl_genericmemory_t *backedges = (jl_genericmemory_t*)get_replaceable_field((jl_value_t**)&mt->backedges, 1);
                if (backedges->length != 0)
                    jl_prune_mt_backedges(backedges);
            }
        }
        assert(deferred_fields.live == 0 && "deferred field left without a value");
    }

    uint32_t external_fns_begin = 0;
    { // step 2: build all the sysimg sections
        write_padding(&sysimg, sizeof(uintptr_t));
        jl_write_values(&s);
        external_fns_begin = write_gvars(&s, &gvars, &external_fns);
    }

    // This ensures that we can use the low bit of addresses for
    // identifying end pointers in gc's eytzinger search.
    write_padding(&sysimg, 4 - (sysimg.size % 4));
    write_padding(&const_data, 4 - (const_data.size % 4));

    if (sysimg.size > ((uintptr_t)1 << RELOC_TAG_OFFSET)) {
        jl_printf(
            JL_STDERR,
            "ERROR: system image too large: sysimg.size is 0x%" PRIxPTR " but the limit is 0x%" PRIxPTR "\n",
            (uintptr_t)sysimg.size,
            ((uintptr_t)1 << RELOC_TAG_OFFSET)
        );
        jl_exit(1);
    }
    if (const_data.size / sizeof(void*) > ((uintptr_t)1 << RELOC_TAG_OFFSET)) {
        jl_printf(
            JL_STDERR,
            "ERROR: system image too large: const_data.size is 0x%" PRIxPTR " but the limit is 0x%" PRIxPTR "\n",
            (uintptr_t)const_data.size,
            ((uintptr_t)1 << RELOC_TAG_OFFSET)*sizeof(void*)
        );
        jl_exit(1);
    }

    // step 3: combine all of the sections into one file
    assert(ios_pos(f) % JL_CACHE_BYTE_ALIGNMENT == 0);
    ssize_t sysimg_offset = ios_pos(f);
    size_t sysimg_size = s.s->size; // write_section closes the stream
    write_section(f, &sysimg, 1, sizeof(uintptr_t), "sysimg"); // align 1: `f` is already cache-aligned; skip sizeof(uintptr_t): write_section will write the actual size
    write_section(f, &const_data, JL_CACHE_BYTE_ALIGNMENT, 0, "const_data"); // realign stream to max-alignment for data
    write_section(f, &symbols, 8, 0, "symbols");

    // Prepare and write the relocations sections, now that the rest of the image is laid out
    char *base = &f->buf[0];
    jl_finish_relocs(base + sysimg_offset, sysimg_size, &s.gctags_list);
    jl_finish_relocs(base + sysimg_offset, sysimg_size, &s.relocs_list);
    jl_write_relocbitmap(s.relocs, sysimg_size, &s.gctags_list);
    jl_write_relocbitmap(s.relocs, sysimg_size, &s.relocs_list);
    jl_write_offsetlist(s.relocs, sysimg_size, &s.memowner_list);
    jl_write_offsetlist(s.relocs, sysimg_size, &s.memref_list);
    if (s.incremental) {
        jl_write_arraylist(s.relocs, &s.uniquing_types);
        jl_write_arraylist(s.relocs, &s.uniquing_objs);
        jl_write_arraylist(s.relocs, &s.fixup_types);
    }
    jl_write_arraylist(s.relocs, &s.fixup_objs);
    write_section(f, &relocs, 8, 0, "relocs");

    write_section(f, &gvar_record, 8, 0, "gvar_record");

    write_section(f, &fptr_record, 8, 0, "fptr_record");

    { // step 4: record locations of special roots
        write_padding(f, LLT_ALIGN(ios_pos(f), 8) - ios_pos(f));
        s.s = f;
        if (worklist == NULL) {
            size_t i;
            for (i = 0; tags[i] != NULL; i++) {
                jl_value_t *tag = *tags[i];
                jl_write_value(&s, tag);
            }
            for (i = 0; i < jl_n_builtins; i++)
                jl_write_value(&s, jl_builtin_instances[i]);
#define XX(name, type) jl_write_value(&s, (jl_value_t*)jl_##name);
            JL_EXPORTED_DATA_POINTERS(XX)
#undef XX
#define XX(name, type) jl_write_value(&s, (jl_value_t*)jl_##name);
            JL_CONST_GLOBAL_VARS(XX)
#undef XX
            jl_write_value(&s, global_roots_list);
            jl_write_value(&s, global_roots_keyset);
            jl_write_value(&s, s.ptls->root_task->tls);
            jl_write_value(&s, module_init_order);
            write_uint32(f, jl_get_gs_ctr());
            size_t world = jl_atomic_load_acquire(&jl_world_counter);
            // assert(world == precompilation_world); // This triggers on a normal build of julia
            write_uint(f, world);
            write_uint(f, jl_typeinf_world);
        }
        else {
            jl_write_value(&s, worklist);
            // save module initialization order
            size_t i, l = jl_array_len(module_init_order);
            for (i = 0; i < l; i++) {
                // verify that all these modules were saved
                assert(ptrhash_get(&serialization_order, jl_array_ptr_ref(module_init_order, i)) != HT_NOTFOUND);
            }
            jl_write_value(&s, module_init_order);
            jl_write_value(&s, extext_methods);
            jl_write_value(&s, extext_records);
            jl_write_value(&s, new_ext);
            jl_write_value(&s, s.method_roots_list);
            jl_write_value(&s, s.type_supers);
            jl_write_value(&s, s.image_backedges);
        }
        write_uint32(f, jl_array_len(s.link_ids_gctags));
        ios_write(f, (char*)jl_array_data(s.link_ids_gctags, uint32_t), jl_array_len(s.link_ids_gctags) * sizeof(uint32_t));
        write_uint32(f, jl_array_len(s.link_ids_relocs));
        ios_write(f, (char*)jl_array_data(s.link_ids_relocs, uint32_t), jl_array_len(s.link_ids_relocs) * sizeof(uint32_t));
        write_uint32(f, jl_array_len(s.link_ids_gvars));
        ios_write(f, (char*)jl_array_data(s.link_ids_gvars, uint32_t), jl_array_len(s.link_ids_gvars) * sizeof(uint32_t));
        write_uint32(f, jl_array_len(s.link_ids_external_fnvars));
        ios_write(f, (char*)jl_array_data(s.link_ids_external_fnvars, uint32_t), jl_array_len(s.link_ids_external_fnvars) * sizeof(uint32_t));
        write_uint32(f, external_fns_begin);
    }

    assert(object_worklist.len == 0);
    arraylist_free(&object_worklist);
    arraylist_free(&serialization_queue);
    arraylist_free(&layout_table);
    arraylist_free(&s.uniquing_types);
    arraylist_free(&s.uniquing_objs);
    arraylist_free(&s.fixup_types);
    arraylist_free(&s.fixup_objs);
    arraylist_free(&s.memowner_list);
    arraylist_free(&s.memref_list);
    arraylist_free(&s.relocs_list);
    arraylist_free(&s.gctags_list);
    arraylist_free(&gvars);
    arraylist_free(&external_fns);
    htable_free(&s.method_roots_index);
    htable_free(&field_replace);
    htable_free(&bits_replace);
    htable_free(&object_replace);
#ifndef NDEBUG
    htable_free(&image_owned);
    htable_free(&deferred_fields);
#endif
    htable_free(&memory_trims);
    htable_free(&serialization_order);
    content_dedup_list = NULL;
    content_dedup_keyset = NULL;
    htable_free(&nullptrs);
    htable_free(&symbol_table);
    htable_free(&fptr_to_id);
    htable_free(&new_methtables);
    nsym_tag = 0;

    jl_gc_enable(en);
}

static int ci_not_internal_cache(jl_code_instance_t *ci)
{
    jl_method_instance_t *mi = jl_get_ci_mi(ci);
    return !(jl_atomic_load_relaxed(&ci->flags) & JL_CI_FLAGS_NATIVE_CACHE_VALID) || jl_object_in_image(mi->def.value);
}

static uint8_t jl_get_toplevel_syntax_version(void) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    jl_module_t *toplevel = (jl_module_t*)jl_get_global_value(jl_base_module, jl_symbol("__toplevel__"), ct->world_age);
    JL_GC_PROMISE_ROOTED(toplevel);
    jl_value_t *syntax_version = jl_get_global_value(toplevel, jl_symbol("_internal_syntax_version"), ct->world_age);
    return jl_unbox_uint8(syntax_version);
}

static void jl_write_header_for_incremental(ios_t *f, jl_array_t *worklist, jl_array_t *mod_array, jl_array_t **udeps, int64_t *srctextpos) JL_CANSAFEPOINT
{
    write_uint8(f, jl_cache_flags());
    // coverage instrumentation of the image, part of the cache identity
    write_uint8(f, jl_image_coverage_config());
    // write the syntax version marker. Note that unlike a VersionNumber, this is
    // private to the serialization format and only needs to be reloaded by the
    // same version of Julia that wrote it. As a result, we don't store the full
    // VersionNumber, only an index of which of the supported syntax versions to
    // select.
    write_uint8(f, jl_get_toplevel_syntax_version());
    // write description of contents (name, uuid, buildid)
    write_worklist_for_header(f, worklist);
    // Determine unique (module, abspath, fsize, hash, mtime) dependencies for the files defining modules in the worklist
    // (see Base._require_dependencies). These get stored in `udeps` and written to the ji-file header
    // (abspath will be converted to a relocatable @depot path before writing, cf. Base.replace_depot_path).
    // Also write Preferences.
    // last word of the dependency list is the end of the data / start of the srctextpos
    *srctextpos = write_dependency_list(f, worklist, udeps);  // srctextpos: position of srctext entry in header index (update later)
    // write description of requirements for loading (modules that must be pre-loaded if initialization is to succeed)
    // this can return errors during deserialize,
    // best to keep it early (before any actual initialization)
    write_mod_list(f, mod_array);
}

JL_DLLEXPORT uint32_t jl_create_system_image(void **_native_data, jl_array_t *worklist,
                                             bool_t emit_split, bool_t compress, ios_t **s,
                                             jl_array_t **udeps JL_REQUIRE_ROOTED_SLOT,
                                             int64_t *srctextpos,
                                             jl_array_t *module_init_order)
{
    JL_TIMING(SYSIMG_DUMP, SYSIMG_DUMP);

    jl_task_t *ct = jl_current_task;
    ios_t *f = (ios_t*)malloc_s(sizeof(ios_t));
    ios_mem(f, 0);

    jl_array_t *mod_array = NULL, *extext_methods = NULL, *extext_records = NULL, *new_ext = NULL, *ext_foreign_cis = NULL;
    int64_t datastartpos = 0;
    jl_value_t *collected = NULL; // svec(codeinfos, ci_order), see jl_collect_and_infer_code
    JL_GC_PUSH6(&mod_array, &extext_methods, &extext_records, &new_ext, &ext_foreign_cis, &collected);

    ext_foreign_cis = jl_alloc_vec_any(0);

    mod_array = jl_get_loaded_modules();  // __toplevel__ modules loaded in this session (from Base.loaded_modules_array)
    // Collect and infer the code to store in the image.
    // A sysimage is inferred when its native code is emitted, a package image always.
    int external_linkage = worklist != NULL; // package images link to the code of other images
    if (worklist || _native_data != NULL) {
        int trim = 0, all = 0;
        jl_array_t *newmodules = NULL, *allmodules = NULL;
        if (worklist) {
            if (suppress_precompile)
                newly_inferred = NULL;
            newmodules = suppress_precompile ? (jl_array_t*)jl_an_empty_vec_any : worklist;
        }
        else {
            trim = jl_options.trim;
            all = jl_options.compile_enabled == JL_OPTIONS_COMPILE_ALL;
            allmodules = mod_array;
        }
        collected = jl_collect_and_infer_code(trim, external_linkage, jl_atomic_load_acquire(&jl_world_counter),
                                              allmodules, newmodules, all, module_init_order, ext_foreign_cis);
        image_code = collected;
    }
    if (_native_data != NULL)
        *_native_data = jl_create_native((jl_array_t*)jl_svecref(collected, 0), external_linkage);

    int64_t checksumpos;
    if (worklist) {
        uint32_t flags = JI_FLAG_PKGIMAGE | (emit_split ? JI_FLAG_SPLIT : 0);
        // an image without code gets no shared library, so loading it does not open one,
        // and its .ji is left uncompressed so that it can be mapped like any other .ji
        if (_native_data != NULL && emit_split && jl_native_code_is_empty(*_native_data)) {
            flags |= JI_FLAG_NO_NATIVE;
            compress = 0;
        }
        checksumpos = write_header(f, flags);
        jl_write_header_for_incremental(f, worklist, mod_array, udeps, srctextpos);
    }
    else {
        checksumpos = write_header(f, emit_split ? JI_FLAG_SPLIT : 0);
    }
    if (_native_data != NULL)
        native_functions = *_native_data;

    jl_gc_collect(JL_GC_FULL);
    jl_gc_collect(JL_GC_INCREMENTAL);   // sweep finalizers
    // Make sure we don't run any Julia code concurrently after this point
    // since it will invalidate our serialization preparations
    jl_gc_enable_finalizers(ct, 0);
    assert((ct->reentrant_timing & 0b1110) == 0);
    ct->reentrant_timing |= 0b1000;
    if (worklist) {
        // new_exts: [code_instances, ...], anything to add to the image just for side-effects
        // Save the inferred code from newly inferred, external methods
        // Keep the collected code instances that are possibly not referenced
        // via any other way but valid for the Method cache field of an external method
        new_ext = jl_alloc_vec_any(0);
        jl_array_t *codeinfos = (jl_array_t*)jl_svecref(collected, 0);
        for (size_t i = 0; i < jl_array_nrows(codeinfos); i++) {
            jl_value_t *item = jl_array_ptr_ref(codeinfos, i);
            if (!jl_is_code_instance(item))
                continue;
            jl_code_instance_t *ci = (jl_code_instance_t*)item;
            // code from another image stays there
            if (jl_atomic_load_relaxed(&ci->flags) & JL_CI_FLAGS_FROM_IMAGE)
                continue;
            if (ci_not_internal_cache(ci))
                jl_array_ptr_1d_push(new_ext, item);
        }
        // Merge foreign & external CIs
        size_t n_ext = jl_array_nrows(ext_foreign_cis);
        for (size_t i = 0; i < n_ext; i++)
            jl_array_ptr_1d_push(new_ext, jl_array_ptr_ref(ext_foreign_cis, i));
        ext_foreign_cis = NULL; // not needed anymore, free it

        // Collect method extensions
        // extext_methods: worklist-owned "extending external" methods added to functions owned by modules outside the worklist
        // extext_records: in parallel, the ext_backinterferences of each (or nothing)
        extext_methods = jl_alloc_vec_any(0);
        extext_records = jl_alloc_vec_any(0);
        jl_collect_extext_methods(extext_methods, extext_records, mod_array);

        if (emit_split) {
            jl_clone_targets_t targets = jl_get_llvm_clone_targets(jl_options.cpu_target);
            write_uint32(f, targets.data_size);
            ios_write(f, (const char *)targets.data, targets.data_size);
            jl_free_clone_targets(&targets);
        }
        else {
            write_uint32(f, 0);
        }
    }

    write_padding(f, LLT_ALIGN(ios_pos(f), JL_CACHE_BYTE_ALIGNMENT) - ios_pos(f));
    datastartpos = ios_pos(f);

    jl_query_cache query_cache;
    init_query_cache(&query_cache);
    jl_save_system_image_to_stream(f, mod_array, module_init_order, worklist, extext_methods, extext_records, new_ext, &query_cache);
    if (_native_data != NULL)
        native_functions = NULL;
    image_code = NULL;
    // make sure we don't run any Julia code concurrently before this point
    // Re-enable running julia code for postoutput hooks, atexit, etc.
    jl_gc_enable_finalizers(ct, 1);
    ct->reentrant_timing &= ~0b1000u;

    int64_t dataendpos = ios_pos(f);
    uint32_t checksum = checksumpos ? jl_crc32c(0, &f->buf[datastartpos], dataendpos - datastartpos) : 0;

    if (compress) {
        size_t heap_size = dataendpos - datastartpos;
        size_t bound = ZSTD_compressBound(heap_size);
        char *buf = (char *)malloc(bound);
        size_t comp_size = ZSTD_compress(buf, bound, f->buf + datastartpos, heap_size, 15);
        if (ZSTD_isError(comp_size))
            jl_errorf("compression of system image failed: %s", ZSTD_getErrorName(comp_size));
        ios_trunc(f, datastartpos);
        ios_seek(f, datastartpos);
        ios_write(f, buf, comp_size);
        free(buf);
        dataendpos = ios_pos(f);
    }

    // Go back and update the checksum in the header
    ios_seek(f, checksumpos);
    write_uint32(f, checksum);
    write_uint64(f, datastartpos);
    write_uint64(f, dataendpos);
    ios_seek(f, dataendpos);

    destroy_query_cache(&query_cache);

    JL_GC_POP();
    *s = f;
    return checksum;
}

#ifdef JL_LIBRARY_STATIC
// The sysimage is linked into the same binary as libjulia-internal, so the
// static linker resolves its symbols and `handle` is unused.
extern const char jl_system_image_data[];
extern const size_t jl_system_image_size;
extern const uint32_t jl_system_image_checksum;
extern const jl_image_pointers_t jl_image_pointers;

#define JL_IMAGE_SYM(handle, name, out) (*(void **)(out) = (void *)&name)
#else
#define JL_IMAGE_SYM(handle, name, out) jl_dlsym(handle, #name, (void **)(out), 1, 0)
#endif

// Takes in a path of the form "usr/lib/julia/sys.so"
JL_DLLEXPORT jl_image_buf_t jl_preload_sysimg(const char *fname)
{
    if (jl_sysimage_buf.kind != JL_IMAGE_KIND_NONE)
        return jl_sysimage_buf;

#ifdef JL_LIBRARY_STATIC
    // the sysimage is linked into this binary; nothing is loaded from `fname`
    return jl_set_sysimg_so(NULL);
#endif

    char *dot = (char*) strrchr(fname, '.');
    int is_ji = (dot && !strcmp(dot, ".ji"));

    if (is_ji) {
        // .ji extension => load .ji file only
        ios_t f;

        if (ios_file(&f, fname, 1, 0, 0, 0) == NULL)
            jl_errorf("System image file \"%s\" not found.", fname);
        ios_bufmode(&f, bm_none);

        ios_seek_end(&f);
        size_t len = ios_pos(&f);
        char *sysimg = (char*)jl_gc_perm_alloc(len, 0, 64, 0);
        jl_gc_notify_image_alloc(sysimg, len);
        ios_seek(&f, 0);

        if (ios_readall(&f, sysimg, len) != len)
            jl_errorf("Error reading system image file.");

        ios_close(&f);

        jl_sysimage_buf = (jl_image_buf_t) {
            .kind = JL_IMAGE_KIND_JI,
            .pointers = NULL,
            .data = sysimg,
            .size = len,
            .base = 0,
        };
        return jl_sysimage_buf;
    }
    else {
        // Get handle to sys.so
        return jl_set_sysimg_so(jl_dlopen_e(fname, JL_RTLD_LOCAL | JL_RTLD_NOW));
    }
}

static void jl_image_load_metadata(void *handle, jl_image_buf_t *image)
{
    JL_IMAGE_SYM(handle, jl_image_pointers, &image->pointers);
    uint32_t *pchecksum;
    JL_IMAGE_SYM(handle, jl_system_image_checksum, &pchecksum);
    image->heap_checksum = *pchecksum;
    // only present if the image was built with coverage counters
    jl_dlsym(handle, "jl_image_coverage", (void **)&image->coverage, 0, 0);
}

JL_DLLEXPORT void jl_image_unpack_uncomp(void *handle, jl_image_buf_t *image)
{
    size_t *plen;
    JL_IMAGE_SYM(handle, jl_system_image_size, &plen);
    JL_IMAGE_SYM(handle, jl_system_image_data, &image->data);
    image->size = *plen;
    jl_image_load_metadata(handle, image);
}

// Allocate a page-aligned buffer of at least `size` bytes, preferring
// large/huge pages when available.
static char *jl_image_alloc_pages(size_t size)
{
    size_t page_size = jl_getpagesize(); /* jl_page_size is not set yet when loading sysimg */
    size_t aligned_size = LLT_ALIGN(size, page_size);
    char *data = NULL;
    int fail = 0;
#if defined(_OS_WINDOWS_)
    size_t large_page_size = GetLargePageMinimum();
    if (large_page_size > 0 && size > 4 * large_page_size) {
        size_t large_aligned_size = LLT_ALIGN(size, large_page_size);
        data = (char *)VirtualAlloc(NULL, large_aligned_size,
                                    MEM_COMMIT | MEM_RESERVE | MEM_LARGE_PAGES,
                                    PAGE_READWRITE);
    }
    if (!data) {
        /* Try small pages if large pages failed. */
        data = (char *)VirtualAlloc(NULL, aligned_size, MEM_COMMIT | MEM_RESERVE,
                                    PAGE_READWRITE);
    }
    fail = !data;
#else
    data = (char *)mmap(NULL, aligned_size, PROT_READ | PROT_WRITE,
                        MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    fail = data == (void *)-1;
#endif
    if (fail) {
        const char *err;
#if defined(_OS_WINDOWS_)
        char err_buf[256];
        win32_formatmessage(GetLastError(), err_buf, sizeof(err_buf));
        err = err_buf;
#else
        err = strerror(errno);
#endif
        jl_safe_printf("ERROR: failed to allocate memory for system image: %s\n", err);
        abort();
    }
    return data;
}

// Decompress a compressed image payload found after the .ji header in data, and
// return a buffer containing the uncompressed header and payload.
static void jl_image_decompress(jl_image_buf_t *image, char *data, size_t len) JL_CANSAFEPOINT
{
    ios_t f;
    uint32_t flags = 0;
    int64_t datastartpos = 0, dataendpos = 0;
    ios_static_buffer(&f, data, len);
    // Only parse the header here; for incremental images the dependency
    // modules are not known yet, so the full cache validation happens later,
    // against the decompressed buffer.
    uint32_t checksum;
    int err = jl_read_verify_header(&f, &flags, &checksum, &dataendpos, &datastartpos);
    if (err != 0)
        jl_error("Precompile file header verification checks failed.");
    if (image->is_split && checksum != image->heap_checksum)
        jl_error("Image checksum mismatch: the heap image (.ji) was not "
                 "compiled for use with this native image.");
    // jl_read_verify_header leaves the stream just past the dataendpos field
    int64_t dataendpos_fieldpos = ios_pos(&f) - sizeof(uint64_t);

    char *comp_data = data + datastartpos;
    size_t comp_len = dataendpos - datastartpos;
    unsigned long long heap_size = ZSTD_getFrameContentSize(comp_data, comp_len);
    if (heap_size == ZSTD_CONTENTSIZE_UNKNOWN || heap_size == ZSTD_CONTENTSIZE_ERROR)
        jl_error("Compressed heap image is corrupt.");
    image->size = datastartpos + heap_size;
    image->data = jl_image_alloc_pages(image->size);

    // Copy the uncompressed header, updating its recorded end of the payload
    // to account for decompression
    memcpy((void *)image->data, data, datastartpos);
    int64_t new_dataendpos = image->size;
    memcpy((void *)(image->data + dataendpos_fieldpos), &new_dataendpos, sizeof(uint64_t));
    size_t res = ZSTD_decompress((void *)(image->data + datastartpos), heap_size,
                                 comp_data, comp_len);
    if (ZSTD_isError(res))
        jl_errorf("Failed to decompress heap image: %s", ZSTD_getErrorName(res));
    if (res != heap_size)
        jl_error("Decompressed heap image has unexpected size.");
}

JL_DLLEXPORT void jl_image_unpack_zstd(void *handle, jl_image_buf_t *image) JL_CANSAFEPOINT
{
    size_t *plen;
    char *data;
    JL_IMAGE_SYM(handle, jl_system_image_size, &plen);
    JL_IMAGE_SYM(handle, jl_system_image_data, &data);
    jl_image_load_metadata(handle, image);
    jl_image_decompress(image, data, *plen);

    size_t page_size = jl_getpagesize();
    size_t len = (*plen) & ~(page_size - 1);
#ifdef _OS_WINDOWS_
    if (len)
        VirtualFree((void *)data, len, MEM_RELEASE);
#else
    munmap((void *)data, len);
#endif
}

#if !defined(_OS_WINDOWS_) && defined(MADV_HUGEPAGE)
// Return the file offset of the end of the object section of a split .ji, or `size`
// if the header cannot be read.
static size_t jl_image_split_ji_objects_end(ios_t *s, size_t size) JL_CANSAFEPOINT
{
    uint32_t flags, checksum;
    int64_t datastartpos = 0, dataendpos = 0;
    if (jl_read_verify_header(s, &flags, &checksum, &dataendpos, &datastartpos) != 0 ||
        datastartpos <= 0 || (size_t)datastartpos >= size || ios_seek(s, datastartpos) != 0)
        return size;
    uint64_t sizeof_sysdata = read_uint64(s);
    if (sizeof_sysdata >= size - datastartpos - sizeof(uint64_t))
        return size;
    return datastartpos + sizeof(uint64_t) + sizeof_sysdata;
}
#endif

static size_t jl_image_read_split_ji(const char *ji_path, void *handle, char **dest, int use_mmap, uint32_t *heap_checksum) JL_CANSAFEPOINT;

// Returns 0, with *dest NULL, if the .ji of a package image was not written with this .so.
static size_t jl_image_get_split_ji(void *handle, char **dest, int use_mmap) JL_CANSAFEPOINT
{
    const char *lib_path = jl_pathname_for_handle(handle);
    if (!lib_path)
        jl_error("unable to find path to native image\n");

    // Replace the file extension with ".ji". The "extension" starts at the
    // first '.' after the last path separator, so e.g. "/foo/bar/baz.so.1.2.3"
    // becomes "/foo/bar/baz.ji".
    char ji_path[JL_PATH_MAX];
    const char *basename = lib_path;
    for (const char *p = lib_path; *p; p++) {
#ifdef _OS_WINDOWS_
        if (*p == '/' || *p == '\\')
#else
        if (*p == '/')
#endif
            basename = p + 1;
    }
    const char *dot_pos = strchr(basename, '.');
    int ji_path_len = dot_pos ? dot_pos - lib_path : strlen(lib_path);
    if (ji_path_len > JL_PATH_MAX - 4)
        abort();
    memcpy(ji_path, lib_path, ji_path_len);
    snprintf(ji_path + ji_path_len, sizeof ji_path - ji_path_len, ".ji");
#ifdef _OS_WINDOWS_
    free((char *)lib_path);
#endif
    return jl_image_read_split_ji(ji_path, handle, dest, use_mmap, NULL);
}

// Read the split .ji at `ji_path`. With its native image `handle`, first check that the .ji
// was written with it; without one, store the checksum from its header in `heap_checksum`.
static size_t jl_image_read_split_ji(const char *ji_path, void *handle, char **dest, int use_mmap, uint32_t *heap_checksum) JL_CANSAFEPOINT
{
    ios_t s;
    size_t size;
    uint32_t flags = 0, checksum = 0;
    int64_t dataendpos = 0, datastartpos = 0;
    if (!ios_file(&s, ji_path, 1, 0, 0, 0)) {
        if (!handle) { // let the caller report it
            *dest = NULL;
            return 0;
        }
        goto error;
    }
    size = ios_filesize(&s);

    if (jl_read_verify_header(&s, &flags, &checksum, &dataendpos, &datastartpos) == 0) {
        if (heap_checksum)
            *heap_checksum = checksum;
        // without a native image, only an image that was written without code can be restored
        if (!handle && !(flags & JI_FLAG_NO_NATIVE)) {
            ios_close(&s);
            *dest = NULL;
            return 0;
        }
        // check that the .ji matches the .so before reading all of it
        if (handle) {
            uint32_t *pchecksum;
            JL_IMAGE_SYM(handle, jl_system_image_checksum, &pchecksum);
            if (checksum != *pchecksum) {
                ios_close(&s);
                if (!(flags & JI_FLAG_PKGIMAGE))
                    jl_error("Image checksum mismatch: the heap image (.ji) was not "
                             "compiled for use with this native image.");
                *dest = NULL;
                return 0;
            }
        }
    }
    ios_seek(&s, 0);

    if (use_mmap) {
#ifdef _OS_WINDOWS_
        HANDLE hdl = (HANDLE)_get_osfhandle(s.fd);
        HANDLE map = CreateFileMapping(hdl, NULL, PAGE_WRITECOPY, 0, 0, NULL);
        if (!map)
            goto error;
        *dest = (char *)MapViewOfFile(map, FILE_MAP_COPY, 0, 0, size);
        CloseHandle(map);
        if (!*dest)
            goto error;
#elif defined(MADV_HUGEPAGE)
        // Relocation writes to every page of the object section, and in a private file
        // mapping each of those writes takes a copy-on-write fault, so read that part
        // into anonymous memory backed by huge pages. The sections after it are mostly
        // read-only or never touched, so keep them file-backed.
        size_t readsize = LLT_ALIGN(jl_image_split_ji_objects_end(&s, size), jl_getpagesize());
        if (readsize > size)
            readsize = size;
        char *addr = pkgimage_range_alloc(size);
        *dest = (char *)mmap(addr, size, PROT_READ | PROT_WRITE,
                             MAP_PRIVATE | MAP_ANONYMOUS | (addr ? MAP_FIXED : 0), -1, 0);
        if (*dest == MAP_FAILED)
            goto error;
        madvise(*dest, readsize, MADV_HUGEPAGE);
        if (readsize < size &&
            mmap(*dest + readsize, size - readsize, PROT_READ | PROT_WRITE,
                 MAP_PRIVATE | MAP_FIXED, s.fd, readsize) == MAP_FAILED)
            goto error;
        if (ios_seek(&s, 0) != 0)
            goto error;
        ios_bufmode(&s, bm_none);
        if (ios_readall(&s, *dest, readsize) != readsize)
            goto error;
#else
        char *addr = pkgimage_range_alloc(size);
        *dest = (char *)mmap(addr, size, PROT_READ | PROT_WRITE,
                             MAP_PRIVATE | (addr ? MAP_FIXED : 0), s.fd, 0);
        if (*dest == MAP_FAILED)
            goto error;
#endif
    }
    else {
        *dest = (char *)malloc(size);
        if (*dest == NULL)
            goto error;
        ios_bufmode(&s, bm_none);
        if (ios_readall(&s, *dest, size) != size)
            goto error;
    }

    ios_close(&s);
    return size;

error:
    jl_printf(JL_STDERR, "unable to load .ji associated with native image: %s\n", ji_path);
    abort();
}

JL_DLLEXPORT void jl_image_unpack_split(void *handle, jl_image_buf_t *image) JL_CANSAFEPOINT
{
    image->size = jl_image_get_split_ji(handle, (char **)&image->data, 1);
    image->is_split = 1;
    jl_image_load_metadata(handle, image);
}

JL_DLLEXPORT void jl_image_unpack_split_zstd(void *handle, jl_image_buf_t *image) JL_CANSAFEPOINT
{
    char *comp_data;
    size_t comp_size = jl_image_get_split_ji(handle, &comp_data, 0);
    image->is_split = 1;
    jl_image_load_metadata(handle, image);
    if (comp_data == NULL) // checksum mismatch
        return;
    jl_image_decompress(image, comp_data, comp_size);
    free(comp_data);
}

// Compute the load address of the image containing `addr`
static intptr_t jl_image_base(const void *addr) JL_NOTSAFEPOINT
{
#ifdef _OS_WINDOWS_
    // an HMODULE is the load address of the module
    return (intptr_t)jl_find_dynamic_library_by_addr((void*)addr, /* throw_err */ 0, /* close */ 0);
#else
    Dl_info dlinfo;
    if (dladdr((void*)addr, &dlinfo) != 0)
        return (intptr_t)dlinfo.dli_fbase;
    return 0;
#endif
}

// From a shared library handle, verify consistency and return a jl_image_buf_t
static jl_image_buf_t get_image_buf(void *handle, int is_pkgimage) JL_NOTSAFEPOINT
{
    jl_image_buf_t image = {
        .kind = JL_IMAGE_KIND_SO,
        .pointers = NULL,
        .data = NULL,
        .size = 0,
        .base = 0,
        .is_split = 0,
    };

#ifdef JL_LIBRARY_STATIC
    // `handle` is ignored: the sysimage is linked in (see JL_IMAGE_SYM) and
    // pkgimages cannot be loaded into a static libjulia-internal
    assert(!is_pkgimage);
    (*jl_image_unpack)(NULL, &image);
#else
    // verify that the linker resolved the symbols in this image against ourselves (libjulia-internal)
    typedef void** (JL_NOTSAFEPOINT *jl_RTLD_DEFAULT_handle_func_t)(void);
    jl_RTLD_DEFAULT_handle_func_t get_jl_RTLD_DEFAULT_handle_addr = NULL;
    if (handle != jl_RTLD_DEFAULT_handle) {
        int symbol_found = jl_dlsym(handle, "get_jl_RTLD_DEFAULT_handle_addr", (void **)&get_jl_RTLD_DEFAULT_handle_addr, 0, 0);
        if (!symbol_found || (void*)&jl_RTLD_DEFAULT_handle != (get_jl_RTLD_DEFAULT_handle_addr()))
            jl_error("Image file failed consistency check: maybe opened the wrong version?");
    }

    // verification passed, lookup the buffer pointers
    jl_image_unpack_func_t *unpack;
    jl_dlsym(handle, "jl_image_unpack", (void **)&unpack, 1, 0);
    (*unpack)(handle, &image);
#endif
    image.base = jl_image_base(image.pointers);

    return image;
}

// Allow passing in a module handle directly, rather than a path
JL_DLLEXPORT jl_image_buf_t jl_set_sysimg_so(void *handle)
{
    if (jl_sysimage_buf.kind != JL_IMAGE_KIND_NONE)
        return jl_sysimage_buf;

#ifdef JL_LIBRARY_STATIC
    // the linked-in sysimage is used regardless of `handle` (see get_image_buf);
    // record the binary containing it as the image file
    const char *path = jl_pathname_for_symbol((void*)&jl_image_pointers);
    if (path != NULL && path[0] == '\0') // ELF reports the main executable as ""
        path = jl_options.julia_bin;
    if (path != NULL)
        jl_options.image_file = path;
#endif
    jl_sysimage_buf = get_image_buf(handle, /* is_pkgimage */ 0);
    return jl_sysimage_buf;
}

#ifndef JL_NDEBUG
// skip the performance optimizations of jl_types_equal and just use subtyping directly
// one of these types is invalid - that's why we're doing the recache type operation
// static int jl_invalid_types_equal(jl_datatype_t *a, jl_datatype_t *b)
// {
//     return jl_subtype((jl_value_t*)a, (jl_value_t*)b) && jl_subtype((jl_value_t*)b, (jl_value_t*)a);
// }
#endif

// When an image is loaded with ignore_native, all subsequent image loads must ignore
// native code in the cache-file since we can't gurantuee that there are no call edges
// into the native code of the image. See https://github.com/JuliaLang/julia/pull/52123#issuecomment-1959965395.
int IMAGE_NATIVE_CODE_TAINTED = 0;

// TODO: This should possibly be in Julia
static int jl_validate_binding_partition(jl_binding_t *b, jl_binding_partition_t *bpart, size_t mod_idx, int unchanged_implicit, int no_replacement) JL_CANSAFEPOINT
{
    if (jl_atomic_load_relaxed(&bpart->max_world) != ~(size_t)0)
        return 1;
    size_t raw_kind = bpart->kind;
    enum jl_partition_kind kind = (enum jl_partition_kind)(raw_kind & PARTITION_MASK_KIND);
    if (!unchanged_implicit && jl_bkind_is_some_implicit(kind)) {
        // TODO: Should we actually update this in place or delete it from the partitions list
        // and allocate a fresh bpart?
        jl_update_loaded_bpart(b, bpart);
        bpart->kind |= (raw_kind & PARTITION_MASK_FLAG);
        if (jl_atomic_load_relaxed(&bpart->min_world) > jl_require_world)
            goto invalidated;
    }
    {
        if (!jl_bkind_is_some_explicit_import(kind) && kind != PARTITION_KIND_IMPLICIT_GLOBAL)
            return 1;
        jl_binding_t *imported_binding = (jl_binding_t*)bpart->restriction;
        jl_binding_partition_t *latest_imported_bpart = jl_atomic_load_relaxed(&imported_binding->partitions);
        if (no_replacement)
            goto add_backedge;
        if (!latest_imported_bpart)
            return 1;
        if (jl_atomic_load_relaxed(&latest_imported_bpart->min_world) <=
            jl_atomic_load_relaxed(&bpart->min_world)) {
    add_backedge:
            // Imported binding is still valid
            if ((kind == PARTITION_KIND_EXPLICIT || kind == PARTITION_KIND_IMPORTED) &&
                    external_blob_index((jl_value_t*)imported_binding) != mod_idx) {
                jl_add_binding_backedge(imported_binding, (jl_value_t*)b);
            }
            return 1;
        }
        else {
            // Binding partition was invalidated
            assert(jl_atomic_load_relaxed(&bpart->min_world) == jl_require_world);
            jl_atomic_store_relaxed(&bpart->min_world,
                jl_atomic_load_relaxed(&latest_imported_bpart->min_world));
        }
    }
invalidated:
    // We need to go through and re-validate any bindings in the same image that
    // may have imported us.
    if (b->backedges) {
        JL_LOCK(&b->globalref->mod->lock);
        for (size_t i = 0; i < jl_array_len(b->backedges); i++) {
            jl_value_t *edge = jl_array_ptr_ref(b->backedges, i);
            if (!jl_is_binding(edge))
                continue;
            jl_binding_t *bedge = (jl_binding_t*)edge;
            if (!jl_atomic_load_relaxed(&bedge->partitions))
                continue;
            JL_UNLOCK(&b->globalref->mod->lock);
            jl_validate_binding_partition(bedge, jl_atomic_load_relaxed(&bedge->partitions), mod_idx, 0, 0);
            JL_LOCK(&b->globalref->mod->lock);
        }
        JL_UNLOCK(&b->globalref->mod->lock);
    }
    if (bpart->kind & PARTITION_FLAG_EXPORTED) {
        jl_module_t *mod = b->globalref->mod;
        jl_sym_t *name = b->globalref->name;
        JL_LOCK(&mod->lock);
        jl_atomic_store_release(&mod->export_set_changed_since_require_world, 1);
        if (mod->usings_backedges != jl_nothing) {
            for (size_t i = 0; i < jl_array_len(mod->usings_backedges); i++) {
                jl_module_t *edge = (jl_module_t*)jl_array_ptr_ref(mod->usings_backedges, i);
                jl_binding_t *importee = jl_get_module_binding(edge, name, 0);
                if (!importee)
                    continue;
                if (!jl_atomic_load_relaxed(&importee->partitions))
                    continue;
                JL_UNLOCK(&mod->lock);
                jl_validate_binding_partition(importee, jl_atomic_load_relaxed(&importee->partitions), mod_idx, 0, 0);
                JL_LOCK(&mod->lock);
            }
        }
        JL_UNLOCK(&mod->lock);
        return 0;
    }
    return 1;
}

static int all_usings_unchanged_implicit(jl_module_t *mod)
{
    int unchanged_implicit = 1;
    for (size_t i = 0; unchanged_implicit && i < module_usings_length(mod); i++) {
        jl_module_t *usee = module_usings_getmod(mod, i);
        unchanged_implicit &= !jl_atomic_load_acquire(&usee->export_set_changed_since_require_world);
    }
    return unchanged_implicit;
}

static void jl_restore_system_image_from_stream_(ios_t *f, jl_image_t *image,
                                                 jl_array_t *depmods, uint32_t checksum,
                                /* outputs */    jl_array_t **restored JL_REQUIRE_ROOTED_SLOT,
                                                 jl_array_t **init_order JL_REQUIRE_ROOTED_SLOT,
                                                 jl_array_t **extext_methods JL_REQUIRE_ROOTED_SLOT,
                                                 jl_array_t **extext_records JL_REQUIRE_ROOTED_SLOT,
                                                 jl_array_t **internal_methods JL_REQUIRE_ROOTED_SLOT,
                                                 jl_array_t **method_roots_list JL_REQUIRE_ROOTED_SLOT,
                                                 jl_array_t **image_backedges JL_REQUIRE_ROOTED_SLOT,
                                                 pkgcachesizes *cachesizes,
                                                 image_metadata_t **meta_out) JL_CANSAFEPOINT JL_GC_DISABLED
{
    jl_task_t *ct = jl_current_task;
    int en = jl_gc_enable(0);
    ios_t sysimg, const_data, symbols, relocs, gvar_record, fptr_record;
    jl_serializer_state s = {0};
    s.incremental = restored != NULL; // n_linkage_blobs() > 0;
    s.image = image;
    s.s = NULL;
    s.const_data = &const_data;
    s.symbols = &symbols;
    s.relocs = &relocs;
    s.gvar_record = &gvar_record;
    s.fptr_record = &fptr_record;
    s.ptls = ct->ptls;
    jl_value_t **_tags[NUM_TAGS];
    jl_value_t ***tags = s.incremental ? NULL : _tags;
    if (!s.incremental)
        get_tags(_tags);

    htable_t new_dt_objs;
    htable_new(&new_dt_objs, 0);
    arraylist_new(&deser_sym, 0);

    if (jl_options.use_sysimage_native_code != JL_OPTIONS_USE_SYSIMAGE_NATIVE_CODE_YES || IMAGE_NATIVE_CODE_TAINTED) {
        memset(&image->fptrs, 0, sizeof(image->fptrs));
        image->gvars_base = NULL;
        IMAGE_NATIVE_CODE_TAINTED = 1;
    }

    // step 1: read section map
    assert(ios_pos(f) == 0 && f->bm == bm_mem);
    size_t sizeof_sysdata = read_uint(f);
    ios_static_buffer(&sysimg, f->buf, sizeof_sysdata + sizeof(uintptr_t));
    ios_skip(f, sizeof_sysdata);

    size_t sizeof_constdata = read_uint(f);
    // realign stream to max-alignment for data
    ios_seek(f, LLT_ALIGN(ios_pos(f), JL_CACHE_BYTE_ALIGNMENT));
    ios_static_buffer(&const_data, f->buf + f->bpos, sizeof_constdata);
    ios_skip(f, sizeof_constdata);

    size_t sizeof_sysimg = f->bpos;

    size_t sizeof_symbols = read_uint(f);
    ios_seek(f, LLT_ALIGN(ios_pos(f), 8));
    ios_static_buffer(&symbols, f->buf + f->bpos, sizeof_symbols);
    ios_skip(f, sizeof_symbols);

    size_t sizeof_relocations = read_uint(f);
    ios_seek(f, LLT_ALIGN(ios_pos(f), 8));
    assert(!ios_eof(f));
    ios_static_buffer(&relocs, f->buf + f->bpos, sizeof_relocations);
    ios_skip(f, sizeof_relocations);

    size_t sizeof_gvar_record = read_uint(f);
    ios_seek(f, LLT_ALIGN(ios_pos(f), 8));
    assert(!ios_eof(f));
    ios_static_buffer(&gvar_record, f->buf + f->bpos, sizeof_gvar_record);
    ios_skip(f, sizeof_gvar_record);

    size_t sizeof_fptr_record = read_uint(f);
    ios_seek(f, LLT_ALIGN(ios_pos(f), 8));
    assert(!ios_eof(f));
    ios_static_buffer(&fptr_record, f->buf + f->bpos, sizeof_fptr_record);
    ios_skip(f, sizeof_fptr_record);

    // step 2: get references to special values
    ios_seek(f, LLT_ALIGN(ios_pos(f), 8));
    assert(!ios_eof(f));
    s.s = f;
    uintptr_t offset_restored = 0, offset_init_order = 0, offset_extext_methods = 0, offset_extext_records = 0, offset_new_ext = 0, offset_method_roots_list = 0, offset_type_supers = 0, offset_image_backedges = 0;
    jl_array_t *type_supers = NULL; // in the image
    if (!s.incremental) {
        size_t i;
        for (i = 0; tags[i] != NULL; i++) {
            jl_value_t **tag = tags[i];
            *tag = jl_read_value(&s);
        }
        for (i = 0; i < jl_n_builtins; i++)
            jl_builtin_instances[i] = jl_read_value(&s);
#define XX(name, type) jl_##name = (type)jl_read_value(&s);
        JL_EXPORTED_DATA_POINTERS(XX)
#undef XX
#define XX(name, type) jl_##name = (type)jl_read_value(&s);
        JL_CONST_GLOBAL_VARS(XX)
#undef XX
#define XX(name) \
        ijl_small_typeof[(jl_##name##_tag << 4) / sizeof(*ijl_small_typeof)] = jl_##name##_type;
        JL_SMALL_TYPEOF(XX)
#undef XX
        export_jl_small_typeof();
        export_jl_sysimg_globals();
        jl_global_roots_list = (jl_genericmemory_t*)jl_read_value(&s);
        jl_global_roots_keyset = (jl_genericmemory_t*)jl_read_value(&s);
        jl_gc_write(s.ptls->root_task, s.ptls->root_task->tls, jl_value_t, jl_read_value(&s));
        jl_module_init_order = (jl_array_t*)jl_read_value(&s);

        uint32_t gs_ctr = read_uint32(f);
        jl_require_world = read_uint(f);
        jl_atomic_store_release(&jl_world_counter, jl_require_world);
        jl_typeinf_world = read_uint(f);
        jl_set_gs_ctr(gs_ctr);
    }
    else {
        offset_restored = jl_read_offset(&s);
        offset_init_order = jl_read_offset(&s);
        offset_extext_methods = jl_read_offset(&s);
        offset_extext_records = jl_read_offset(&s);
        offset_new_ext = jl_read_offset(&s);
        offset_method_roots_list = jl_read_offset(&s);
        offset_type_supers = jl_read_offset(&s);
        offset_image_backedges = jl_read_offset(&s);
    }
    s.buildid_depmods_idxs = depmod_to_imageidx(depmods);
    size_t nlinks_gctags = read_uint32(f);
    if (nlinks_gctags > 0) {
        s.link_ids_gctags = jl_alloc_array_1d(jl_array_int32_type, nlinks_gctags);
        ios_read(f, (char*)jl_array_data(s.link_ids_gctags, uint32_t), nlinks_gctags * sizeof(uint32_t));
    }
    size_t nlinks_relocs = read_uint32(f);
    if (nlinks_relocs > 0) {
        s.link_ids_relocs = jl_alloc_array_1d(jl_array_int32_type, nlinks_relocs);
        ios_read(f, (char*)jl_array_data(s.link_ids_relocs, uint32_t), nlinks_relocs * sizeof(uint32_t));
    }
    size_t nlinks_gvars = read_uint32(f);
    if (nlinks_gvars > 0) {
        s.link_ids_gvars = jl_alloc_array_1d(jl_array_int32_type, nlinks_gvars);
        ios_read(f, (char*)jl_array_data(s.link_ids_gvars, uint32_t), nlinks_gvars * sizeof(uint32_t));
    }
    size_t nlinks_external_fnvars = read_uint32(f);
    if (nlinks_external_fnvars > 0) {
        s.link_ids_external_fnvars = jl_alloc_array_1d(jl_array_int32_type, nlinks_external_fnvars);
        ios_read(f, (char*)jl_array_data(s.link_ids_external_fnvars, uint32_t), nlinks_external_fnvars * sizeof(uint32_t));
    }
    uint32_t external_fns_begin = read_uint32(f);
    if (s.incremental) {
        assert(restored && init_order && extext_methods && extext_records && internal_methods && method_roots_list);
        *restored = (jl_array_t*)jl_delayed_reloc(&s, offset_restored);
        *init_order = (jl_array_t*)jl_delayed_reloc(&s, offset_init_order);
        *extext_methods = (jl_array_t*)jl_delayed_reloc(&s, offset_extext_methods);
        *extext_records = (jl_array_t*)jl_delayed_reloc(&s, offset_extext_records);
        (void)(jl_array_t*)jl_delayed_reloc(&s, offset_new_ext);
        *method_roots_list = (jl_array_t*)jl_delayed_reloc(&s, offset_method_roots_list);
        type_supers = (jl_array_t*)jl_delayed_reloc(&s, offset_type_supers);
        *image_backedges = (jl_array_t*)jl_delayed_reloc(&s, offset_image_backedges);
        *internal_methods = jl_alloc_vec_any(0);
    }
    s.s = NULL;

    // step 3: apply relocations
    assert(!ios_eof(f));
    jl_read_symbols(&s);
    ios_close(&symbols);

    char *image_base = (char*)&sysimg.buf[0];
    reloc_t *relocs_base = (reloc_t*)&relocs.buf[0];

    s.s = &sysimg;
    size_t sizeof_tags = jl_read_relocbitmaps(&s);
    jl_read_memreflist(&s); // memowner_list relocs (must come before memref_list reads the pointers and after general relocs computes the pointers)
    jl_read_memreflist(&s); // memref_list relocs
    // s.link_ids_gvars will be processed in `jl_update_all_gvars`
    // s.link_ids_external_fns will be processed in `jl_update_all_gvars`
    jl_update_all_gvars(&s, image, external_fns_begin); // gvars relocs
    if (s.incremental) {
        jl_read_arraylist(s.relocs, &s.uniquing_types);
        jl_read_arraylist(s.relocs, &s.uniquing_objs);
        jl_read_arraylist(s.relocs, &s.fixup_types);
    }
    else {
        jl_global_roots_max = jl_idset_max(jl_global_roots_list); // needs the relocated keys
        arraylist_new(&s.uniquing_types, 0);
        arraylist_new(&s.uniquing_objs, 0);
        arraylist_new(&s.fixup_types, 0);
    }
    jl_read_arraylist(s.relocs, &s.fixup_objs);
    // Perform the uniquing of objects that we don't "own" and consequently can't promise
    // weren't created by some other package before this one got loaded:
    // - iterate through all objects that need to be uniqued. The first encounter has to be the
    //   "reconstructable blob". We either look up the object (if something has created it previously)
    //   or construct it for the first time, crucially outside the pointer range of any pkgimage.
    //   This ensures it stays unique-worthy.
    // - after we've stored the address of the "real" object (which for convenience we do among the data
    //   written to allow lookup/reconstruction), then we have to update references to that "reconstructable blob":
    //   instead of performing the relocation within the package image, we instead (re)direct all references
    //   to the external object.
    arraylist_t cleanup_list;
    arraylist_new(&cleanup_list, 0);
    JL_LOCK(&typecache_lock); // Might GC--prevent other threads from changing any type caches while we inspect them all
    // the new types wait in a region until they are complete, with whatever
    // the lookups build meanwhile that mentions them
    jl_deferred_typecache_t region;
    jl_typecache_region_begin(&region);
    JL_TRY {
        for (size_t i = 0; i < s.uniquing_types.len; i++) {
            uintptr_t item = (uintptr_t)s.uniquing_types.items[i];
            // check whether we are operating on the typetag
            // (needing to ignore GC bits) or a regular field
            // and check whether this is a gvar index
            int tag = (item & 3);
            item &= ~(uintptr_t)3;
            uintptr_t *pfld;
            jl_value_t **obj, *newobj;
            assert(tag != 3);
            if (tag == 2) {
                if (image->gvars_base == NULL)
                    continue;
                item >>= 2;
                assert(item < s.gvar_record->size / sizeof(reloc_t));
                pfld = sysimg_gvars(image->gvars_base, image->gvars_offsets, item);
                obj = *(jl_value_t***)pfld;
            }
            else {
                pfld = (uintptr_t*)(image_base + item);
                if (tag == 1)
                    obj = (jl_value_t**)jl_typeof(jl_valueof(pfld));
                else
                    obj = *(jl_value_t***)pfld;
                // uniqued objects are serialized ahead of every reference to them
                assert((char*)obj < (char*)pfld);
            }
            uintptr_t otyp = jl_typetagof(obj);   // the original type of the object that was written here
            assert(image_base < (char*)obj && (char*)obj <= image_base + sizeof_sysimg);
            if (otyp == jl_datatype_tag << 4) {
                jl_datatype_t *dt = (jl_datatype_t*)obj[0], *newdt;
                if (jl_is_datatype(dt)) {
                    newdt = dt; // already done
                }
                else {
                    dt = (jl_datatype_t*)obj;
                    arraylist_push(&cleanup_list, (void*)obj);
                    // adopt the type with this key if there is one, else a
                    // non-owned copy of obj (so we don't accidentally assume this is
                    // the unique copy later), recorded in the region so that a type
                    // instantiated by a later lookup (through a lazy supertype) finds
                    // it. Its parameters are already unique (they precede it), so it
                    // is ready for lookups and for subtyping; `types` may still reach
                    // forward into the image, so it is set after the loop
                    static_assert(offsetof(jl_datatype_t, name) == 0, "");
                    int isnew;
                    newdt = jl_lookup_or_defer_type_(dt, &isnew);
                    if (isnew)
                        ptrhash_put(&new_dt_objs, (void*)newdt, dt);
                    assert(newdt->hash == dt->hash);
                    obj[0] = (jl_value_t*)newdt;
                }
                newobj = (jl_value_t*)newdt;
            }
            else {
                assert(!(image_base < (char*)otyp && (char*)otyp <= image_base + sizeof_sysimg));
                newobj = ((jl_datatype_t*)otyp)->instance;
                assert(newobj && newobj != jl_nothing);
                arraylist_push(&cleanup_list, (void*)obj);
            }
            if (tag == 1)
                *pfld = (uintptr_t)newobj | GC_PERM_BITS;
            else
                *pfld = (uintptr_t)newobj;
            assert(!(image_base < (char*)newobj && (char*)newobj <= image_base + sizeof_sysimg));
            assert(jl_typetagis(obj, otyp));
        }
        // now that everything the field types reach is unique, publish them into
        // their final newdt memory location (unless computed lazily meanwhile)
        void **table = new_dt_objs.table;
        for (size_t i = 0; i < new_dt_objs.size; i += 2) {
            void *dt = table[i + 1];
            if (dt != HT_NOTFOUND) {
                jl_datatype_t *newdt = (jl_datatype_t*)table[i];
                assert(*(void**)dt == (void*)newdt);
                jl_svec_t *types = ((jl_datatype_t*)dt)->types;
                if (types != NULL)
                    jl_publish_fieldtypes(newdt, types);
            }
        }
        // the layouts of the types that mention them, which may fail, before
        // anything is published
        jl_typecache_region_layouts(&region);
    }
    JL_CATCH {
        // the image is abandoned: drop its new types, with what mentions them
        jl_typecache_region_end(&region, 0);
        arraylist_free(&cleanup_list);
        htable_free(&new_dt_objs);
        jl_rethrow();
    }
    // we should never see these pointers again, so scramble their memory, so any attempt to look at them crashes
    for (size_t i = 0; i < cleanup_list.len; i++) {
        void *item = cleanup_list.items[i];
        jl_taggedvalue_t *o = jl_astaggedvalue(item);
        jl_value_t *t = jl_typeof(item); // n.b. might be 0xbabababa already
        if (t == (jl_value_t*)jl_datatype_type)
            memset(o, 0xba, sizeof(jl_value_t*) + sizeof(jl_datatype_t));
        else
            memset(o, 0xba, sizeof(jl_value_t*) + 0); // singleton
        o->header |= GC_PERM | GC_PERM_NOT_REMSET;
    }
    arraylist_grow(&cleanup_list, -cleanup_list.len);
    // finally cache all our new types now: each is complete, and the lock
    // keeps other threads from making a type that is still unpublished
    { JL_TRY {
        jl_typecache_region_end(&region, 1);
        for (size_t i = 0; i < s.fixup_types.len; i++) {
            uintptr_t item = (uintptr_t)s.fixup_types.items[i];
            jl_value_t *obj = (jl_value_t*)(image_base + item);
            assert(jl_is_datatype(obj));
            jl_cache_type_((jl_datatype_t*)obj);
        }
        // publish the stored supertypes now that every type they reach is cached,
        // keeping any computed on demand meanwhile (`jl_datatype_compute_super`)
        if (type_supers) {
            for (size_t i = 0; i < jl_array_nrows(type_supers); i += 2) {
                jl_datatype_t *dt = (jl_datatype_t*)jl_array_ptr_ref(type_supers, i);
                jl_datatype_t *super = (jl_datatype_t*)jl_array_ptr_ref(type_supers, i + 1);
                _Atomic(jl_datatype_t*) *superp = &dt->super;
                jl_datatype_t *unset = NULL;
                jl_gc_wb(dt, (void*)superp, super);
                jl_atomic_cmpswap(superp, &unset, super);
            }
        }
    }
    JL_CATCH {
        // the region is closed, but the lock must not stay held
        JL_UNLOCK(&typecache_lock); // Might GC
        arraylist_free(&cleanup_list);
        htable_free(&new_dt_objs);
        jl_rethrow();
    } }
    // TODO: make the MethodInstance allocations below appear to other threads together with the types, but we would need to acquire all jl_specializations_get_linfo and jl_module_globalref locks, which is hard
    JL_UNLOCK(&typecache_lock); // Might GC
    // Perform fixups: things like updating world ages, inserting methods & specializations, etc.
    for (size_t i = 0; i < s.uniquing_objs.len; i++) {
        uintptr_t item = (uintptr_t)s.uniquing_objs.items[i];
        // check whether this is a gvar index
        int tag = (item & 3);
        assert(tag == 0 || tag == 2);
        item &= ~(uintptr_t)3;
        uintptr_t *pfld;
        jl_value_t **obj, *newobj;
        if (tag == 2) {
            if (image->gvars_base == NULL)
                continue;
            item >>= 2;
            assert(item < s.gvar_record->size / sizeof(reloc_t));
            pfld = sysimg_gvars(image->gvars_base, image->gvars_offsets, item);
            obj = *(jl_value_t***)pfld;
        }
        else {
            pfld = (uintptr_t*)(image_base + item);
            obj = *(jl_value_t***)pfld;
        }
        uintptr_t otyp = jl_typetagof(obj);   // the original type of the object that was written here
        if (otyp == (uintptr_t)jl_method_instance_type) {
            assert(image_base < (char*)obj && (char*)obj <= image_base + sizeof_sysimg);
            jl_value_t *m = obj[0];
            if (jl_is_method_instance(m)) {
                newobj = m; // already done
            }
            else {
                arraylist_push(&cleanup_list, (void*)obj);
                jl_value_t *specTypes = obj[1];
                jl_value_t *sparams = obj[2];
                newobj = (jl_value_t*)jl_specializations_get_linfo((jl_method_t*)m, specTypes, (jl_svec_t*)sparams);
                obj[0] = newobj;
            }
        }
        else if (otyp == (uintptr_t)jl_binding_type) {
            jl_value_t *m = obj[0];
            if (jl_is_binding(m)) {
                newobj = m; // already done
            }
            else {
                arraylist_push(&cleanup_list, (void*)obj);
                jl_value_t *name = obj[1];
                newobj = (jl_value_t*)jl_get_module_binding((jl_module_t*)m, (jl_sym_t*)name, 1);
                obj[0] = newobj;
            }
        }
        else {
            abort(); // should be unreachable
        }
        *pfld = (uintptr_t)newobj;
        assert(!(image_base < (char*)newobj && (char*)newobj <= image_base + sizeof_sysimg));
        assert(jl_typetagis(obj, otyp));
    }
    arraylist_free(&s.uniquing_types);
    arraylist_free(&s.uniquing_objs);
    for (size_t i = 0; i < cleanup_list.len; i++) {
        void *item = cleanup_list.items[i];
        jl_taggedvalue_t *o = jl_astaggedvalue(item);
        jl_value_t *t = jl_typeof(item);
        if (t == (jl_value_t*)jl_method_instance_type)
            memset(o, 0xba, sizeof(jl_value_t*) * 3); // only specTypes and sparams fields stored
        else if (t == (jl_value_t*)jl_binding_type)
            memset(o, 0xba, sizeof(jl_value_t*) * 3); // stored as mod/name
        o->header |= GC_PERM | GC_PERM_NOT_REMSET;
    }
    arraylist_free(&cleanup_list);
    for (size_t i = 0; i < s.fixup_objs.len; i++) {
        uintptr_t item = (uintptr_t)s.fixup_objs.items[i];
        jl_value_t *obj = (jl_value_t*)(image_base + item);
        if (jl_typetagis(obj, jl_typemap_entry_type) || jl_is_method(obj) || jl_is_code_instance(obj)) {
            jl_array_ptr_1d_push(*internal_methods, obj);
            assert(s.incremental);
        }
        else if (jl_is_method_instance(obj)) {
            jl_method_instance_t *newobj = jl_specializations_get_or_insert((jl_method_instance_t*)obj);
            assert(newobj == (jl_method_instance_t*)obj); // strict insertion expected
            (void)newobj;
        }
        else if (jl_is_globalref(obj)) {
            jl_globalref_t *r = (jl_globalref_t*)obj;
            if (r->binding == NULL) {
                jl_globalref_t *gr = (jl_globalref_t*)jl_module_globalref(r->mod, r->name);
                jl_gc_write(r, r->binding, jl_binding_t, gr->binding);
            }
        }
        else if (jl_is_module(obj)) {
            // rebuild the usings table for module v
            // TODO: maybe want to hold the lock on `v`, but that only strongly matters for async / thread safety
            // and we are already bad at that
            jl_module_t *mod = (jl_module_t*)obj;
            mod->build_id.hi = checksum;
            if (mod->usings.items != &mod->usings._space[0]) {
                // arraylist_t assumes we called malloc to get this memory, so make that true now
                void **newitems = (void**)malloc_s(mod->usings.max * sizeof(void*));
                memcpy(newitems, mod->usings.items, mod->usings.len * sizeof(void*));
                mod->usings.items = newitems;
            }
            size_t mod_idx = external_blob_index((jl_value_t*)mod);
            if (s.incremental) {
                // Rebuild cross-image usings backedges
                for (size_t i = 0; i < module_usings_length(mod); ++i) {
                    struct _jl_module_using *data = module_usings_getidx(mod, i);
                    if (external_blob_index((jl_value_t*)data->mod) != mod_idx) {
                        jl_add_usings_backedge(data->mod, mod);
                    }
                }
            }
        }
        else if (jl_is_cancel_source(obj)) {
            // relink under its parents, as if newly allocated (the weak
            // child links were dropped at serialization)
            jl_cancel_source_relink((jl_cancel_source_t*)obj);
        }
        else {
            abort();
        }
    }
    if (s.incremental) {
        int no_replacement = !depmods_binding_replaced(depmods);
        for (size_t i = 0; i < s.fixup_objs.len; i++) {
            uintptr_t item = (uintptr_t)s.fixup_objs.items[i];
            jl_value_t *obj = (jl_value_t*)(image_base + item);
            if (jl_is_module(obj)) {
                jl_module_t *mod = (jl_module_t*)obj;
                size_t mod_idx = external_blob_index((jl_value_t*)mod);
                jl_svec_t *table = jl_atomic_load_relaxed(&mod->bindings);
                int unchanged_implicit = no_replacement || all_usings_unchanged_implicit(mod);
                for (size_t i = 0; i < jl_svec_len(table); i++) {
                    jl_binding_t *b = (jl_binding_t*)jl_svecref(table, i);
                    if ((jl_value_t*)b == jl_nothing)
                        continue;
                    jl_binding_partition_t *bpart = jl_atomic_load_relaxed(&b->partitions);
                    if (!bpart)
                        continue;
                    if (!jl_validate_binding_partition(b, bpart, mod_idx, unchanged_implicit, no_replacement)) {
                        unchanged_implicit = all_usings_unchanged_implicit(mod);
                    }
                }
            }
        }
    }
    arraylist_free(&s.fixup_types);
    arraylist_free(&s.fixup_objs);

    if (s.incremental)
        jl_root_new_gvars(&s, image, external_fns_begin);
    ios_close(&relocs);
    ios_close(&const_data);
    ios_close(&gvar_record);

    htable_free(&new_dt_objs);

    s.s = NULL;

    if (0) {
        printf("sysimg size breakdown:\n"
               "     sys data: %8u\n"
               "  isbits data: %8u\n"
               "      symbols: %8u\n"
               "    tags list: %8u\n"
               "   reloc list: %8u\n"
               "    gvar list: %8u\n"
               "    fptr list: %8u\n",
            (unsigned)sizeof_sysdata,
            (unsigned)sizeof_constdata,
            (unsigned)sizeof_symbols,
            (unsigned)sizeof_tags,
            (unsigned)(sizeof_relocations - sizeof_tags),
            (unsigned)sizeof_gvar_record,
            (unsigned)sizeof_fptr_record);
    }
    if (cachesizes) {
        cachesizes->sysdata = sizeof_sysdata;
        cachesizes->isbitsdata = sizeof_constdata;
        cachesizes->symboldata = sizeof_symbols;
        cachesizes->tagslist = sizeof_tags;
        cachesizes->reloclist = sizeof_relocations - sizeof_tags;
        cachesizes->gvarlist = sizeof_gvar_record;
        cachesizes->fptrlist = sizeof_fptr_record;
    }

    s.s = &sysimg;
    jl_update_all_fptrs(&s, image); // fptr relocs and registration
    s.s = NULL;

    ios_close(&fptr_record);
    ios_close(&sysimg);

    if (!s.incremental)
        jl_gc_reset_alloc_count();
    arraylist_free(&deser_sym);

    // Prepare for later external linkage against the sysimg
    // Also sets up images for protection against garbage collection
    image_metadata_t *meta = (image_metadata_t*)malloc_s(sizeof(image_metadata_t));
    meta->base = (uintptr_t)image_base;
    meta->relocs_base = (void*)relocs_base;
    meta->deps = NULL; // until the blob index is known
    // the sysimage's methods are active by jl_require_world; a package image's
    // are activated by the caller, which records the world
    jl_atomic_store_relaxed(&meta->world, restored == NULL ? jl_require_world : 0);
    jl_atomic_store_relaxed(&meta->binding_replaced, 0);
    jl_atomic_store_relaxed(&meta->deps_unreplaced, 0);
    if (meta_out)
        *meta_out = meta;
    // adopt the image's coverage counters
    meta->coverage_compatible = jl_register_image_coverage(image->coverage, !s.incremental);
    if (restored == NULL) {
        meta->top_mod = jl_top_module;
    } else {
        size_t len = jl_array_nrows(*restored);
        assert(len > 0);
        jl_module_t *topmod = (jl_module_t*)jl_array_ptr_ref(*restored, len-1);
        // Ordinarily set during deserialization, but our compiler stub image,
        // just returns a reference to the sysimage version, so we set it here.
        topmod->build_id.hi = checksum;
        assert(jl_is_module(topmod));
        meta->top_mod = topmod;
        // plain images accepted for path coverage have no code from the tracked path
        if (!meta->coverage_compatible)
            meta->coverage_compatible = jl_coverage_plain_image_accepted(checksum, topmod->build_id.lo);
    }
    // the tree assigns the index under its lock, as other images may be loading
    meta->idx = eyt_tree_add_range(&image_tree,
        (uintptr_t)image_base,
        (uintptr_t)image_base + sizeof_sysimg,
        (void*)meta);
    meta->deps = image_deps_new(meta->idx, depmods);
    if (!s.incremental) {
        jl_sysimage_start = (uintptr_t)image_base;
        jl_sysimage_size = sizeof_sysimg;
    }
    jl_timing_counter_inc(JL_TIMING_COUNTER_ImageSize, sizeof_sysimg + sizeof(uintptr_t));

    // jl_printf(JL_STDOUT, "%ld blobs to link against\n", n_linkage_blobs());
    jl_gc_enable(en);
}

static jl_value_t *jl_validate_cache_file(ios_t *f, jl_array_t *depmods, uint32_t *checksum,
                                          bool_t is_split, uint32_t expect_checksum, int64_t *dataendpos,
                                          int64_t *datastartpos) JL_CANSAFEPOINT
{
    uint32_t flags = 0;
    if (ios_eof(f) ||
        jl_read_verify_header(f, &flags, checksum, dataendpos, datastartpos) != 0) {
        return jl_get_exceptionf(jl_errorexception_type,
                                 "Precompile file header verification checks failed.");
    }

    if (is_split != !!(flags & JI_FLAG_SPLIT))
        return jl_get_exceptionf(jl_errorexception_type, "Expected %s image, but got %s",
                                 is_split ? "split" : "standalone",
                                 flags & JI_FLAG_SPLIT ? "split" : "standalone");

    if (!!depmods != !!(flags & JI_FLAG_PKGIMAGE))
        return jl_get_exceptionf(jl_errorexception_type,
                                 "Expected %s, but cache file is for %s",
                                 depmods ? "pkgimage" : "system image",
                                 flags & JI_FLAG_PKGIMAGE ? "pkgimage" : "system image");

    if (is_split && *checksum != expect_checksum) {
        return jl_get_exceptionf(jl_errorexception_type,
                                 "Image checksum mismatch: the heap image (.ji) was not "
                                 "compiled for use with this native image.");
    }

    if (depmods) {
        // Syntax version mismatch is not fatal to load
        if (!jl_match_cache_flags_current(read_uint8(f)))
            return jl_get_exceptionf(jl_errorexception_type, "Pkgimage flags mismatch");
        int coverage_ok = jl_match_cache_coverage(jl_image_coverage_config(), read_uint8(f));

        (void)read_uint8(f); // syntax_version

        // skip past the worklist, reading the package's build id to validate coverage
        size_t len;
        int first = 1;
        while ((len = read_int32(f))) {
            ios_skip(f, len + 2 * sizeof(uint64_t));
            uint64_t build_id_lo = read_uint64(f);
            if (first && !coverage_ok)
                coverage_ok = jl_coverage_plain_image_accepted(*checksum, build_id_lo);
            first = 0;
        }
        if (!coverage_ok)
            return jl_get_exceptionf(jl_errorexception_type, "Pkgimage coverage instrumentation mismatch");
        // skip past the dependency list
        size_t deplen = read_uint64(f);
        ios_skip(f, deplen - sizeof(uint64_t));
        read_uint64(f); // where is this write coming from?
        // verify that the system state is valid
        return read_verify_mod_list(f, depmods);
    }

    return NULL;
}

// TODO?: refactor to make it easier to create the "package inspector"
static jl_value_t *jl_restore_package_image_from_stream(ios_t *f, jl_image_t *image, jl_array_t *depmods, int completeinfo, const char *pkgname, int needs_permalloc) JL_CANSAFEPOINT
{
    JL_TIMING(LOAD_IMAGE, LOAD_Pkgimg);
    jl_timing_printf(JL_TIMING_DEFAULT_BLOCK, pkgname);
    uint32_t checksum = 0;
    int64_t dataendpos = 0;
    int64_t datastartpos = 0;
    jl_value_t *verify_fail =
        jl_validate_cache_file(f, depmods, &checksum, image->is_split, image->heap_checksum,
                               &dataendpos, &datastartpos);

    if (verify_fail)
        return verify_fail;

    assert(datastartpos > 0 && datastartpos < dataendpos);
    needs_permalloc = jl_options.permalloc_pkgimg || needs_permalloc;

    jl_value_t *restored = NULL;
    jl_array_t *init_order = NULL, *extext_methods = NULL, *extext_records = NULL, *internal_methods = NULL, *method_roots_list = NULL;
    jl_array_t *image_backedges = NULL;
    jl_svec_t *cachesizes_sv = NULL;
    JL_GC_PUSH8(&restored, &init_order, &extext_methods, &extext_records, &internal_methods, &method_roots_list, &cachesizes_sv, &image_backedges);

    { // make a permanent in-memory copy of f (excluding the header)
        ios_bufmode(f, bm_none);
        JL_SIGATOMIC_BEGIN();
        size_t len = dataendpos - datastartpos;
        char *sysimg;
        int success = !needs_permalloc;
        ios_seek(f, datastartpos);
        if (needs_permalloc) {
            sysimg = (char*)jl_gc_perm_alloc(len, 0, 64, 0);
            jl_gc_notify_image_alloc(sysimg, len);
        } else
            sysimg = &f->buf[f->bpos];
        if (needs_permalloc)
            success = ios_readall(f, sysimg, len) == len;
        if (!success) {
            restored = jl_get_exceptionf(jl_errorexception_type, "Error reading package image file.");
            JL_SIGATOMIC_END();
        }
        else {
            if (needs_permalloc)
                ios_close(f);
            ios_static_buffer(f, sysimg, len);
            pkgcachesizes cachesizes;
            image_metadata_t *meta = NULL;
            jl_restore_system_image_from_stream_(f, image, depmods, checksum, (jl_array_t**)&restored, &init_order, &extext_methods, &extext_records, &internal_methods, &method_roots_list, &image_backedges, &cachesizes, &meta);
            JL_SIGATOMIC_END();

            // Add roots to methods
            int failed = jl_copy_roots(method_roots_list, jl_worklist_key((jl_array_t*)restored));
            if (failed != 0) {
                jl_printf(JL_STDERR, "Error copying roots to methods from Module: %s\n", pkgname);
                abort();
            }
            // Insert method extensions and handle edges
            int new_methods = jl_array_nrows(extext_methods) > 0;
            if (!new_methods) {
                size_t i, l = jl_array_nrows(internal_methods);
                for (i = 0; i < l; i++) {
                    jl_value_t *obj = jl_array_ptr_ref(internal_methods, i);
                    if (jl_is_method(obj)) {
                        new_methods = 1;
                        break;
                    }
                }
            }
            JL_LOCK(&world_counter_lock);
            // allocate a world for the new methods, and insert them there, invalidating content as needed
            size_t world = jl_atomic_load_relaxed(&jl_world_counter);
            if (new_methods)
                world += 1;
            jl_atomic_store_relaxed(&meta->world, world); // before activation, which asks about this image's dependencies
            jl_activate_methods(extext_methods, extext_records, internal_methods, world, pkgname, meta->idx);
            // TODO: inject internal_methods into caches here, so the system can see them immediately as potential candidates (before validation)
            // allow users to start running in this updated world
            if (new_methods)
                jl_atomic_store_release(&jl_world_counter, world);
            // now permit more methods to be added again
            JL_UNLOCK(&world_counter_lock);

            if (completeinfo) {
                cachesizes_sv = jl_alloc_svec(7);
                jl_svecset(cachesizes_sv, 0, jl_box_long(cachesizes.sysdata));
                jl_svecset(cachesizes_sv, 1, jl_box_long(cachesizes.isbitsdata));
                jl_svecset(cachesizes_sv, 2, jl_box_long(cachesizes.symboldata));
                jl_svecset(cachesizes_sv, 3, jl_box_long(cachesizes.tagslist));
                jl_svecset(cachesizes_sv, 4, jl_box_long(cachesizes.reloclist));
                jl_svecset(cachesizes_sv, 5, jl_box_long(cachesizes.gvarlist));
                jl_svecset(cachesizes_sv, 6, jl_box_long(cachesizes.fptrlist));
                // Surface extext_methods to external inspectors (e.g.
                // PkgCacheInspector.jl). With the single global jl_method_table,
                // `extext_methods` contains all worklist methods; `internal_methods`
                // only partially overlaps it and exists only for per-object world-stamp
                // updates during the fixup walk.
                restored = (jl_value_t*)jl_svec(7, restored, init_order, internal_methods, extext_methods, method_roots_list, cachesizes_sv, image_backedges);
            }
            else {
                restored = (jl_value_t*)jl_svec(4, restored, init_order, internal_methods, image_backedges);
            }
        }
    }

    JL_GC_POP();
    return restored;
}

static void jl_restore_system_image_from_stream(ios_t *f, jl_image_t *image) JL_CANSAFEPOINT
{
    JL_TIMING(LOAD_IMAGE, LOAD_Sysimg);
    uint32_t checksum;
    int64_t dataendpos, datastartpos;
    jl_value_t *exc =
        jl_validate_cache_file(f, NULL, &checksum, image->is_split, image->heap_checksum,
                               &dataendpos, &datastartpos);
    if (exc)
        jl_throw(exc);
    ios_t f_payload;
    ios_static_buffer(&f_payload, f->buf + datastartpos, f->size - datastartpos);
    jl_restore_system_image_from_stream_(&f_payload, image, NULL,
                                         checksum, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL);
}

JL_DLLEXPORT jl_value_t *jl_restore_incremental_from_buf(jl_image_buf_t buf, jl_image_t *image, jl_array_t *depmods, int completeinfo, const char *pkgname, int needs_permalloc) JL_CANSAFEPOINT
{
    ios_t f;
    ios_static_buffer(&f, (char*)buf.data, buf.size);
    jl_value_t *ret = jl_restore_package_image_from_stream(&f, image, depmods, completeinfo, pkgname, needs_permalloc);
    ios_close(&f);
    return ret;
}

JL_DLLEXPORT jl_value_t *jl_restore_incremental(const char *fname, jl_array_t *depmods, int completeinfo, const char *pkgname)
{
    ios_t f;
    if (ios_file(&f, fname, 1, 0, 0, 0) == NULL) {
        return jl_get_exceptionf(jl_errorexception_type,
            "Cache file \"%s\" not found.\n", fname);
    }
    jl_image_t pkgimage = {};
    jl_value_t *ret = jl_restore_package_image_from_stream(&f, &pkgimage, depmods, completeinfo, pkgname, 1);
    ios_close(&f);
    return ret;
}

JL_DLLEXPORT void jl_restore_system_image(jl_image_t *image, jl_image_buf_t buf)
{
    ios_t f;

    if (buf.kind == JL_IMAGE_KIND_NONE)
        return;

    if (buf.kind == JL_IMAGE_KIND_SO)
        assert(image->fptrs.ptrs); // jl_load_sysimg should already be run

    JL_SIGATOMIC_BEGIN();
    ios_static_buffer(&f, (char *)buf.data, buf.size);

    jl_restore_system_image_from_stream(&f, image);

    ios_close(&f);
    JL_SIGATOMIC_END();
}

// `fname` is the native image, or the .ji itself for a package image without code
JL_DLLEXPORT jl_value_t *jl_restore_package_image_from_file(const char *fname, jl_array_t *depmods, int completeinfo, const char *pkgname, int ignore_native) JL_CANSAFEPOINT
{
    void *pkgimg_handle = NULL;
    jl_image_buf_t buf = {.kind = JL_IMAGE_KIND_JI, .is_split = 1};
    size_t len = strlen(fname);
    if (len > 3 && strcmp(fname + len - 3, ".ji") == 0) {
        buf.size = jl_image_read_split_ji(fname, NULL, (char **)&buf.data, 1, &buf.heap_checksum);
    }
    else {
        pkgimg_handle = jl_dlopen_e(fname, JL_RTLD_LAZY);
        buf = get_image_buf(pkgimg_handle, /* is_pkgimage */ 1);
    }
    if (buf.data == NULL) {
        if (!pkgimg_handle)
            return jl_get_exceptionf(jl_errorexception_type,
                "Cache file \"%s\" is missing, or has native code it needs to be loaded with.", fname);
        // unload it, so that a recompiled image at the same path is not served this handle
        jl_dlclose(pkgimg_handle);
        return jl_get_exceptionf(jl_errorexception_type,
            "Image checksum mismatch: the heap image (.ji) was not "
            "compiled for use with \"%s\".", fname);
    }

    jl_gc_notify_image_load(buf.data, buf.size);

    // Despite the name, this function actually parses the pkgimage
    jl_image_t pkgimage = jl_load_pkgimg(buf);

    if (ignore_native) {
        // Must disable using native code in possible downstream users of this code:
        // https://github.com/JuliaLang/julia/pull/52123#issuecomment-1959965395.
        // The easiest way to do that is to disable it in all of them.
        IMAGE_NATIVE_CODE_TAINTED = 1;
    }

    jl_value_t* mod = jl_restore_incremental_from_buf(buf, &pkgimage, depmods, completeinfo, pkgname, 0);

    return mod;
}


#ifdef __cplusplus
}
#endif
