// This file is a part of Julia. License is MIT: https://julialang.org/license

/*
  precompile.c
  Generating compiler output artifacts (object files, etc.)
*/

#include <stdlib.h>

#include "julia.h"
#include "julia_internal.h"
#include "julia_assert.h"
#include "serialize.h"

#ifdef __cplusplus
extern "C" {
#endif

JL_DLLEXPORT int jl_generating_output(void)
{
    return jl_options.outputo || jl_options.outputbc || jl_options.outputunoptbc || jl_options.outputji || jl_options.outputasm;
}

static void write_srctext(ios_t *f, jl_array_t *udeps, int64_t srctextpos) JL_CANSAFEPOINT {
    // Write the source-text for the dependent files
    if (udeps) {
        // Go back and update the source-text position to point to the current position
        int64_t posfile = ios_pos(f);
        ios_seek(f, srctextpos);
        write_uint64(f, posfile);
        ios_seek_end(f);
        // Each source-text file is written as
        //   int32: length of abspath
        //   char*: abspath
        //   uint64: length of src text
        //   char*: src text
        // At the end we write int32(0) as a terminal sentinel.
        size_t len = jl_array_nrows(udeps);
        ios_t srctext;
        jl_value_t *replace_depot_func = NULL;
        jl_value_t *normalize_depots_func = NULL;
        jl_value_t *deptuple = NULL;
        jl_value_t *depots = NULL;
        jl_task_t *ct = jl_current_task;
        size_t last_age = ct->world_age;
        ct->world_age = jl_atomic_load_acquire(&jl_world_counter);
        JL_GC_PUSH4(&deptuple, &depots, &replace_depot_func, &normalize_depots_func);
        replace_depot_func = jl_eval_global_var(jl_base_module, jl_symbol("replace_depot_path"), jl_current_task->world_age);
        normalize_depots_func = jl_eval_global_var(jl_base_module, jl_symbol("normalize_depots_for_relocation"), jl_current_task->world_age);
        depots = jl_apply(&normalize_depots_func, 1);
        jl_datatype_t *deptuple_p[5] = {jl_module_type, jl_string_type, jl_uint64_type, jl_uint32_type, jl_float64_type};
        jl_value_t *jl_deptuple_type = jl_apply_tuple_type_v((jl_value_t**)deptuple_p, 5);
        JL_GC_PROMISE_ROOTED(jl_deptuple_type);
#define jl_is_deptuple(v) (jl_typeis((v), jl_deptuple_type))
        for (size_t i = 0; i < len; i++) {
            deptuple = jl_array_ptr_ref(udeps, i);
            jl_value_t *depmod = jl_fieldref_noalloc(deptuple, 0);  // module
            // Dependencies declared with `include_dependency` are excluded
            // because these may not be Julia code (and could be huge)
            JL_TYPECHK(write_srctext, deptuple, deptuple);
            if (depmod != (jl_value_t*)jl_main_module) {
                jl_value_t *abspath = jl_fieldref_noalloc(deptuple, 1);  // file abspath
                const char *abspathstr = jl_string_data(abspath);
                if (!abspathstr[0])
                    continue;
                ios_t *srctp = ios_file(&srctext, abspathstr, 1, 0, 0, 0);
                if (!srctp) {
                    jl_printf(JL_STDERR, "WARNING: could not cache source text for \"%s\".\n",
                              abspathstr);
                    continue;
                }

                jl_value_t *replace_depot_args[3];
                replace_depot_args[0] = replace_depot_func;
                replace_depot_args[1] = abspath;
                replace_depot_args[2] = depots;
                jl_value_t *depalias = (jl_value_t*)jl_apply(replace_depot_args, 3);

                size_t slen = jl_string_len(depalias);
                write_int32(f, slen);
                ios_write(f, jl_string_data(depalias), slen);
                posfile = ios_pos(f);
                write_uint64(f, 0);   // placeholder for length of this file in bytes
                uint64_t filelen = (uint64_t) ios_copyall(f, &srctext);
                ios_close(&srctext);
                ios_seek(f, posfile);
                write_uint64(f, filelen);
                ios_seek_end(f);
            }
        }
        ct->world_age = last_age;
#undef jl_is_deptuple
        JL_GC_POP();
    }
    write_int32(f, 0); // mark the end of the source text
}

// Wait until no other task is running. Only the first thread can wait for that.
JL_DLLEXPORT void jl_wait_for_other_tasks(void) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    if (jl_atomic_load_relaxed(&ct->tid) != 0)
        jl_error("waiting for the other tasks needs to run on the first thread");
    jl_task_wait_empty();
}

// Wait until no other task is running and run the pending finalizers, then disable finalizers
// on this thread
static void jl_wait_for_tasks_and_finalizers(jl_task_t *ct) JL_CANSAFEPOINT
{
    jl_wait_for_other_tasks(); // wait for most work to finish (except possibly finalizers)
    jl_gc_collect(JL_GC_FULL);
    jl_gc_collect(JL_GC_INCREMENTAL); // sweep finalizers
    jl_gc_enable_finalizers(ct, 0); // now disable finalizers, as they could schedule more work or make other unexpected changes to reachability
    jl_task_wait_empty(); // then make sure we are the only thread alive that could be running user code past here
}

// The modules of `worklist` with an `__init__`, in order
JL_DLLEXPORT jl_array_t *jl_image_init_order(jl_array_t *worklist) JL_CANSAFEPOINT
{
    jl_array_t *init_order = jl_alloc_vec_any(0);
    JL_GC_PUSH1(&init_order);
    size_t i, l = jl_array_nrows(worklist);
    for (i = 0; i < l; i++) {
        jl_value_t *m = jl_array_ptr_ref(worklist, i);
        jl_value_t *f = jl_get_global((jl_module_t*)m, jl_symbol("__init__"));
        if (f)
            jl_array_ptr_1d_push(init_order, m);
    }
    JL_GC_POP();
    return init_order;
}

// set once an image is written, so that none is written at exit
static int image_written = 0;

// the function that writes the image at exit (see `Compiler.write_compiler_output`)
jl_value_t *jl_write_compiler_output_func JL_GLOBALLY_ROOTED = NULL;

JL_DLLEXPORT void jl_set_write_compiler_output_func(jl_value_t *f) JL_NOTSAFEPOINT
{
    jl_write_compiler_output_func = (jl_value_t*)f;
}

// The modules defined for the image to write
JL_DLLEXPORT jl_array_t *jl_image_worklist(void) JL_CANSAFEPOINT
{
    if (!jl_generating_output())
        jl_error("no image is written without an `--output-*` option");
    if (!jl_module_init_order)
        jl_error("no modules were defined to write an image for");
    return jl_module_init_order;
}

static jl_svec_t *jl_check_image_code(jl_value_t *code) JL_CANSAFEPOINT
{
    JL_TYPECHK(jl_check_image_code, simplevector, code);
    if (jl_svec_len(code) != 4)
        jl_error("expected the inferred code of an image");
    return (jl_svec_t*)code;
}

// the serialized heap of an image, until it is written
typedef struct {
    ios_t *s;
    uint32_t checksum;
    int64_t srctextpos;
    int split;     // the heap goes to its own `ji` file, not into the native code
    int no_native; // the native code is empty, so no shared library is written
    int compress;
} jl_serialized_heap_t;

// Serialize the heap of the image for the modules defined so far, from its collected and inferred
// `code` (see `Compiler.collect_and_infer_code`, or `nothing` to save the method caches of a
// system image without native code as they are) and its native code (NULL if none). Returns
// svec(heap, udeps): the heap to pass to `jl_write_image`, and for a package image its
// dependencies.
JL_DLLEXPORT jl_value_t *jl_serialize_heap(jl_value_t *code, void *native_code, int split,
                                           int strip_ir, int strip_metadata, int compress) JL_CANSAFEPOINT
{
    jl_array_t *worklist = jl_image_worklist();
    jl_svec_t *image_code = code == jl_nothing ? NULL : jl_check_image_code(code);
    if (!image_code && (jl_options.incremental || native_code))
        jl_error("a package image, or an image with native code, needs its inferred code");
    if (split && !native_code)
        jl_error("a split image needs native code");
    if (compress && !split)
        jl_error("only a split image can be compressed");
    int trim = image_code && jl_svecref(image_code, 3) == jl_true;
    jl_value_t *ext_foreign_cis = image_code ? jl_svecref(image_code, 2) : jl_nothing;
    if (ext_foreign_cis != jl_nothing)
        JL_TYPECHK(jl_serialize_heap, array_any, ext_foreign_cis);
    jl_image_options_t opts;
    opts.trim = trim;
    opts.strip_ir = strip_ir;
    opts.strip_metadata = strip_metadata;
    opts.emit_split = split;
    // a split package image without code gets no shared library, and its .ji is left
    // uncompressed so that it can be mapped like any other .ji
    opts.no_native = native_code && split && jl_options.incremental &&
                     jl_native_code_is_empty(native_code);
    opts.compress = opts.no_native ? 0 : compress;
    opts.cpu_target = jl_options.cpu_target;

    jl_array_t *image_worklist = jl_options.incremental ? worklist : NULL;
    jl_task_t *ct = jl_current_task;
    jl_array_t *mod_array = NULL, *init_order = NULL, *udeps = NULL;
    jl_value_t *result = NULL;
    JL_GC_PUSH4(&mod_array, &init_order, &udeps, &result);
    int64_t srctextpos = 0, checksumpos = 0;
    uint32_t checksum = 0;
    ios_t *s = NULL;
    jl_wait_for_tasks_and_finalizers(ct);
    JL_TRY {
        init_order = jl_image_init_order(worklist);
        s = jl_prepare_system_image(image_worklist, &opts, &mod_array, &udeps, &srctextpos,
                                    &checksumpos);
        checksum = jl_create_system_image(native_code, (jl_value_t*)image_code, image_worklist,
                                          &opts, s, checksumpos, mod_array, init_order,
                                          ext_foreign_cis == jl_nothing ? NULL : (jl_array_t*)ext_foreign_cis);
    }
    JL_CATCH {
        jl_gc_enable_finalizers(ct, 1);
        jl_rethrow();
    }
    jl_gc_enable_finalizers(ct, 1);

    for (size_t i = 0; i < jl_current_modules.size; i += 2) {
        if (jl_current_modules.table[i + 1] != HT_NOTFOUND) {
            jl_printf(JL_STDERR, "\nWARNING: detected unclosed module: ");
            jl_static_show(JL_STDERR, (jl_value_t*)jl_current_modules.table[i]);
            jl_printf(JL_STDERR, "\n  ** incremental compilation may be broken for this module **\n\n");
        }
    }

    jl_serialized_heap_t *heap = (jl_serialized_heap_t*)malloc_s(sizeof(jl_serialized_heap_t));
    heap->s = s;
    heap->checksum = checksum;
    heap->srctextpos = srctextpos;
    heap->split = split;
    heap->no_native = opts.no_native;
    heap->compress = opts.compress;
    result = jl_box_voidpointer(heap);
    result = (jl_value_t*)jl_svec2(result, udeps ? (jl_value_t*)udeps : jl_nothing);
    JL_GC_POP();
    return result;
}

// Write the serialized `heap` (with the dependencies `udeps` of a package image) to `ji` and the
// native code to the other files (each NULL if not wanted), or drop the native code of a split
// package image without any. This consumes both.
JL_DLLEXPORT void jl_write_image(void *heap, jl_value_t *udeps, void *native_code,
                                 const char *ji, const char *o, const char *bc,
                                 const char *unopt_bc, const char *asm_) JL_CANSAFEPOINT
{
    jl_serialized_heap_t h = *(jl_serialized_heap_t*)heap;
    if (native_code ? !(o || bc || unopt_bc || asm_) : (o || bc || unopt_bc || asm_))
        jl_error("native output files need native code, and native code needs one");
    if (h.split ? !ji : (ji != NULL) == (native_code != NULL))
        jl_error("a split image needs a `ji` file, and an image without native code needs one");
    free(heap);
    ios_t f;
    if (ji) {
        if (ios_file(&f, ji, 1, 1, 1, 1) == NULL)
            jl_errorf("cannot open system image file \"%s\" for writing", ji);
        // It would be a waste to allocate a huge buffer only to write it all
        // immediately to the file.
        ios_bufmode(&f, bm_none);
        ios_write(&f, (const char *)h.s->buf, (size_t)h.s->size);
        ios_close(h.s);
        free(h.s);
        ios_bufmode(&f, bm_block);
    }

    if (native_code && h.no_native) {
        // the .ji was written standalone, so no native image is needed
        jl_free_native(native_code);
        jl_postoutput_hook();
    }
    else if (native_code) {
        const char *unpack_func =
            h.split ? (h.compress ? "jl_image_unpack_split_zstd" : "jl_image_unpack_split") :
                      (h.compress ? "jl_image_unpack_zstd" : "jl_image_unpack_uncomp");

        // jl_dump_native will close and free s when appropriate
        // this is a horrible abstraction, but
        // this helps reduce live memory significantly
        jl_dump_native(native_code, bc, unopt_bc, o, asm_, ji ? NULL : h.s, h.checksum,
                       unpack_func, NULL);
        jl_postoutput_hook();
    }

    if (ji) {
        if (jl_options.incremental)
            write_srctext(&f, udeps == jl_nothing ? NULL : (jl_array_t*)udeps, h.srctextpos);
        ios_close(&f);
    }
    image_written = 1;
}

// Write the image requested by the `--output-*` options, unless one was written already, with the
// driver that the compiler registered (see `Compiler.write_compiler_output`)
JL_DLLEXPORT void jl_write_compiler_output(void) JL_CANSAFEPOINT
{
    if (!jl_generating_output() || image_written) {
        return;
    }
    if (!jl_module_init_order) {
        jl_printf(JL_STDERR, "WARNING: --output requested, but no modules defined during run\n");
        return;
    }
    if (!jl_write_compiler_output_func)
        jl_error("no compiler is available to write the image");
    jl_value_t *f = jl_write_compiler_output_func;
    jl_apply(&f, 1);
}

#ifdef __cplusplus
}
#endif
