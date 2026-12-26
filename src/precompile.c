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

static void write_srctext(ios_t *f, jl_array_t *udeps) JL_CANSAFEPOINT {
    // Write the source-text for the dependent files
    if (udeps) {
        // Each source-text file is written as
        //   int32: length of abspath
        //   char*: abspath
        //   uint64: length of src text
        //   char*: src text
        // At the end we write int32(0) as a terminal sentinel.
        size_t len = jl_array_nrows(udeps);
        jl_value_t *srctext_func = NULL;
        jl_value_t *srctext = NULL;
        jl_value_t *replace_depot_func = NULL;
        jl_value_t *normalize_depots_func = NULL;
        jl_value_t *deptuple = NULL;
        jl_value_t *depots = NULL;
        jl_task_t *ct = jl_current_task;
        size_t last_age = ct->world_age;
        ct->world_age = jl_atomic_load_acquire(&jl_world_counter);
        JL_GC_PUSH6(&deptuple, &depots, &srctext_func, &srctext, &replace_depot_func, &normalize_depots_func);
        srctext_func = jl_eval_global_var(jl_base_module, jl_symbol("_dependency_srctext"), jl_current_task->world_age);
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
                // The file may have changed since it was compiled, so its current
                // contents cannot be used without checking them
                jl_value_t *srctext_args[2] = {srctext_func, deptuple};
                srctext = jl_apply(srctext_args, 2);
                if (srctext == jl_nothing) {
                    jl_printf(JL_STDERR, "WARNING: could not cache source text for \"%s\".\n",
                              abspathstr);
                    continue;
                }
                JL_TYPECHK(write_srctext, string, srctext);

                jl_value_t *replace_depot_args[3];
                replace_depot_args[0] = replace_depot_func;
                replace_depot_args[1] = abspath;
                replace_depot_args[2] = depots;
                jl_value_t *depalias = (jl_value_t*)jl_apply(replace_depot_args, 3);

                size_t slen = jl_string_len(depalias);
                write_int32(f, slen);
                ios_write(f, jl_string_data(depalias), slen);
                size_t textlen = jl_string_len(srctext);
                write_uint64(f, textlen);
                ios_write(f, jl_string_data(srctext), textlen);
            }
        }
        ct->world_age = last_age;
#undef jl_is_deptuple
        JL_GC_POP();
    }
    write_int32(f, 0); // mark the end of the source text
}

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

// the compiler's function to write the image requested by the `--output-*` options
// (saved in the image, like `jl_typeinf_func`)
jl_value_t *jl_write_compiler_output_func JL_GLOBALLY_ROOTED = NULL;

JL_DLLEXPORT void jl_set_write_compiler_output_func(jl_value_t *f) JL_NOTSAFEPOINT
{
    jl_write_compiler_output_func = (jl_value_t*)f;
}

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
    if (jl_svec_len(code) != 3)
        jl_error("expected the inferred code of an image");
    return (jl_svec_t*)code;
}

typedef struct {
    ios_t *s;
    uint32_t checksum;
    int split;
    int no_native;
    int compress;
} jl_serialized_heap_t;

// Serialize the heap of the image for all modules defined in the process thus far including the
// target CIs (see `Compiler.collect_and_infer_code`) and native code (if any). Returns svec(heap,
// udeps): the heap to pass to `jl_write_image` and any dependencies for a package image.
//
// Method caches in the serialized heap are modified: They are reconstructed based on CIs in `code`
// unless it was opted to keep the existing runtime caches via `preserve_method_caches`.
JL_DLLEXPORT jl_value_t *jl_serialize_heap(jl_value_t *code, void *native_code, int trim,
                                           int split, int strip_ir, int strip_metadata,
                                           int compress, int preserve_method_caches) JL_CANSAFEPOINT
{
    jl_array_t *worklist = jl_image_worklist();
    jl_svec_t *image_code = jl_check_image_code(code);
    if (preserve_method_caches && (jl_options.incremental || native_code))
        jl_error("only a system image without native code can preserve its method caches");
    if (split && !native_code)
        jl_error("a split image needs native code");
    if (compress && !split)
        jl_error("only a split image can be compressed");
    if (trim && (jl_options.incremental || !native_code))
        jl_error("only a system image with native code can be trimmed");
    JL_TYPECHK(jl_serialize_heap, array_any, jl_svecref(image_code, 2));
    jl_array_t *ext_foreign_cis = (jl_array_t*)jl_svecref(image_code, 2);
    jl_image_options_t opts;
    opts.trim = trim;
    opts.strip_ir = strip_ir;
    opts.strip_metadata = strip_metadata;
    opts.preserve_method_caches = preserve_method_caches;
    opts.emit_split = split;
    opts.no_native = native_code && split && jl_options.incremental &&
                     jl_native_code_is_empty(native_code);
    opts.compress = opts.no_native ? 0 : compress;
    opts.cpu_target = jl_options.cpu_target;

    jl_array_t *image_worklist = jl_options.incremental ? worklist : NULL;
    jl_array_t *mod_array = NULL, *init_order = NULL, *udeps = NULL;
    jl_value_t *result = NULL;
    JL_GC_PUSH4(&mod_array, &init_order, &udeps, &result);
    uint32_t checksum = 0;
    ios_t *s = NULL;

    // TODO: remove this wait once `jl_create_system_image` has a lock-aware suspend, which
    // will allow the driver to decide whether to wait for the scheduler to quiesce or
    // merely rely on the serializer to suspend all tasks
    jl_task_wait_empty();

    init_order = jl_image_init_order(worklist);
    // __toplevel__ modules loaded in this session (from Base.loaded_modules_array)
    mod_array = jl_get_loaded_modules();
    s = jl_prepare_system_image(image_worklist, &opts, mod_array, &udeps);
    checksum = jl_create_system_image(native_code, (jl_value_t*)image_code, image_worklist,
                                      &opts, s, mod_array, init_order,
                                      ext_foreign_cis);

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
    heap->split = split;
    heap->no_native = opts.no_native;
    heap->compress = opts.compress;
    result = jl_box_voidpointer(heap);
    result = (jl_value_t*)jl_svec2(result, udeps ? (jl_value_t*)udeps : jl_nothing);
    JL_GC_POP();
    return result;
}

JL_DLLEXPORT void jl_free_serialized_heap(jl_serialized_heap_t *heap) JL_NOTSAFEPOINT
{
    ios_close(heap->s);
    free(heap->s);
    free(heap);
}

// Write the heap (from `jl_serialize_heap`) and its native code to any non-NULL files requested.
// The heap and native code are both destroyed during image emission (ownership is taken by this
// function).
JL_DLLEXPORT void jl_write_image(jl_serialized_heap_t *heap, jl_value_t *udeps, void *native_code,
                                 const char *ji, const char *o, const char *bc,
                                 const char *unopt_bc, const char *asm_) JL_CANSAFEPOINT
{
    int native_files = o || bc || unopt_bc || asm_;
    if (native_code && !native_files)
        jl_error("native code needs an `o`, `bc`, `unopt_bc` or `asm` file to be written to");
    if (!native_code && native_files)
        jl_error("an `o`, `bc`, `unopt_bc` or `asm` file needs native code");
    if ((heap->split || !native_code) && !ji)
        jl_error("a split image, or one without native code, needs a `ji` file");
    if (!heap->split && native_code && ji)
        jl_error("only the heap of a split image is written to a `ji` file");
    ios_t f;
    if (ji) {
        if (ios_file(&f, ji, 1, 1, 1, 1) == NULL)
            jl_errorf("cannot open system image file \"%s\" for writing", ji);
        // It would be a waste to allocate a huge buffer only to write it all
        // immediately to the file.
        ios_bufmode(&f, bm_none);
        ios_write(&f, (const char *)heap->s->buf, (size_t)heap->s->size);
        ios_close(heap->s);
        free(heap->s);
        ios_bufmode(&f, bm_block);
    }

    if (native_code && heap->no_native) {
        // the .ji was written standalone, so no native image is needed
        jl_free_native(native_code);
        jl_postoutput_hook();
    }
    else if (native_code) {
        const char *unpack_func =
            heap->split ? (heap->compress ? "jl_image_unpack_split_zstd" : "jl_image_unpack_split") :
                         (heap->compress ? "jl_image_unpack_zstd" : "jl_image_unpack_uncomp");

        // jl_dump_native will close and free s when appropriate
        // this is a horrible abstraction, but
        // this helps reduce live memory significantly
        jl_dump_native(native_code, bc, unopt_bc, o, asm_, ji ? NULL : heap->s, heap->checksum,
                       unpack_func, NULL);
        jl_postoutput_hook();
    }

    if (ji) {
        if (jl_options.incremental)
            write_srctext(&f, udeps == jl_nothing ? NULL : (jl_array_t*)udeps);
        ios_close(&f);
    }
    free(heap);
}

// Write the image requested by the `--output-*` options.
//
// Like `main`, a program can choose the function that does this, by setting the global
// `#__write_compiler_output__#` in `Main`. It is called in the latest world. Otherwise the
// compiler's function is called, in the world of type inference.
JL_DLLEXPORT void jl_write_compiler_output(void) JL_CANSAFEPOINT
{
    if (!jl_generating_output())
        jl_error("no image was requested with an --output option");
    if (!jl_module_init_order) {
        jl_printf(JL_STDERR, "WARNING: --output requested, but no modules defined during run\n");
        return;
    }
    jl_task_t *ct = jl_current_task;
    size_t last_age = ct->world_age;
    size_t latest = jl_get_world_counter();
    jl_sym_t *marker = jl_symbol("#__write_compiler_output__#");
    jl_value_t *f = jl_get_global_value(jl_main_module, marker, latest);
    JL_GC_PUSH1(&f);
    if (f && f != jl_nothing) {
        ct->world_age = latest;
        // keep the program's choice out of the image
        jl_set_global(jl_main_module, marker, jl_nothing);
    }
    else {
        if (!jl_write_compiler_output_func)
            jl_error("no compiler is available to write the image");
        ct->world_age = jl_typeinf_world;
        f = jl_write_compiler_output_func;
    }
    jl_apply(&f, 1);
    JL_GC_POP();
    ct->world_age = last_age;
}

#ifdef __cplusplus
}
#endif
