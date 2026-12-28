// This file is a part of Julia. License is MIT: https://julialang.org/license

#include <stdint.h>
#include <string.h>
#include <stdio.h>
#include <inttypes.h>

#include "julia.h"
#include "julia_internal.h"
#include "support/strhash.h"

static int codegen_imaging_mode(void) JL_NOTSAFEPOINT
{
    return jl_options.image_codegen || (jl_generating_output() && jl_options.use_pkgimages);
}

// Images carry counters for every scope; registration selects the counters
// to report. Allocation counters are not supported in images.
JL_DLLEXPORT uint8_t jl_image_coverage_config(void) JL_NOTSAFEPOINT
{
    if (jl_options.malloc_log != JL_LOG_NONE || jl_options.code_coverage == JL_LOG_NONE)
        return JL_IMAGE_COVERAGE_NONE;
    return jl_options.code_coverage_mode == JL_COVERAGE_MODE_COUNT ?
           JL_IMAGE_COVERAGE_COUNT : JL_IMAGE_COVERAGE_HIT;
}

// coverage instrumentation of the sysimage
static uint8_t sysimg_coverage_config = JL_IMAGE_COVERAGE_NONE;

// Without coverage, accept plain images and images matching the sysimage.
// With coverage, count counters can also serve hit requests.
JL_DLLEXPORT int jl_match_cache_coverage(uint8_t requested, uint8_t actual) JL_NOTSAFEPOINT
{
    if (requested == JL_IMAGE_COVERAGE_NONE)
        return actual == JL_IMAGE_COVERAGE_NONE || actual == sysimg_coverage_config;
    return actual == requested || actual == JL_IMAGE_COVERAGE_COUNT;
}

JL_DLLEXPORT uint8_t jl_sysimage_coverage_config(void) JL_NOTSAFEPOINT
{
    return sysimg_coverage_config;
}

// Logging for code coverage and memory allocation

#define logdata_blocksize 32 // target getting nearby lines in the same general cache area and reducing calls to malloc by chunking
typedef _Atomic(uint64_t) logdata_counter_t;
// This is a struct because GCC 7 rejects uses of a typedef for an array of atomics.
typedef struct {
    logdata_counter_t counters[logdata_blocksize];
} logdata_block;

// Per-file line data: a growable array of logdata_block pointers, indexed by block number.
typedef struct {
    logdata_block **blocks;
    size_t len;
    size_t cap;
} logdata_vec_t;

// A logdata_t is a string-keyed hash table mapping filenames to logdata_vec_t.
// We store the logdata_vec_t pointer as the htable value.
typedef htable_t logdata_t;

static void logdata_vec_resize(logdata_vec_t *v, size_t newlen) JL_NOTSAFEPOINT
{
    if (newlen > v->cap) {
        size_t newcap = v->cap ? v->cap * 2 : 8;
        if (newcap < newlen) newcap = newlen;
        v->blocks = (logdata_block **)realloc_s(v->blocks, newcap * sizeof(logdata_block *));
        memset(v->blocks + v->cap, 0, (newcap - v->cap) * sizeof(logdata_block *));
        v->cap = newcap;
    }
    v->len = newlen;
}

static logdata_vec_t *logdata_get_or_create(logdata_t *ld, const char *filename) JL_NOTSAFEPOINT
{
    void **bp = strhash_bp(ld, (void *)filename);
    if (*bp == HT_NOTFOUND) {
        logdata_vec_t *v = (logdata_vec_t *)calloc_s(sizeof(logdata_vec_t));
        *bp = v;
    }
    return (logdata_vec_t *)*bp;
}

static uv_mutex_t coverage_lock;

// A frame that holds coverage_lock must not be discarded, since nothing else can release the lock.
// So while a thread takes or holds it, coverage_locked is set. If a fatal signal finds thread 0 in
// that state, unlock_coverage runs the exit, which needs the lock to write the data (see
// jl_exit_thread0). And jl_abandon_try_commit then refuses to abandon the task.
static void lock_coverage(void) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER
{
    jl_task_t *ct = jl_get_current_task();
    if (ct != NULL) {
        jl_atomic_store_relaxed(&ct->ptls->coverage_locked, 1);
        jl_signal_fence();
    }
    uv_mutex_lock(&coverage_lock);
}

static void unlock_coverage(void) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE
{
    uv_mutex_unlock(&coverage_lock);
    jl_task_t *ct = jl_get_current_task();
    if (ct != NULL) {
        jl_signal_fence();
        jl_atomic_store_relaxed(&ct->ptls->coverage_locked, 0);
        jl_signal_fence();
#ifndef _OS_WINDOWS_
        if (ct->ptls->tid == 0 && jl_atomic_load_relaxed(&jl_exit_thread0_pending))
            jl_exit_thread0_pending_cb();
#endif
    }
}

static logdata_counter_t *allocLine(logdata_vec_t *vec, int line) JL_NOTSAFEPOINT
{
    unsigned block = line / logdata_blocksize;
    line = line % logdata_blocksize;
    if (vec->len <= block)
        logdata_vec_resize(vec, block + 1);
    jl_assume(vec->blocks != NULL);
    if (vec->blocks[block] == NULL) {
        vec->blocks[block] = (logdata_block *)calloc_s(sizeof(logdata_block));
    }
    logdata_block *data = vec->blocks[block];
    if (jl_atomic_load_relaxed(&data->counters[line]) == 0)
        jl_atomic_store_relaxed(&data->counters[line], 1);
    return &data->counters[line];
}

// Code coverage

static logdata_t coverageData;

// The JIT registers (runtime slot, module counter) pairs after linking. Module
// counters are folded into the per-line runtime slots before writing a report.
// JIT code is not unloaded, so the counter addresses remain valid.
static arraylist_t registered_counters;

// Fold the registered per-module counters into the canonical slots.
// The caller must hold coverage_lock.
static void fold_registered_counters(void) JL_NOTSAFEPOINT
{
    for (size_t i = 0; i < registered_counters.len; i += 2) {
        logdata_counter_t *slot = (logdata_counter_t*)registered_counters.items[i];
        logdata_counter_t *counter = (logdata_counter_t*)registered_counters.items[i + 1];
        uint64_t value = jl_atomic_load_relaxed(counter);
        if (value == 0)
            continue;
        if (jl_options.code_coverage_mode == JL_COVERAGE_MODE_HIT) {
            // Folding is idempotent, so the module counter need not be reset.
            jl_atomic_store_relaxed(slot, 2);
        }
        else {
            // Reset the delta after folding it. Concurrent updates can make
            // count mode approximate.
            jl_atomic_store_relaxed(counter, 0);
            jl_atomic_store_relaxed(slot, jl_atomic_load_relaxed(slot) + value);
        }
    }
}

static int is_skip_filename(const char *filename) JL_NOTSAFEPOINT
{
    if (!filename || filename[0] == '\0') return 1;
    if (strcmp(filename, "none") == 0) return 1;
    if (strcmp(filename, "no file") == 0) return 1;
    if (strcmp(filename, "<missing>") == 0) return 1;
    return 0;
}

static int path_is_under(const char *path, const char *tracked, size_t tlen) JL_NOTSAFEPOINT
{
    while (tlen > 0 && (tracked[tlen - 1] == '/' || tracked[tlen - 1] == PATHSEPSTRING[0]))
        tlen--;
    if (tlen == 0)
        return jl_isabspath(path); // the filesystem root: every absolute path
    if (strncmp(path, tracked, tlen) != 0)
        return 0;
    char next = path[tlen];
    return next == '\0' || next == '/' || next == PATHSEPSTRING[0];
}

static int path_is_under_any(const char *path, const char *list) JL_NOTSAFEPOINT
{
    while (1) {
        const char *end = strchr(list, PATHLISTSEPSTRING[0]);
        size_t len = end ? (size_t)(end - list) : strlen(list);
        if (len > 0 && path_is_under(path, list, len))
            return 1;
        if (!end)
            return 0;
        list = end + 1;
    }
}

JL_DLLEXPORT int jl_path_is_tracked_by(const char *path, const char *tracked) JL_NOTSAFEPOINT
{
    if (tracked == NULL || path == NULL)
        return 0;
    return path_is_under_any(path, tracked);
}

JL_DLLEXPORT int jl_path_is_coverage_excluded(const char *path) JL_NOTSAFEPOINT
{
    const char *list = jl_options.coverage_exclude;
    if (list == NULL || path == NULL || !jl_isabspath(path))
        return 0;
    return path_is_under_any(path, list);
}

// Whether `--code-coverage=@<paths>` selects `path`.
JL_DLLEXPORT int jl_path_is_tracked(const char *path) JL_NOTSAFEPOINT
{
    return jl_path_is_tracked_by(path, jl_options.tracked_path);
}

// Whether `--track-allocation=@<paths>` selects `path`.
JL_DLLEXPORT int jl_path_is_malloc_tracked(const char *path) JL_NOTSAFEPOINT
{
    return jl_path_is_tracked_by(path, jl_options.malloc_tracked_path);
}

JL_DLLEXPORT int jl_coverage_enabled_for(jl_module_t *m, const char *filename) JL_NOTSAFEPOINT
{
    if (codegen_imaging_mode() || jl_generating_output() || is_skip_filename(filename) ||
        jl_path_is_coverage_excluded(filename))
        return 0;
    switch (jl_options.code_coverage) {
    case JL_LOG_ALL:
        return 1;
    case JL_LOG_USER:
    case JL_LOG_PATH:
        return m != NULL && jl_base_module != NULL && jl_core_module != NULL &&
               !jl_is_submodule(m, jl_base_module) && !jl_is_submodule(m, jl_core_module);
    default:
        return 0;
    }
}

JL_DLLEXPORT void jl_coverage_alloc_line(const char *filename, int line)
{
    assert(!codegen_imaging_mode());
    if (is_skip_filename(filename) || line < 0)
        return;
    lock_coverage();
    allocLine(logdata_get_or_create(&coverageData, filename), line);
    unlock_coverage();
}

JL_DLLEXPORT logdata_counter_t *jl_coverage_data_pointer(const char *filename, int line)
{
    lock_coverage();
    logdata_counter_t *ret = allocLine(logdata_get_or_create(&coverageData, filename), line);
    unlock_coverage();
    return ret;
}

JL_DLLEXPORT void jl_coverage_register_counter(logdata_counter_t *slot, logdata_counter_t *counter)
{
    lock_coverage();
    arraylist_push(&registered_counters, slot);
    arraylist_push(&registered_counters, counter);
    unlock_coverage();
}

// Whether the code of an image with coverage table `cov` collects the
// requested coverage.
static int image_coverage_compatible(const jl_image_coverage_t *cov) JL_NOTSAFEPOINT
{
    uint8_t config = jl_image_coverage_config();
    if (cov == NULL || config == JL_IMAGE_COVERAGE_NONE)
        return 0;
    return jl_match_cache_coverage(config, (uint8_t)cov->config);
}

// Register counters, including zero counts for unreached lines. Path scopes
// are filtered when writing reports, just as for JIT and interpreter counters.
// Return whether the image's code collects the requested coverage.
int jl_register_image_coverage(const void *table, int is_sysimg)
{
    const jl_image_coverage_t *cov = (const jl_image_coverage_t*)table;
    int matched = image_coverage_compatible(cov);
    if (is_sysimg) {
        sysimg_coverage_config = cov ? (uint8_t)cov->config : JL_IMAGE_COVERAGE_NONE;
    }
    if (!matched)
        return 0;
    int user_only = jl_options.code_coverage == JL_LOG_USER;
    for (uint64_t i = 0; i < cov->nentries; i++) {
        const jl_image_coverage_entry_t *e = &cov->entries[i];
        if (user_only && !(e->flags & JL_IMAGE_COVERAGE_ENTRY_USER))
            continue;
        jl_coverage_register_counter(jl_coverage_data_pointer(e->file, e->line), e->counter);
    }
    return 1;
}

// Build ids of the plain images the loader approved for path coverage.
// Protected by coverage_lock.
static jl_uuid_t *plain_images;
static size_t nplain_images, plain_images_cap;

// The caller must hold coverage_lock.
static int plain_image_accepted(uint64_t hi, uint64_t lo) JL_NOTSAFEPOINT
{
    for (size_t i = 0; i < nplain_images; i++) {
        if (plain_images[i].hi == hi && plain_images[i].lo == lo)
            return 1;
    }
    return 0;
}

JL_DLLEXPORT int jl_coverage_plain_image_accepted(uint64_t hi, uint64_t lo)
{
    lock_coverage();
    int accepted = plain_image_accepted(hi, lo);
    unlock_coverage();
    return accepted;
}

JL_DLLEXPORT void jl_coverage_accept_plain_image(uint64_t hi, uint64_t lo)
{
    lock_coverage();
    if (!plain_image_accepted(hi, lo)) {
        if (nplain_images == plain_images_cap) {
            plain_images_cap = plain_images_cap ? 2 * plain_images_cap : 16;
            plain_images = (jl_uuid_t*)realloc_s(plain_images, plain_images_cap * sizeof(jl_uuid_t));
        }
        plain_images[nplain_images++] = (jl_uuid_t){hi, lo};
    }
    unlock_coverage();
}

JL_DLLEXPORT void jl_coverage_visit_line(const char *filename, size_t len, int line) JL_CANSAFEPOINT
{
    // TODO: remove `len` and use C-style strings exclusively
    //       (kept for backwards-compatibility with JuliaInterpreter)
    assert(filename[len] == '\0');
    if (codegen_imaging_mode() || is_skip_filename(filename) || line < 0)
        return;
    lock_coverage();
    logdata_vec_t *vec = logdata_get_or_create(&coverageData, filename);
    logdata_counter_t *ptr = allocLine(vec, line);
    if (jl_options.code_coverage_mode == JL_COVERAGE_MODE_HIT) {
        // Match codegen's hit encoding: 2 means reached and is reported as 1.
        jl_atomic_store_relaxed(ptr, 2);
    }
    else {
        uint64_t value = jl_atomic_load_relaxed(ptr);
        jl_atomic_store_relaxed(ptr, value + 1);
    }
    unlock_coverage();
}

// Memory allocation log (malloc_log)

static logdata_t mallocData;

JL_DLLEXPORT logdata_counter_t *jl_malloc_data_pointer(const char *filename, int line) JL_NOTSAFEPOINT
{
    lock_coverage();
    logdata_counter_t *ret = allocLine(logdata_get_or_create(&mallocData, filename), line);
    unlock_coverage();
    return ret;
}

static void clear_log_data(logdata_t *logData) JL_NOTSAFEPOINT
{
    size_t sz = logData->size;
    void **tab = logData->table;
    for (size_t i = 0; i < sz; i += 2) {
        if (tab[i] == HT_NOTFOUND || tab[i+1] == HT_NOTFOUND)
            continue;
        logdata_vec_t *vec = (logdata_vec_t *)tab[i+1];
        for (size_t j = 0; j < vec->len; j++) {
            if (vec->blocks[j]) {
                logdata_block *data = vec->blocks[j];
                for (int k = 0; k < logdata_blocksize; k++) {
                    if (jl_atomic_load_relaxed(&data->counters[k]) > 0)
                        jl_atomic_store_relaxed(&data->counters[k], 1);
                }
            }
        }
    }
    jl_gc_sync_total_bytes(0);
}

// Resets the malloc counts.
JL_DLLEXPORT void jl_clear_malloc_data(void) JL_NOTSAFEPOINT
{
    lock_coverage();
    clear_log_data(&mallocData);
    unlock_coverage();
}

// Resets the code coverage
JL_DLLEXPORT void jl_clear_coverage_data(void) JL_NOTSAFEPOINT
{
    lock_coverage();
    for (size_t i = 0; i < registered_counters.len; i += 2) {
        logdata_counter_t *counter = (logdata_counter_t*)registered_counters.items[i + 1];
        jl_atomic_store_relaxed(counter, 0);
    }
    clear_log_data(&coverageData);
    unlock_coverage();
}

// Julia filenames use UTF-8, whereas Windows fopen uses the active code page.
static FILE *coverage_fopen(const char *filename, const char *mode) JL_NOTSAFEPOINT
{
#ifdef _OS_WINDOWS_
    const wchar_t *wfilename = ios_utf8_to_wchar(filename);
    const wchar_t *wmode = ios_utf8_to_wchar(mode);
    FILE *file = _wfopen(wfilename, wmode);
    free((void*)wfilename);
    free((void*)wmode);
    return file;
#else
    return fopen(filename, mode);
#endif
}

static int coverage_path_is_selected(const char *path) JL_NOTSAFEPOINT
{
    if (jl_options.code_coverage == JL_LOG_PATH && !jl_path_is_tracked(path))
        return 0;
    return !jl_path_is_coverage_excluded(path);
}

// Base source locations in system images are relative to the installed base
// directory. Resolve them only when applying a path filter to a report.
static int coverage_file_is_selected(logdata_t *logData, const char *filename) JL_NOTSAFEPOINT
{
    if (logData != &coverageData ||
        (jl_options.code_coverage != JL_LOG_PATH && jl_options.coverage_exclude == NULL))
        return 1;
    if (jl_isabspath(filename))
        return coverage_path_is_selected(filename);
    char path[4096];
    snprintf(path, sizeof(path), "%s/../share/julia/base/%s", jl_options.julia_bindir, filename);
    uv_fs_t req;
    int selected = jl_options.code_coverage != JL_LOG_PATH;
    if (uv_fs_realpath(NULL, &req, path, NULL) == 0)
        selected = coverage_path_is_selected((const char*)req.ptr);
    uv_fs_req_cleanup(&req);
    return selected;
}

static void write_log_data(logdata_t *logData, const char *extension) JL_NOTSAFEPOINT
{
    char base[4096];
    snprintf(base, sizeof(base), "%s/../share/julia/base/", jl_options.julia_bindir);
    size_t sz = logData->size;
    void **tab = logData->table;
    for (size_t i = 0; i < sz; i += 2) {
        if (tab[i] == HT_NOTFOUND || tab[i+1] == HT_NOTFOUND)
            continue;
        const char *filename = (const char *)tab[i];
        if (!coverage_file_is_selected(logData, filename))
            continue;
        logdata_vec_t *values = (logdata_vec_t *)tab[i+1];
        if (values->len == 0) continue;

        char fullpath[4096];
        if (!jl_isabspath(filename))
            snprintf(fullpath, sizeof(fullpath), "%s%s", base, filename);
        else
            snprintf(fullpath, sizeof(fullpath), "%s", filename);

        FILE *inf = coverage_fopen(fullpath, "r");
        if (!inf)
            continue;

        char outpath[4096];
        snprintf(outpath, sizeof(outpath), "%s%s", fullpath, extension);
        FILE *outf = coverage_fopen(outpath, "wb");
        if (outf) {
            int l = 1;
            unsigned block = 0;
            int c = getc(inf);
            while (c != EOF) {
                logdata_block *data = NULL;
                if (block < values->len) {
                    data = values->blocks[block];
                }
                uint64_t value = data ? jl_atomic_load_relaxed(&data->counters[l]) : 0;
                if (++l >= logdata_blocksize) {
                    l = 0;
                    block++;
                }
                if (value == 0)
                    fprintf(outf, "        -");
                else
                    fprintf(outf, "%9" PRIu64, value - 1);
                putc(' ', outf);
                while (c != EOF && c != '\n') {
                    putc(c, outf);
                    c = getc(inf);
                }
                putc('\n', outf);
                if (c == '\n')
                    c = getc(inf);
            }
            fclose(outf);
        }
        fclose(inf);
    }
}

static void write_lcov_data(logdata_t *logData, const char *outfile) JL_NOTSAFEPOINT
{
    FILE *outf = coverage_fopen(outfile, "ab");
    if (!outf) return;
    size_t sz = logData->size;
    void **tab = logData->table;
    for (size_t i = 0; i < sz; i += 2) {
        if (tab[i] == HT_NOTFOUND || tab[i+1] == HT_NOTFOUND)
            continue;
        const char *filename = (const char *)tab[i];
        if (!coverage_file_is_selected(logData, filename))
            continue;
        logdata_vec_t *values = (logdata_vec_t *)tab[i+1];
        if (values->len == 0) continue;

        fprintf(outf, "SF:%s\n", filename);
        size_t n_covered = 0;
        size_t n_instrumented = 0;
        size_t lno = 0;
        for (size_t j = 0; j < values->len; j++) {
            if (values->blocks[j]) {
                logdata_block *data = values->blocks[j];
                for (int k = 0; k < logdata_blocksize; k++) {
                    uint64_t cov = jl_atomic_load_relaxed(&data->counters[k]);
                    if (cov > 0) {
                        n_instrumented++;
                        if (cov > 1)
                            n_covered++;
                        fprintf(outf, "DA:%zu,%" PRIu64 "\n", lno, cov - 1);
                    }
                    lno++;
                }
            }
            else {
                lno += logdata_blocksize;
            }
        }
        fprintf(outf, "LH:%zu\n", n_covered);
        fprintf(outf, "LF:%zu\n", n_instrumented);
        fprintf(outf, "end_of_record\n");
    }
    fclose(outf);
}

JL_DLLEXPORT void jl_write_coverage_data(const char *output)
{
    lock_coverage();
    fold_registered_counters();
    if (output) {
        size_t len = strlen(output);
        if (len >= 5 && strcmp(output + len - 5, ".info") == 0) {
            char *formatted = jl_format_filename(output);
            write_lcov_data(&coverageData, formatted);
            free(formatted);
        }
    }
    else {
        char stm[32];
        snprintf(stm, sizeof(stm), ".%d.cov", uv_os_getpid());
        write_log_data(&coverageData, stm);
    }
    unlock_coverage();
}

void jl_write_malloc_log(void)
{
    lock_coverage();
    char stm[32];
    snprintf(stm, sizeof(stm), ".%d.mem", uv_os_getpid());
    write_log_data(&mallocData, stm);
    unlock_coverage();
}

void jl_init_coverage(void)
{
    uv_mutex_init(&coverage_lock);
    strhash_new(&coverageData, 0);
    strhash_new(&mallocData, 0);
    arraylist_new(&registered_counters, 0);
}
