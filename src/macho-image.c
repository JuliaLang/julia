// This file is a part of Julia. License is MIT: https://julialang.org/license

// Maps the dylib of a package image without dyld.
//
// dyld rebuilds its description of every loaded image on each `dlopen`, so the cost of
// loading a library grows with the number of libraries already loaded. A package image
// needs little from dyld: its segments mapped, its chained fixups applied and its unwind
// tables findable.

#include <fcntl.h>
#include <dlfcn.h>
#include <pthread.h>
#include <stdio.h>
#include <string.h>
#include <errno.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <mach-o/loader.h>
#include <mach-o/nlist.h>
#include <mach-o/fixup-chains.h>

#include "julia.h"
#include "julia_internal.h"
#include "julia_assert.h"

#ifdef __cplusplus
extern "C" {
#endif

#ifdef _CPU_AARCH64_
#define JL_MACHO_CPUTYPE CPU_TYPE_ARM64
#else
#define JL_MACHO_CPUTYPE CPU_TYPE_X86_64
#endif

typedef struct {
    _Atomic(uintptr_t) base; // 0 once unmapped
    size_t size;
    char *path;
    dev_t dev;
    ino_t ino;
    size_t refcount; // protected by macho_lock
    int nodelete; // sticky once requested, protected by macho_lock
    uintptr_t unwind_info, eh_frame;
    size_t unwind_info_size, eh_frame_size;
    const struct nlist_64 *exports;
    uint32_t nexports;
    const char *strtab;
    uint32_t strsize;
} macho_image_t;

// Read without `macho_lock` from signal handlers and by the unwinder of a suspended thread.
// Fields read without the lock do not change once published, except that `base` goes back to 0 when
// the image is closed. Entries and the tables listing them are never reused, moved or
// freed: a full table is copied into one twice its size, and the old one is left in place.
typedef struct {
    size_t capacity;
    _Atomic(macho_image_t*) images[];
} macho_table_t;
static _Atomic(macho_table_t*) macho_table;
static _Atomic(size_t) macho_nimages;
static pthread_mutex_t macho_lock = PTHREAD_MUTEX_INITIALIZER;

// The image mapped over `addr`, and in `*pbase` where it is mapped. `img->base` may be 0 by
// the time the caller reads it again.
static macho_image_t *macho_find(uintptr_t addr, uintptr_t *pbase) JL_NOTSAFEPOINT
{
    size_t n = jl_atomic_load_acquire(&macho_nimages);
    macho_table_t *table = jl_atomic_load_acquire(&macho_table);
    for (size_t i = 0; i < n; i++) {
        macho_image_t *img = jl_atomic_load_relaxed(&table->images[i]);
        uintptr_t base = jl_atomic_load_acquire(&img->base);
        if (base && addr - base < img->size) {
            *pbase = base;
            return img;
        }
    }
    return NULL;
}

// An entry to describe a newly mapped image with, which is visible to `macho_find` once
// its `base` is set. Called with `macho_lock` held.
static macho_image_t *macho_new_entry(void) JL_NOTSAFEPOINT
{
    size_t n = jl_atomic_load_relaxed(&macho_nimages);
    macho_table_t *table = jl_atomic_load_relaxed(&macho_table);
    if (table == NULL || n == table->capacity) {
        size_t capacity = table ? 2 * table->capacity : 64;
        macho_table_t *grown = (macho_table_t*)calloc_s(sizeof(macho_table_t) + capacity * sizeof(macho_image_t*));
        grown->capacity = capacity;
        for (size_t i = 0; i < n; i++)
            jl_atomic_store_relaxed(&grown->images[i], jl_atomic_load_relaxed(&table->images[i]));
        jl_atomic_store_release(&macho_table, grown);
        table = grown;
    }
    macho_image_t *img = (macho_image_t*)calloc_s(sizeof(macho_image_t));
    jl_atomic_store_relaxed(&table->images[n], img);
    jl_atomic_store_release(&macho_nimages, n + 1);
    return img;
}

struct unw_dynamic_unwind_sections {
    uintptr_t dso_base;
    uintptr_t dwarf_section;
    size_t dwarf_section_length;
    uintptr_t compact_unwind_section;
    size_t compact_unwind_section_length;
};
typedef int (*unw_find_dynamic_unwind_sections)(uintptr_t addr, struct unw_dynamic_unwind_sections *info);
typedef int (*unw_add_find_dynamic_unwind_sections)(unw_find_dynamic_unwind_sections find) JL_NOTSAFEPOINT;
extern int __unw_add_find_dynamic_unwind_sections(unw_find_dynamic_unwind_sections find) JL_NOTSAFEPOINT;

static int macho_find_unwind_sections(uintptr_t addr, struct unw_dynamic_unwind_sections *info) JL_NOTSAFEPOINT
{
    uintptr_t base;
    macho_image_t *img = macho_find(addr, &base);
    if (img == NULL)
        return 0;
    info->dso_base = base;
    info->dwarf_section = img->eh_frame;
    info->dwarf_section_length = img->eh_frame_size;
    info->compact_unwind_section = img->unwind_info;
    info->compact_unwind_section_length = img->unwind_info_size;
    return 1;
}

static void macho_register_unwinder(void) JL_NOTSAFEPOINT
{
    __unw_add_find_dynamic_unwind_sections(macho_find_unwind_sections);
    // C++ exceptions unwind with the copy in libSystem
    void *sys = dlopen("/usr/lib/system/libunwind.dylib", RTLD_NOLOAD | RTLD_LAZY);
    unw_add_find_dynamic_unwind_sections add = NULL;
    if (sys)
        add = (unw_add_find_dynamic_unwind_sections)dlsym(sys, "__unw_add_find_dynamic_unwind_sections");
    if (add && add != &__unw_add_find_dynamic_unwind_sections)
        add(macho_find_unwind_sections);
}

// The image that `handle`, the address of its Mach-O header, was returned for by jl_macho_dlopen
static macho_image_t *macho_from_handle(void *handle) JL_NOTSAFEPOINT
{
    uintptr_t base;
    macho_image_t *img = macho_find((uintptr_t)handle, &base);
    return img && base == (uintptr_t)handle ? img : NULL;
}

int jl_macho_is_handle(void *handle) JL_NOTSAFEPOINT
{
    return macho_from_handle(handle) != NULL;
}

// Only names the image: its symbols are looked up in the object file (see debuginfo.cpp)
JL_DLLEXPORT int jl_macho_dladdr(const void *addr, Dl_info *info) JL_NOTSAFEPOINT
{
    uintptr_t base;
    macho_image_t *img = macho_find((uintptr_t)addr, &base);
    if (img == NULL)
        return 0;
    info->dli_fbase = (void*)base;
    info->dli_fname = img->path;
    info->dli_saddr = NULL;
    info->dli_sname = NULL;
    return 1;
}

// Reads the symbol table in the mapping of the image, so `macho_lock` is held to keep
// jl_macho_dlclose from unmapping it.
static void *macho_export(macho_image_t *img, uintptr_t base, const char *symbol) JL_NOTSAFEPOINT
{
    for (uint32_t i = 0; i < img->nexports; i++) {
        const struct nlist_64 *nl = &img->exports[i];
        if ((nl->n_type & N_TYPE) != N_SECT || nl->n_un.n_strx >= img->strsize || nl->n_value >= img->size)
            continue;
        const char *name = img->strtab + nl->n_un.n_strx;
        if (name[0] == '_' && strcmp(name + 1, symbol) == 0)
            return (char*)base + nl->n_value;
    }
    return NULL;
}

// Search the exports of one or all package images mapped by this loader.
void *jl_macho_dlsym(void *handle, const char *symbol) JL_NOTSAFEPOINT
{
    void *addr = NULL;
    pthread_mutex_lock(&macho_lock);
    if (handle == RTLD_DEFAULT) {
        size_t n = jl_atomic_load_relaxed(&macho_nimages);
        macho_table_t *table = jl_atomic_load_relaxed(&macho_table);
        for (size_t i = 0; addr == NULL && i < n; i++) {
            macho_image_t *img = jl_atomic_load_relaxed(&table->images[i]);
            uintptr_t base = jl_atomic_load_relaxed(&img->base);
            if (base)
                addr = macho_export(img, base, symbol);
        }
    }
    else {
        macho_image_t *img = macho_from_handle(handle);
        if (img)
            addr = macho_export(img, (uintptr_t)handle, symbol);
    }
    pthread_mutex_unlock(&macho_lock);
    return addr;
}

// Retain a mapping of the same file, even through a different path. Called with macho_lock held.
static void *macho_find_loaded(const struct stat *st, size_t first, int flags) JL_NOTSAFEPOINT
{
    size_t n = jl_atomic_load_relaxed(&macho_nimages);
    macho_table_t *table = jl_atomic_load_relaxed(&macho_table);
    for (size_t i = first; i < n; i++) {
        macho_image_t *img = jl_atomic_load_relaxed(&table->images[i]);
        if ((img->refcount || img->nodelete) && img->dev == st->st_dev && img->ino == st->st_ino) {
            img->refcount++;
            img->nodelete |= flags & RTLD_NODELETE;
            return (void*)jl_atomic_load_relaxed(&img->base);
        }
    }
    return NULL;
}

// The last close unmaps the image unless opened with RTLD_NODELETE.
// Before unmapping, the caller must ensure no thread is still using the image.
int jl_macho_dlclose(void *handle) JL_NOTSAFEPOINT
{
    pthread_mutex_lock(&macho_lock);
    macho_image_t *img = macho_from_handle(handle);
    int ret = -1;
    if (img != NULL && img->refcount) {
        ret = 0;
        if (--img->refcount == 0 && !img->nodelete) {
            jl_atomic_store_release(&img->base, 0);
            // TODO: libunwind and debuginfo.cpp may still cache what they read from the image.
            ret = munmap(handle, img->size);
        }
    }
    pthread_mutex_unlock(&macho_lock);
    return ret;
}

// Whether `name` is `lib` or its debug build, as in "libjulia-debug.1.15.dylib"
static int macho_is_lib(const char *name, const char *lib) JL_NOTSAFEPOINT
{
    size_t n = strlen(lib);
    if (strncmp(name, lib, n) != 0)
        return 0;
    name += n;
    if (strncmp(name, "-debug", 6) == 0)
        name += 6;
    return name[0] == '.';
}

// The libraries `link_image_cmd` links package images with
static void *macho_lib_handle(const char *install_name) JL_NOTSAFEPOINT
{
    static void *libsystem = NULL;
    const char *name = strrchr(install_name, '/');
    name = name ? name + 1 : install_name;
    if (macho_is_lib(name, "libjulia-internal"))
        return jl_libjulia_internal_handle;
    if (macho_is_lib(name, "libjulia"))
        return jl_libjulia_handle;
    if (strcmp(install_name, "/usr/lib/libSystem.B.dylib") == 0) {
        if (libsystem == NULL)
            libsystem = dlopen(install_name, RTLD_NOLOAD | RTLD_LAZY);
        return libsystem;
    }
    return NULL;
}

// Bind and rebase the pointers of the image mapped at `base`.
static const char *macho_apply_fixups(char *base, size_t size, const struct dyld_chained_fixups_header *fh,
                                      size_t fhsize, void **libs, int nlibs, char *errbuf, size_t errlen) JL_NOTSAFEPOINT
{
    if (fhsize < sizeof(*fh) || fh->fixups_version != 0 || fh->symbols_format != 0 ||
        fh->starts_offset > fhsize - sizeof(struct dyld_chained_starts_in_image) ||
        fh->imports_offset > fhsize || fh->symbols_offset >= fhsize)
        return "unsupported chained fixups header";
    // the linker picks the smallest import that fits the largest addend, library ordinal
    // and symbol name offset of the image
    size_t import_size;
    switch (fh->imports_format) {
    case DYLD_CHAINED_IMPORT: import_size = sizeof(struct dyld_chained_import); break;
    case DYLD_CHAINED_IMPORT_ADDEND: import_size = sizeof(struct dyld_chained_import_addend); break;
    case DYLD_CHAINED_IMPORT_ADDEND64: import_size = sizeof(struct dyld_chained_import_addend64); break;
    default:
        if (fh->imports_count)
            return "unsupported chained import format";
        import_size = 1;
    }
    if (fh->imports_count > (fhsize - fh->imports_offset) / import_size)
        return "malformed chained imports";
    const char *symbols = (const char*)fh + fh->symbols_offset;
    size_t symbols_size = fhsize - fh->symbols_offset;
    const char *imports = (const char*)fh + fh->imports_offset;
    uint64_t *bound = (uint64_t*)malloc_s(((size_t)fh->imports_count + 1) * sizeof(uint64_t));
    const char *err = NULL;
    for (uint32_t i = 0; !err && i < fh->imports_count; i++) {
        uint64_t name_offset, addend = 0;
        int ordinal, weak_import;
        if (fh->imports_format == DYLD_CHAINED_IMPORT_ADDEND64) {
            struct dyld_chained_import_addend64 imp;
            memcpy(&imp, imports + i * import_size, sizeof(imp));
            ordinal = imp.lib_ordinal > 0xfff0 ? (int16_t)imp.lib_ordinal : (int)imp.lib_ordinal;
            weak_import = imp.weak_import;
            name_offset = imp.name_offset;
            addend = imp.addend;
        }
        else {
            // starts with a dyld_chained_import
            struct dyld_chained_import_addend imp = {0};
            memcpy(&imp, imports + i * import_size, import_size);
            ordinal = imp.lib_ordinal > 0xf0 ? (int8_t)imp.lib_ordinal : (int)imp.lib_ordinal;
            weak_import = imp.weak_import;
            name_offset = imp.name_offset;
            addend = (uint64_t)(int64_t)imp.addend;
        }
        const char *name = symbols + name_offset;
        if (name_offset >= symbols_size || memchr(name, 0, symbols_size - name_offset) == NULL) {
            err = "malformed import name";
            break;
        }
        if (name[0] == '_')
            name++;
        void *lib;
        if (ordinal >= 1 && ordinal <= nlibs)
            lib = libs[ordinal - 1];
        else if (ordinal == BIND_SPECIAL_DYLIB_FLAT_LOOKUP)
            lib = RTLD_DEFAULT;
        else {
            err = "unsupported import library ordinal";
            break;
        }
        void *addr = dlsym(lib, name);
        // Flat lookup includes exports of package images that dyld cannot see.
        if (addr == NULL && ordinal == BIND_SPECIAL_DYLIB_FLAT_LOOKUP)
            addr = jl_macho_dlsym(RTLD_DEFAULT, name);
        if (addr == NULL && !weak_import) {
            snprintf(errbuf, errlen, "symbol \"%s\" not found", name);
            err = errbuf;
        }
        bound[i] = (uint64_t)addr + addend;
    }
    const struct dyld_chained_starts_in_image *starts = (const struct dyld_chained_starts_in_image*)((const char*)fh + fh->starts_offset);
    for (uint32_t s = 0; !err && s < starts->seg_count; s++) {
        if ((const char*)&starts->seg_info_offset[s + 1] > (const char*)fh + fhsize) {
            err = "malformed chained fixups";
            break;
        }
        uint32_t off = starts->seg_info_offset[s];
        if (off == 0)
            continue;
        const struct dyld_chained_starts_in_segment *seg = (const struct dyld_chained_starts_in_segment*)((const char*)starts + off);
        if (off > fhsize - fh->starts_offset - sizeof(*seg) ||
            (const char*)&seg->page_start[seg->page_count] > (const char*)fh + fhsize) {
            err = "malformed chained fixups";
            break;
        }
        if (seg->pointer_format != DYLD_CHAINED_PTR_64) {
            err = "unsupported chained pointer format";
            break;
        }
        for (uint32_t p = 0; !err && p < seg->page_count; p++) {
            if (seg->page_start[p] == DYLD_CHAINED_PTR_START_NONE)
                continue;
            uint64_t offset = seg->segment_offset + (uint64_t)p * seg->page_size + seg->page_start[p];
            while (1) {
                if (offset > size - sizeof(uint64_t)) {
                    err = "chained fixup outside the image";
                    break;
                }
                uint64_t raw;
                memcpy(&raw, base + offset, sizeof(raw));
                uint64_t next = (raw >> 51) & 0xfff;
                uint64_t value;
                if (raw >> 63) { // dyld_chained_ptr_64_bind
                    uint32_t ordinal = raw & 0xffffff;
                    if (ordinal >= fh->imports_count) {
                        err = "chained fixup binds a missing import";
                        break;
                    }
                    value = bound[ordinal] + ((raw >> 24) & 0xff);
                }
                else { // dyld_chained_ptr_64_rebase; the image is linked at address 0
                    value = (uint64_t)base + (raw & 0xfffffffffULL) + (((raw >> 36) & 0xff) << 56);
                }
                memcpy(base + offset, &value, sizeof(value));
                if (next == 0)
                    break;
                offset += next * 4;
            }
        }
    }
    free(bound);
    return err;
}

// Return a retained handle to the package image at `path`, mapping it if needed.
// With RTLD_NOLOAD, return NULL without writing to `err` if the image isn't mapped.
// Otherwise, report load failures in `err` and return NULL.
void *jl_macho_dlopen(const char *path, int flags, char *err, size_t errlen) JL_NOTSAFEPOINT
{
    static int unwinder_registered = 0;
    char *cmds = NULL, *base = (char*)MAP_FAILED;
    const char *le, *strtab, *why;
    size_t size = 0, off = 0;
    size_t pagesz = jl_getpagesize();
    struct mach_header_64 mh;
    struct stat st;
    void *handle;
    size_t nchecked;
    const struct segment_command_64 **segs = NULL;
    const struct segment_command_64 *linkedit = NULL;
    const struct linkedit_data_command *fixups = NULL, *signature = NULL;
    const struct symtab_command *symtab = NULL;
    const struct dysymtab_command *dysymtab = NULL;
    const struct nlist_64 *syms;
    void **libs = NULL;
    int nsegs = 0, nlibs = 0;
    uintptr_t unwind_info = 0, eh_frame = 0;
    size_t unwind_info_size = 0, eh_frame_size = 0;
    macho_image_t *img;
#define FAIL(msg) do { why = (msg); goto fail; } while (0)
#define FAIL_ERRNO(msg) do { snprintf(err, errlen, "%s: %s", (msg), strerror(errno)); why = NULL; goto fail; } while (0)
    int fd = -1;
    if (flags & RTLD_NOLOAD) {
        if (!jl_atomic_load_relaxed(&macho_nimages) || stat(path, &st) != 0)
            return NULL;
    }
    else {
        fd = open(path, O_RDONLY | O_CLOEXEC);
        if (fd == -1)
            FAIL_ERRNO("open");
        if (fstat(fd, &st) != 0)
            FAIL_ERRNO("identifying package image");
    }
    pthread_mutex_lock(&macho_lock);
    handle = macho_find_loaded(&st, 0, flags);
    nchecked = jl_atomic_load_relaxed(&macho_nimages);
    pthread_mutex_unlock(&macho_lock);
    if (handle || (flags & RTLD_NOLOAD))
        goto done;
    if (pread(fd, &mh, sizeof(mh), 0) != sizeof(mh) || mh.magic != MH_MAGIC_64 ||
        mh.cputype != JL_MACHO_CPUTYPE || mh.filetype != MH_DYLIB || mh.sizeofcmds > (1 << 20))
        FAIL("not a 64-bit Mach-O dylib for this architecture");
    cmds = (char*)malloc_s(mh.sizeofcmds);
    if (pread(fd, cmds, mh.sizeofcmds, sizeof(mh)) != (ssize_t)mh.sizeofcmds)
        FAIL("truncated load commands");
    segs = (const struct segment_command_64**)malloc_s(mh.ncmds * sizeof(*segs));
    libs = (void**)malloc_s(mh.ncmds * sizeof(*libs));

    for (uint32_t i = 0; i < mh.ncmds; i++) {
        const struct load_command *lc = (const struct load_command*)(cmds + off);
        if (off + sizeof(*lc) > mh.sizeofcmds || lc->cmdsize < sizeof(*lc) || lc->cmdsize > mh.sizeofcmds - off)
            FAIL("malformed load command");
        off += lc->cmdsize;
        switch (lc->cmd) {
        case LC_SEGMENT_64: {
            const struct segment_command_64 *seg = (const struct segment_command_64*)lc;
            if (lc->cmdsize < sizeof(*seg) || seg->nsects > (lc->cmdsize - sizeof(*seg)) / sizeof(struct section_64) ||
                seg->filesize > seg->vmsize)
                FAIL("malformed segment");
            if ((seg->vmaddr | seg->fileoff) % pagesz != 0 || seg->vmaddr != size)
                FAIL("segments are not page aligned and contiguous from address 0");
            int is_linkedit = strncmp(seg->segname, "__LINKEDIT", 16) == 0;
            if (is_linkedit)
                linkedit = seg;
            else if (seg->filesize % pagesz != 0 || seg->vmsize % pagesz != 0)
                FAIL("segment size is not page aligned");
            const struct section_64 *sects = (const struct section_64*)(seg + 1);
            for (uint32_t j = 0; j < seg->nsects; j++) {
                switch (sects[j].flags & SECTION_TYPE) {
                case S_MOD_INIT_FUNC_POINTERS: case S_MOD_TERM_FUNC_POINTERS: case S_INIT_FUNC_OFFSETS:
                    FAIL("has initializers or terminators");
                case S_THREAD_LOCAL_REGULAR: case S_THREAD_LOCAL_ZEROFILL: case S_THREAD_LOCAL_VARIABLES:
                case S_THREAD_LOCAL_VARIABLE_POINTERS: case S_THREAD_LOCAL_INIT_FUNCTION_POINTERS:
                    FAIL("has thread-local variables");
                }
                if (strncmp(sects[j].segname, "__TEXT", 16) != 0 || sects[j].addr < seg->vmaddr ||
                    sects[j].size > seg->vmsize || sects[j].addr - seg->vmaddr > seg->vmsize - sects[j].size)
                    continue;
                if (strncmp(sects[j].sectname, "__unwind_info", 16) == 0) {
                    unwind_info = sects[j].addr;
                    unwind_info_size = sects[j].size;
                }
                else if (strncmp(sects[j].sectname, "__eh_frame", 16) == 0) {
                    eh_frame = sects[j].addr;
                    eh_frame_size = sects[j].size;
                }
            }
            segs[nsegs++] = seg;
            size += LLT_ALIGN(seg->vmsize, pagesz);
            break;
        }
        case LC_LOAD_DYLIB: {
            const struct dylib_command *dl = (const struct dylib_command*)lc;
            if (lc->cmdsize < sizeof(*dl) || dl->dylib.name.offset >= lc->cmdsize ||
                memchr((const char*)dl + dl->dylib.name.offset, 0, lc->cmdsize - dl->dylib.name.offset) == NULL)
                FAIL("malformed dylib load command");
            const char *name = (const char*)dl + dl->dylib.name.offset;
            libs[nlibs] = macho_lib_handle(name);
            if (libs[nlibs] == NULL) {
                snprintf(err, errlen, "links \"%s\", which is not a library package images are linked with", name);
                why = NULL;
                goto fail;
            }
            nlibs++;
            break;
        }
        case LC_LOAD_WEAK_DYLIB: case LC_REEXPORT_DYLIB: case LC_LOAD_UPWARD_DYLIB:
            // these count as libraries that imports name by ordinal
            FAIL("links a library in a way package images are not linked");
        case LC_DYLD_CHAINED_FIXUPS:
            fixups = (const struct linkedit_data_command*)lc;
            break;
        case LC_CODE_SIGNATURE:
            signature = (const struct linkedit_data_command*)lc;
            break;
        case LC_SYMTAB:
            symtab = (const struct symtab_command*)lc;
            break;
        case LC_DYSYMTAB:
            dysymtab = (const struct dysymtab_command*)lc;
            break;
        }
    }
    if (nsegs == 0 || linkedit == NULL || linkedit != segs[nsegs - 1] || segs[0]->fileoff != 0 || size == 0)
        FAIL("does not start at file offset 0 and end with __LINKEDIT");
    if (fixups == NULL)
        FAIL("has no chained fixups");
    if (symtab == NULL || dysymtab == NULL)
        FAIL("has no symbol table");
#define IN_LINKEDIT(o, n) ((uint64_t)(o) >= linkedit->fileoff && (uint64_t)(n) <= linkedit->filesize && \
                           (uint64_t)(o) - linkedit->fileoff <= linkedit->filesize - (uint64_t)(n))
    if (!IN_LINKEDIT(fixups->dataoff, fixups->datasize) ||
        !IN_LINKEDIT(symtab->symoff, (uint64_t)symtab->nsyms * sizeof(struct nlist_64)) ||
        !IN_LINKEDIT(symtab->stroff, symtab->strsize) || symtab->strsize == 0 ||
        (uint64_t)dysymtab->iextdefsym + dysymtab->nextdefsym > symtab->nsyms)
        FAIL("malformed __LINKEDIT");

    if (signature) {
        // attach the code signature, without which the kernel refuses to run the pages
        fsignatures_t sig = {0, (void*)(uintptr_t)signature->dataoff, signature->datasize};
        if (fcntl(fd, F_ADDFILESIGS_RETURN, &sig) == -1)
            FAIL_ERRNO("attaching the code signature");
    }
#ifdef _CPU_AARCH64_
    else {
        FAIL("has no code signature");
    }
#endif

    base = (char*)mmap(NULL, size, PROT_NONE, MAP_PRIVATE | MAP_ANON, -1, 0);
    if (base == (char*)MAP_FAILED)
        FAIL_ERRNO("reserving address space");
    for (int i = 0; i < nsegs; i++) {
        const struct segment_command_64 *seg = segs[i];
        int prot = seg->initprot & (PROT_READ | PROT_WRITE | PROT_EXEC);
        if (seg->filesize &&
            mmap(base + seg->vmaddr, seg->filesize, prot, MAP_PRIVATE | MAP_FIXED, fd, seg->fileoff) == MAP_FAILED)
            FAIL_ERRNO("mapping a segment");
        size_t filepages = LLT_ALIGN(seg->filesize, pagesz);
        if (seg->vmsize > filepages && mprotect(base + seg->vmaddr + filepages, seg->vmsize - filepages, prot) == -1)
            FAIL_ERRNO("mapping a segment");
    }
    le = base + linkedit->vmaddr - linkedit->fileoff;
    why = macho_apply_fixups(base, linkedit->vmaddr, (const struct dyld_chained_fixups_header*)(le + fixups->dataoff),
                             fixups->datasize, libs, nlibs, err, errlen);
    if (why)
        goto fail;
    for (int i = 0; i < nsegs; i++) {
        if (segs[i]->flags & SG_READ_ONLY)
            mprotect(base + segs[i]->vmaddr, segs[i]->vmsize, PROT_READ);
    }

    syms = (const struct nlist_64*)(le + symtab->symoff);
    strtab = le + symtab->stroff;
    if (strtab[symtab->strsize - 1] != 0)
        FAIL("malformed string table");

    pthread_mutex_lock(&macho_lock);
    // Another thread may have mapped the same file while we applied fixups.
    handle = macho_find_loaded(&st, nchecked, flags);
    if (handle) {
        pthread_mutex_unlock(&macho_lock);
        munmap(base, size);
        goto done;
    }
    img = macho_new_entry();
    img->size = size;
    img->path = strdup(path);
    img->refcount = 1;
    img->nodelete = flags & RTLD_NODELETE;
    img->dev = st.st_dev;
    img->ino = st.st_ino;
    img->unwind_info = unwind_info_size ? (uintptr_t)base + unwind_info : 0;
    img->unwind_info_size = unwind_info_size;
    img->eh_frame = eh_frame_size ? (uintptr_t)base + eh_frame : 0;
    img->eh_frame_size = eh_frame_size;
    img->exports = syms + dysymtab->iextdefsym;
    img->nexports = dysymtab->nextdefsym;
    img->strtab = strtab;
    img->strsize = symtab->strsize;
    jl_atomic_store_release(&img->base, (uintptr_t)base);
    if (!unwinder_registered) {
        unwinder_registered = 1;
        macho_register_unwinder();
    }
    pthread_mutex_unlock(&macho_lock);
    handle = base;
    goto done;

fail:
    handle = NULL;
    if (why && why != err)
        snprintf(err, errlen, "%s", why);
    if (base != (char*)MAP_FAILED)
        munmap(base, size);
done:
    if (fd != -1)
        close(fd);
    free(cmds);
    free(segs);
    free(libs);
    return handle;
#undef FAIL
#undef FAIL_ERRNO
#undef IN_LINKEDIT
}

#ifdef __cplusplus
}
#endif
