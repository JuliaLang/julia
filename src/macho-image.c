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
    const char *path;
    uintptr_t unwind_info, eh_frame;
    size_t unwind_info_size, eh_frame_size;
    const struct nlist_64 *syms;
    uint32_t nsyms;
    const char *strtab;
    uint32_t strsize;
} macho_image_t;

// Read from signal handlers and by the unwinder of a suspended thread, so neither the
// images nor the tables listing them are ever moved or freed: a full table is copied
// into one twice its size, and the old one is left in place for readers still in it.
typedef struct {
    size_t capacity;
    _Atomic(macho_image_t*) images[];
} macho_table_t;
static _Atomic(macho_table_t*) macho_table;
static _Atomic(size_t) macho_nimages;
static pthread_mutex_t macho_lock = PTHREAD_MUTEX_INITIALIZER;

static macho_image_t *macho_find(uintptr_t addr) JL_NOTSAFEPOINT
{
    size_t n = jl_atomic_load_acquire(&macho_nimages);
    macho_table_t *table = jl_atomic_load_acquire(&macho_table);
    for (size_t i = 0; i < n; i++) {
        macho_image_t *img = jl_atomic_load_relaxed(&table->images[i]);
        uintptr_t base = jl_atomic_load_relaxed(&img->base);
        if (base && addr - base < img->size)
            return img;
    }
    return NULL;
}

static void macho_add(macho_image_t *img) JL_NOTSAFEPOINT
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
    jl_atomic_store_relaxed(&table->images[n], img);
    jl_atomic_store_release(&macho_nimages, n + 1);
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
    macho_image_t *img = macho_find(addr);
    if (img == NULL)
        return 0;
    info->dso_base = jl_atomic_load_relaxed(&img->base);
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

#ifdef JL_USE_FRAMEHOP
// framehop learns of other images from dyld's add-image callbacks
int fh_register_macho_image(const void *header, uint64_t slide) JL_NOTSAFEPOINT;
void fh_deregister_macho_image(const void *header, uint64_t slide) JL_NOTSAFEPOINT;
#endif

JL_DLLEXPORT int jl_macho_image_for_addr(uintptr_t addr, uint64_t *base, const char **path,
                                         void **saddr, const char **sname) JL_NOTSAFEPOINT
{
    macho_image_t *img = macho_find(addr);
    if (img == NULL)
        return 0;
    uintptr_t ibase = jl_atomic_load_relaxed(&img->base);
    if (base)
        *base = ibase;
    if (path)
        *path = img->path;
    if (saddr || sname) {
        uintptr_t best = 0;
        const char *name = NULL;
        for (uint32_t i = 0; i < img->nsyms; i++) {
            const struct nlist_64 *nl = &img->syms[i];
            if ((nl->n_type & N_STAB) || (nl->n_type & N_TYPE) != N_SECT || nl->n_un.n_strx >= img->strsize)
                continue;
            uintptr_t a = ibase + nl->n_value;
            if (a <= addr && a >= best) {
                best = a;
                name = img->strtab + nl->n_un.n_strx;
            }
        }
        if (name && name[0] == '_')
            name++;
        if (saddr)
            *saddr = (void*)best;
        if (sname)
            *sname = name;
    }
    return 1;
}

void jl_macho_unmap_image(uint64_t base) JL_NOTSAFEPOINT
{
    macho_image_t *img = macho_find((uintptr_t)base);
    if (img == NULL)
        return;
#ifdef JL_USE_FRAMEHOP
    fh_deregister_macho_image((void*)(uintptr_t)base, base);
#endif
    jl_atomic_store_release(&img->base, 0);
    munmap((void*)(uintptr_t)base, img->size);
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
                                      size_t fhsize, void **libs, int nlibs) JL_NOTSAFEPOINT
{
    if (fhsize < sizeof(*fh) || fh->fixups_version != 0 || fh->symbols_format != 0 ||
        (fh->imports_count && fh->imports_format != DYLD_CHAINED_IMPORT) ||
        fh->starts_offset > fhsize - sizeof(struct dyld_chained_starts_in_image) ||
        fh->imports_offset > fhsize || fh->symbols_offset >= fhsize ||
        fh->imports_count > (fhsize - fh->imports_offset) / sizeof(struct dyld_chained_import))
        return "unsupported chained fixups header";
    const char *symbols = (const char*)fh + fh->symbols_offset;
    size_t symbols_size = fhsize - fh->symbols_offset;
    const struct dyld_chained_import *imports = (const struct dyld_chained_import*)((const char*)fh + fh->imports_offset);
    void **bound = (void**)malloc_s((fh->imports_count + 1) * sizeof(void*));
    const char *err = NULL;
    for (uint32_t i = 0; !err && i < fh->imports_count; i++) {
        const char *name = symbols + imports[i].name_offset;
        if (imports[i].name_offset >= symbols_size || memchr(name, 0, symbols_size - imports[i].name_offset) == NULL) {
            err = "malformed import name";
            break;
        }
        if (name[0] == '_')
            name++;
        void *lib;
        int ordinal = (int8_t)imports[i].lib_ordinal;
        if (ordinal >= 1 && ordinal <= nlibs)
            lib = libs[ordinal - 1];
        else if (ordinal == BIND_SPECIAL_DYLIB_FLAT_LOOKUP)
            lib = RTLD_DEFAULT;
        else if (ordinal == BIND_SPECIAL_DYLIB_MAIN_EXECUTABLE)
            lib = RTLD_MAIN_ONLY;
        else {
            err = "unsupported import library ordinal";
            break;
        }
        bound[i] = dlsym(lib, name);
        if (bound[i] == NULL && !imports[i].weak_import)
            err = "undefined import";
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
        if (seg->pointer_format != DYLD_CHAINED_PTR_64 && seg->pointer_format != DYLD_CHAINED_PTR_64_OFFSET) {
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
                    value = (uint64_t)bound[ordinal] + ((raw >> 24) & 0xff);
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

// Package images are linked (see `link_image_cmd`) to always be loadable here: on failure
// `err` says which property of the file this loader does not handle.
int jl_macho_map_image(const char *path, jl_macho_image_info_t *info, char *err, size_t errlen) JL_NOTSAFEPOINT
{
    static int unwinder_registered = 0;
    char *cmds = NULL, *base = (char*)MAP_FAILED;
    const char *le, *strtab, *why;
    size_t size = 0, off = 0;
    size_t pagesz = jl_getpagesize();
    struct mach_header_64 mh;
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
    int fd = open(path, O_RDONLY | O_CLOEXEC);
    if (fd == -1) {
        snprintf(err, errlen, "open: %s", strerror(errno));
        return 0;
    }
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
                case S_LAZY_SYMBOL_POINTERS: case S_LAZY_DYLIB_SYMBOL_POINTERS:
                    FAIL("has lazy symbol pointers");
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
        case LC_LOAD_DYLIB:
        case LC_LOAD_WEAK_DYLIB: {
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
        case LC_DYLD_INFO: case LC_DYLD_INFO_ONLY:
            FAIL("has opcode-based dyld info instead of chained fixups");
        case LC_REEXPORT_DYLIB: case LC_LOAD_UPWARD_DYLIB: case LC_ROUTINES_64: case LC_ENCRYPTION_INFO_64:
            FAIL("has an unsupported load command");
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
        if ((prot & PROT_WRITE) && (prot & PROT_EXEC))
            FAIL("has a writable and executable segment");
        if (seg->filesize &&
            mmap(base + seg->vmaddr, seg->filesize, prot, MAP_PRIVATE | MAP_FIXED, fd, seg->fileoff) == MAP_FAILED)
            FAIL_ERRNO("mapping a segment");
        size_t filepages = LLT_ALIGN(seg->filesize, pagesz);
        if (seg->vmsize > filepages && mprotect(base + seg->vmaddr + filepages, seg->vmsize - filepages, prot) == -1)
            FAIL_ERRNO("mapping a segment");
    }
    le = base + linkedit->vmaddr - linkedit->fileoff;
    why = macho_apply_fixups(base, linkedit->vmaddr, (const struct dyld_chained_fixups_header*)(le + fixups->dataoff),
                             fixups->datasize, libs, nlibs);
    if (why)
        goto fail;
    for (int i = 0; i < nsegs; i++) {
        if (segs[i]->flags & SG_READ_ONLY)
            mprotect(base + segs[i]->vmaddr, segs[i]->vmsize, PROT_READ);
    }

    memset(info, 0, sizeof(*info));
    info->base = (uint64_t)(uintptr_t)base;
    syms = (const struct nlist_64*)(le + symtab->symoff);
    strtab = le + symtab->stroff;
    if (strtab[symtab->strsize - 1] != 0)
        FAIL("malformed string table");
    for (uint32_t i = dysymtab->iextdefsym; i < dysymtab->iextdefsym + dysymtab->nextdefsym; i++) {
        if (syms[i].n_un.n_strx >= symtab->strsize || syms[i].n_value >= linkedit->vmaddr)
            continue;
        const char *name = strtab + syms[i].n_un.n_strx;
        void *addr = base + syms[i].n_value;
        if (strcmp(name, "_jl_image_pointers") == 0)
            info->pointers = addr;
        else if (strcmp(name, "_jl_system_image_checksum") == 0)
            info->checksum = (const uint32_t*)addr;
        else if (strcmp(name, "_jl_image_unpack") == 0)
            info->unpack = *(void**)addr;
        else if (strcmp(name, "_jl_image_coverage") == 0)
            info->coverage = addr;
    }
    if (info->pointers == NULL || info->checksum == NULL || info->unpack == NULL)
        FAIL("is not a package image");

    img = (macho_image_t*)malloc_s(sizeof(macho_image_t));
    img->size = size;
    img->path = strdup(path);
    img->unwind_info = unwind_info_size ? (uintptr_t)base + unwind_info : 0;
    img->unwind_info_size = unwind_info_size;
    img->eh_frame = eh_frame_size ? (uintptr_t)base + eh_frame : 0;
    img->eh_frame_size = eh_frame_size;
    img->syms = syms;
    img->nsyms = symtab->nsyms;
    img->strtab = strtab;
    img->strsize = symtab->strsize;
    jl_atomic_store_relaxed(&img->base, (uintptr_t)base);
#ifdef JL_USE_FRAMEHOP
    // the image is linked at address 0, so its slide is its base
    if (fh_register_macho_image(base, (uint64_t)(uintptr_t)base) != 0) {
        free((void*)img->path);
        free(img);
        FAIL("framehop does not accept it");
    }
#endif
    pthread_mutex_lock(&macho_lock);
    macho_add(img);
    if (!unwinder_registered) {
        unwinder_registered = 1;
        macho_register_unwinder();
    }
    pthread_mutex_unlock(&macho_lock);
    close(fd);
    free(cmds);
    free(segs);
    free(libs);
    return 1;

fail:
    if (why)
        snprintf(err, errlen, "%s", why);
    if (base != (char*)MAP_FAILED)
        munmap(base, size);
    close(fd);
    free(cmds);
    free(segs);
    free(libs);
    return 0;
#undef FAIL
#undef FAIL_ERRNO
#undef IN_LINKEDIT
}

#ifdef __cplusplus
}
#endif
