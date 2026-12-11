// This file is a part of Julia. License is MIT: https://julialang.org/license

// Loads the DLL of a package image without the Windows loader.
//
// `LoadLibrary` maps a DLL as an image section (`SEC_IMAGE`). Creating one makes a code
// integrity policy such as Smart App Control ask for a verdict on every image it has not
// seen before. For a package image, an unsigned DLL that was just compiled on this
// machine, that took about half a second per image where it was measured, up to ten
// seconds for some, and for some the answer was a refusal to load. `LoadLibrary` also
// enters the DLL in the loader's module list, takes the loader lock and calls the DLL's
// entry point, here the MinGW CRT of the image, on every thread start and exit. A package
// image needs none of that: its sections in memory, its base relocations applied, its
// imports bound and its unwind tables findable.
//
// The image is laid out here instead. Its code is mapped from the file, as a view of an
// ordinary file mapping, where the file allows it: `link_image_cmd` aligns the sections
// in the file to the page size for that. Those pages are backed by the file and shared
// between processes, as the pages of an image section are. The sections that are written
// to while loading or afterwards are read into private memory, and the sections that are
// only read from the file, the debug information and the base relocations, are not
// loaded.
//
// The price of not having an image section: tools that list the modules of a process do
// not see package images, and an endpoint security product may treat executable memory
// outside of any module as suspicious. `JULIA_PKGIMAGE_DLOPEN=1` loads package images
// with `LoadLibrary` instead.
//
// Not done: the entry point and TLS callbacks of the image are not run. The MinGW CRT
// that package images are linked with has nothing to set up for the code Julia
// generates, which has no initializers and no implicit thread-local variables.

#include <stdio.h>
#include <string.h>

#include "julia.h" // includes <windows.h>, after <winsock2.h>
#include "julia_internal.h"
#include "julia_assert.h"
#include "mapped-images.h"

#ifdef __cplusplus
extern "C" {
#endif

typedef struct {
    jl_mapped_image_t hdr;
    PRUNTIME_FUNCTION pdata; // registered with RtlAddFunctionTable, or NULL
    const DWORD *names, *funcs; // the export table
    const WORD *ordinals;
    DWORD nnames, export_rva, export_size;
} pe_image_t;

// guards the lookup of the placeholder functions
static SRWLOCK pe_lock = SRWLOCK_INIT;

// The image that `handle`, its load address, was returned for by jl_pe_dlopen
static pe_image_t *pe_from_handle(void *handle) JL_NOTSAFEPOINT
{
    pe_image_t *img = (pe_image_t*)jl_mapped_image_find((uintptr_t)handle);
    return img && jl_atomic_load_relaxed(&img->hdr.base) == (uintptr_t)handle ? img : NULL;
}

int jl_pe_is_handle(void *handle) JL_NOTSAFEPOINT
{
    return pe_from_handle(handle) != NULL;
}

// Symbols are found in the file by debuginfo.cpp, as for DLLs loaded with `LoadLibrary`
JL_DLLEXPORT int jl_pe_dladdr(const void *addr, void **fbase, const char **fname) JL_NOTSAFEPOINT
{
    pe_image_t *img = (pe_image_t*)jl_mapped_image_find((uintptr_t)addr);
    if (img == NULL)
        return 0;
    *fbase = (void*)jl_atomic_load_relaxed(&img->hdr.base);
    *fname = img->hdr.path;
    return 1;
}

void *jl_pe_dlsym(void *handle, const char *symbol) JL_NOTSAFEPOINT
{
    pe_image_t *img = pe_from_handle(handle);
    if (img == NULL)
        return NULL;
    for (DWORD i = 0; i < img->nnames; i++) {
        if (strcmp((const char*)handle + img->names[i], symbol) != 0)
            continue;
        DWORD rva = img->funcs[img->ordinals[i]];
        if (rva - img->export_rva < img->export_size) // forwarded to another DLL
            return NULL;
        return (char*)handle + rva;
    }
    return NULL;
}

// Releases the address range of an image, which is made of file views and private
// allocations that together cover all of it.
static void pe_release(char *base, size_t size) JL_NOTSAFEPOINT
{
    char *p = base, *end = base + size;
    while (p < end) {
        MEMORY_BASIC_INFORMATION mbi;
        if (!VirtualQuery(p, &mbi, sizeof(mbi)))
            break;
        p = (char*)mbi.BaseAddress + mbi.RegionSize;
        if (mbi.State == MEM_FREE)
            continue;
        void *alloc = mbi.AllocationBase;
        DWORD type = mbi.Type;
        // step over the whole allocation before it is released
        while (p < end && VirtualQuery(p, &mbi, sizeof(mbi)) && mbi.State != MEM_FREE && mbi.AllocationBase == alloc)
            p = (char*)mbi.BaseAddress + mbi.RegionSize;
        if (type == MEM_MAPPED)
            UnmapViewOfFile(alloc);
        else
            VirtualFree(alloc, 0, MEM_RELEASE);
    }
}

int jl_pe_dlclose(void *handle) JL_NOTSAFEPOINT
{
    pe_image_t *img = pe_from_handle(handle);
    if (img == NULL)
        return -1;
    jl_atomic_store_release(&img->hdr.base, 0);
    if (img->pdata)
        RtlDeleteFunctionTable(img->pdata);
    pe_release((char*)handle, img->hdr.size);
    return 0;
}

#ifdef _CPU_X86_64_

// Since Windows 10 version 1803, a reserved address range can be split into placeholders
// that are replaced one by one with views of a file or with private memory, at the
// granularity of a page. Without these functions, the whole image is private memory.
#ifndef MEM_RESERVE_PLACEHOLDER
#define MEM_RESERVE_PLACEHOLDER 0x00040000
#endif
#ifndef MEM_REPLACE_PLACEHOLDER
#define MEM_REPLACE_PLACEHOLDER 0x00004000
#endif
#ifndef MEM_PRESERVE_PLACEHOLDER
#define MEM_PRESERVE_PLACEHOLDER 0x00000002
#endif
typedef PVOID (WINAPI *pe_VirtualAlloc2_t)(HANDLE, PVOID, SIZE_T, ULONG, ULONG, void*, ULONG) JL_NOTSAFEPOINT;
typedef PVOID (WINAPI *pe_MapViewOfFile3_t)(HANDLE, HANDLE, PVOID, ULONG64, SIZE_T, ULONG, ULONG, void*, ULONG) JL_NOTSAFEPOINT;
static pe_VirtualAlloc2_t pe_VirtualAlloc2;
static pe_MapViewOfFile3_t pe_MapViewOfFile3;

static int pe_have_placeholders(void) JL_NOTSAFEPOINT
{
    static int have = -1;
    AcquireSRWLockExclusive(&pe_lock);
    if (have == -1) {
        HMODULE kernelbase = GetModuleHandleW(L"kernelbase.dll");
        if (kernelbase) {
            pe_VirtualAlloc2 = (pe_VirtualAlloc2_t)(void(*)(void))GetProcAddress(kernelbase, "VirtualAlloc2");
            pe_MapViewOfFile3 = (pe_MapViewOfFile3_t)(void(*)(void))GetProcAddress(kernelbase, "MapViewOfFile3");
        }
        have = pe_VirtualAlloc2 != NULL && pe_MapViewOfFile3 != NULL;
    }
    ReleaseSRWLockExclusive(&pe_lock);
    return have;
}

// What becomes of a section
enum {
    PE_SKIPPED, // not loaded
    PE_PRIVATE, // read into private memory
    PE_SHARED,  // mapped from the file
};

typedef struct {
    char *base;
    size_t pagesz;
    const IMAGE_NT_HEADERS64 *nt;
    const IMAGE_SECTION_HEADER *sects;
    int nsects;
    uint8_t *kind;
} pe_layout_t;

static size_t pe_section_vsize(const IMAGE_SECTION_HEADER *sect) JL_NOTSAFEPOINT
{
    return sect->Misc.VirtualSize ? sect->Misc.VirtualSize : sect->SizeOfRawData;
}

// The section that holds the `n` bytes at `rva`, in the pages it covers, or -1
static int pe_section_at(const pe_layout_t *L, uint64_t rva, uint64_t n) JL_NOTSAFEPOINT
{
    for (int i = 0; i < L->nsects; i++) {
        uint64_t va = L->sects[i].VirtualAddress;
        uint64_t extent = LLT_ALIGN((uint64_t)pe_section_vsize(&L->sects[i]), L->pagesz);
        if (rva >= va && rva - va < extent)
            return n <= extent - (rva - va) ? i : -1;
    }
    return -1;
}

// The `n` bytes at `rva`, or NULL if they are not all in one section that is loaded
static char *pe_ptr(const pe_layout_t *L, uint64_t rva, uint64_t n) JL_NOTSAFEPOINT
{
    int i = pe_section_at(L, rva, n);
    return i != -1 && L->kind[i] != PE_SKIPPED ? L->base + rva : NULL;
}

// The NUL-terminated string at `rva`, or NULL
static const char *pe_string(const pe_layout_t *L, uint64_t rva) JL_NOTSAFEPOINT
{
    int i = pe_section_at(L, rva, 1);
    if (i == -1 || L->kind[i] == PE_SKIPPED)
        return NULL;
    uint64_t end = L->sects[i].VirtualAddress + LLT_ALIGN((uint64_t)pe_section_vsize(&L->sects[i]), L->pagesz);
    return memchr(L->base + rva, 0, end - rva) ? L->base + rva : NULL;
}

// The data directory `i`, or NULL if the image has none
static const IMAGE_DATA_DIRECTORY *pe_directory(const IMAGE_NT_HEADERS64 *nt, DWORD i) JL_NOTSAFEPOINT
{
    if (i >= nt->OptionalHeader.NumberOfRvaAndSizes || i >= IMAGE_NUMBEROF_DIRECTORY_ENTRIES)
        return NULL;
    const IMAGE_DATA_DIRECTORY *dir = &nt->OptionalHeader.DataDirectory[i];
    return dir->VirtualAddress != 0 && dir->Size != 0 ? dir : NULL;
}

// The page protection for a section with these characteristics, or 0 if it is
// writable and executable
static DWORD pe_section_protection(DWORD characteristics) JL_NOTSAFEPOINT
{
    int r = (characteristics & IMAGE_SCN_MEM_READ) != 0;
    int w = (characteristics & IMAGE_SCN_MEM_WRITE) != 0;
    int x = (characteristics & IMAGE_SCN_MEM_EXECUTE) != 0;
    if (w && x)
        return 0;
    if (x)
        return r ? PAGE_EXECUTE_READ : PAGE_EXECUTE;
    if (w)
        return PAGE_READWRITE;
    return r ? PAGE_READONLY : PAGE_NOACCESS;
}

// Reads `n` bytes at `offset` of `file` into `dest`
static int pe_read(HANDLE file, uint64_t offset, void *dest, size_t n) JL_NOTSAFEPOINT
{
    while (n > 0) {
        OVERLAPPED ov;
        memset(&ov, 0, sizeof(ov));
        ov.Offset = (DWORD)offset;
        ov.OffsetHigh = (DWORD)(offset >> 32);
        DWORD chunk = n > (1u << 30) ? (1u << 30) : (DWORD)n, got = 0;
        if (!ReadFile(file, dest, chunk, &got, &ov) || got == 0)
            return 0;
        dest = (char*)dest + got;
        offset += got;
        n -= got;
    }
    return 1;
}

// Whether `name` is `lib` or its debug build, as in "libjulia-internal-debug.dll"
static int pe_is_lib(const char *name, const char *lib) JL_NOTSAFEPOINT
{
    size_t n = strlen(lib);
    if (_strnicmp(name, lib, n) != 0)
        return 0;
    name += n;
    if (_strnicmp(name, "-debug", 6) == 0)
        name += 6;
    return _stricmp(name, ".dll") == 0;
}

// The module that an import of the image names. Julia's own libraries are bound to the
// copies this runtime uses; other DLLs, such as the C runtime and the system libraries,
// are found the way the loader would find them for the image, in the directory of the
// executable (where Julia's DLLs are) or the system directory.
static HMODULE pe_lib_handle(const char *name) JL_NOTSAFEPOINT
{
    if (pe_is_lib(name, "libjulia-internal"))
        return (HMODULE)jl_libjulia_internal_handle;
    if (pe_is_lib(name, "libjulia"))
        return (HMODULE)jl_libjulia_handle;
    HMODULE h = GetModuleHandleA(name);
    if (h == NULL)
        h = LoadLibraryExA(name, NULL, LOAD_LIBRARY_SEARCH_APPLICATION_DIR | LOAD_LIBRARY_SEARCH_SYSTEM32);
    return h;
}

// Walks the base relocations in the `size` bytes at `reloc`. Without `apply`, a section
// that has one is taken out of the sections to map from the file, which cannot be
// written to; with it, `delta` is added to each relocated pointer.
static const char *pe_relocate(const pe_layout_t *L, const char *reloc, size_t size, int64_t delta, int apply) JL_NOTSAFEPOINT
{
    const char *end = reloc + size;
    while ((size_t)(end - reloc) >= sizeof(IMAGE_BASE_RELOCATION)) {
        IMAGE_BASE_RELOCATION block;
        memcpy(&block, reloc, sizeof(block));
        if (block.SizeOfBlock < sizeof(block) || block.SizeOfBlock > (size_t)(end - reloc))
            return "malformed base relocations";
        size_t n = (block.SizeOfBlock - sizeof(block)) / sizeof(WORD);
        for (size_t i = 0; i < n; i++) {
            WORD entry;
            memcpy(&entry, reloc + sizeof(block) + i * sizeof(WORD), sizeof(entry));
            int type = entry >> 12;
            uint64_t rva = (uint64_t)block.VirtualAddress + (entry & 0xfff);
            if (type == IMAGE_REL_BASED_ABSOLUTE)
                continue;
            if (type != IMAGE_REL_BASED_DIR64)
                return "has a base relocation of an unsupported type";
            int s = pe_section_at(L, rva, sizeof(uint64_t));
            if (s == -1 || L->kind[s] == PE_SKIPPED)
                return "base relocation outside the image";
            if (!apply) {
                L->kind[s] = PE_PRIVATE;
                continue;
            }
            uint64_t value;
            memcpy(&value, L->base + rva, sizeof(value));
            value += delta;
            memcpy(L->base + rva, &value, sizeof(value));
        }
        reloc += block.SizeOfBlock;
    }
    return NULL;
}

static const char *pe_bind_imports(const pe_layout_t *L, char *err, size_t errlen) JL_NOTSAFEPOINT
{
    const IMAGE_DATA_DIRECTORY *dir = pe_directory(L->nt, IMAGE_DIRECTORY_ENTRY_IMPORT);
    if (dir == NULL)
        return NULL;
    const IMAGE_IMPORT_DESCRIPTOR *desc = (const IMAGE_IMPORT_DESCRIPTOR*)pe_ptr(L, dir->VirtualAddress, dir->Size);
    if (desc == NULL)
        return "malformed import table";
    size_t ndesc = dir->Size / sizeof(*desc);
    for (size_t d = 0; d < ndesc && desc[d].Name != 0; d++) {
        const char *libname = pe_string(L, desc[d].Name);
        if (libname == NULL)
            return "malformed import table";
        HMODULE lib = pe_lib_handle(libname);
        if (lib == NULL) {
            snprintf(err, errlen, "imports \"%s\", which cannot be loaded (error %lu)", libname, GetLastError());
            return err;
        }
        uint64_t names_rva = desc[d].OriginalFirstThunk ? desc[d].OriginalFirstThunk : desc[d].FirstThunk;
        uint64_t slots_rva = desc[d].FirstThunk;
        for (;; names_rva += sizeof(IMAGE_THUNK_DATA64), slots_rva += sizeof(IMAGE_THUNK_DATA64)) {
            const IMAGE_THUNK_DATA64 *name = (const IMAGE_THUNK_DATA64*)pe_ptr(L, names_rva, sizeof(*name));
            if (name == NULL)
                return "malformed import table";
            ULONGLONG ref = name->u1.AddressOfData;
            if (ref == 0)
                break;
            int s = pe_section_at(L, slots_rva, sizeof(IMAGE_THUNK_DATA64));
            if (s == -1 || L->kind[s] != PE_PRIVATE)
                return "has its import address table in a section that is not loaded or not written to";
            FARPROC f;
            const char *fname;
            char ordinal[24];
            if (IMAGE_SNAP_BY_ORDINAL64(ref)) {
                snprintf(ordinal, sizeof(ordinal), "#%u", (unsigned)IMAGE_ORDINAL64(ref));
                fname = ordinal;
                f = GetProcAddress(lib, (LPCSTR)(uintptr_t)IMAGE_ORDINAL64(ref));
            }
            else {
                fname = pe_string(L, ref + offsetof(IMAGE_IMPORT_BY_NAME, Name));
                if (fname == NULL)
                    return "malformed import table";
                f = GetProcAddress(lib, fname);
            }
            if (f == NULL) {
                snprintf(err, errlen, "imports \"%s\" from \"%s\", which does not export it", fname, libname);
                return err;
            }
            ((IMAGE_THUNK_DATA64*)(L->base + slots_rva))->u1.Function = (ULONGLONG)(uintptr_t)f;
        }
    }
    return NULL;
}

// Reserves `size` bytes of address space for the image and maps its PE_SHARED sections
// there from `mapping`. A section that cannot be mapped becomes PE_PRIVATE. The rest of
// the range is left reserved, for private memory to be committed in.
static char *pe_reserve(pe_layout_t *L, size_t size, HANDLE mapping) JL_NOTSAFEPOINT
{
    if (mapping == NULL)
        return (char*)VirtualAlloc(NULL, size, MEM_RESERVE, PAGE_NOACCESS);
    char *base = (char*)pe_VirtualAlloc2(NULL, NULL, size, MEM_RESERVE | MEM_RESERVE_PLACEHOLDER, PAGE_NOACCESS, NULL, 0);
    if (base == NULL)
        return NULL;
    // [done, size) is one placeholder, from the start of which pieces are split off
    size_t done = 0;
    for (int i = 0; i <= L->nsects; i++) {
        size_t va = size, extent = 0;
        if (i < L->nsects) {
            if (L->kind[i] != PE_SHARED)
                continue;
            va = L->sects[i].VirtualAddress;
            extent = LLT_ALIGN(pe_section_vsize(&L->sects[i]), L->pagesz);
        }
        if (va > done) { // private memory before this section, or after the last one
            if ((va < size && !VirtualFree(base + done, va - done, MEM_RELEASE | MEM_PRESERVE_PLACEHOLDER)) ||
                !pe_VirtualAlloc2(NULL, base + done, va - done, MEM_RESERVE | MEM_REPLACE_PLACEHOLDER, PAGE_NOACCESS, NULL, 0))
                goto fail;
            done = va;
        }
        if (extent == 0)
            continue;
        if (va + extent < size && !VirtualFree(base + va, extent, MEM_RELEASE | MEM_PRESERVE_PLACEHOLDER))
            goto fail;
        if (!pe_MapViewOfFile3(mapping, NULL, base + va, L->sects[i].PointerToRawData, extent,
                               MEM_REPLACE_PLACEHOLDER, PAGE_EXECUTE_READ, NULL, 0)) {
            L->kind[i] = PE_PRIVATE;
            if (!pe_VirtualAlloc2(NULL, base + va, extent, MEM_RESERVE | MEM_REPLACE_PLACEHOLDER, PAGE_NOACCESS, NULL, 0))
                goto fail;
        }
        done = va + extent;
    }
    return base;
fail:;
    DWORD error = GetLastError();
    pe_release(base, size);
    SetLastError(error);
    return NULL;
}

// Package images are linked (see `link_image_cmd`) to always be loadable here: on failure
// `err` says which property of the file this loader does not handle.
void *jl_pe_dlopen(const char *path, char *err, size_t errlen) JL_NOTSAFEPOINT
{
    const char *why = NULL;
    char *base = NULL, *hdrs = NULL, *reloc = NULL;
    size_t size = 0, hdrsize, reloc_size = 0, pagesz = jl_getpagesize();
    uint64_t filesize, secttab, next_va;
    LARGE_INTEGER fsize;
    IMAGE_DOS_HEADER dos;
    IMAGE_NT_HEADERS64 nth;
    const IMAGE_DATA_DIRECTORY *dir;
    HANDLE mapping = NULL;
    DWORD oldprot;
    pe_layout_t L;
    pe_image_t *img;
    int share = pe_have_placeholders(), nshared = 0;
    memset(&L, 0, sizeof(L));
#define FAIL(msg) do { why = (msg); goto fail; } while (0)
#define FAIL_WIN32(msg) do { snprintf(err, errlen, "%s (error %lu)", (msg), GetLastError()); why = err; goto fail; } while (0)

    // a view of the file can only be executable if the file is opened for execution
    const wchar_t *wpath = ios_utf8_to_wchar(path);
    HANDLE file = CreateFileW(wpath, GENERIC_READ | GENERIC_EXECUTE, FILE_SHARE_READ | FILE_SHARE_DELETE, NULL,
                              OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
    if (file == INVALID_HANDLE_VALUE) {
        share = 0;
        file = CreateFileW(wpath, GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_DELETE, NULL,
                           OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
    }
    free((void*)wpath);
    if (file == INVALID_HANDLE_VALUE) {
        snprintf(err, errlen, "cannot open the file (error %lu)", GetLastError());
        return NULL;
    }

    // the headers, checked as the kernel checks them for an image section
    if (!GetFileSizeEx(file, &fsize))
        FAIL_WIN32("reading the file size");
    filesize = (uint64_t)fsize.QuadPart;
    if (filesize < sizeof(dos) + sizeof(nth) || !pe_read(file, 0, &dos, sizeof(dos)) ||
        dos.e_magic != IMAGE_DOS_SIGNATURE || dos.e_lfanew < (LONG)sizeof(dos) ||
        (uint64_t)dos.e_lfanew > filesize - sizeof(nth) ||
        !pe_read(file, (uint64_t)dos.e_lfanew, &nth, sizeof(nth)) || nth.Signature != IMAGE_NT_SIGNATURE)
        FAIL("not a valid image");
    if (nth.FileHeader.Machine != IMAGE_FILE_MACHINE_AMD64 ||
        nth.OptionalHeader.Magic != IMAGE_NT_OPTIONAL_HDR64_MAGIC ||
        nth.FileHeader.SizeOfOptionalHeader < sizeof(IMAGE_OPTIONAL_HEADER64) ||
        !(nth.FileHeader.Characteristics & IMAGE_FILE_DLL))
        FAIL("not a 64-bit DLL for this architecture");
    size = nth.OptionalHeader.SizeOfImage;
    hdrsize = nth.OptionalHeader.SizeOfHeaders;
    secttab = (uint64_t)dos.e_lfanew + offsetof(IMAGE_NT_HEADERS64, OptionalHeader) + nth.FileHeader.SizeOfOptionalHeader;
    if (size == 0 || hdrsize > size || hdrsize > filesize || hdrsize > (1 << 20) ||
        secttab + (uint64_t)nth.FileHeader.NumberOfSections * sizeof(IMAGE_SECTION_HEADER) > hdrsize ||
        nth.OptionalHeader.SectionAlignment == 0 || nth.OptionalHeader.SectionAlignment % pagesz != 0)
        FAIL("malformed headers");
    if (pe_directory(&nth, IMAGE_DIRECTORY_ENTRY_COM_DESCRIPTOR))
        FAIL("is a .NET assembly");
    if (pe_directory(&nth, IMAGE_DIRECTORY_ENTRY_DELAY_IMPORT))
        FAIL("has delay-loaded imports");
    hdrs = (char*)malloc_s(hdrsize);
    if (!pe_read(file, 0, hdrs, hdrsize))
        FAIL_WIN32("reading the headers");
    L.pagesz = pagesz;
    L.nt = &nth;
    L.sects = (const IMAGE_SECTION_HEADER*)(hdrs + secttab);
    L.nsects = nth.FileHeader.NumberOfSections;
    L.kind = (uint8_t*)calloc_s(L.nsects + 1);

    // Sections that only tools read, from the file, are not loaded: with the debug
    // information among them, they are a third of a package image.
    next_va = LLT_ALIGN((uint64_t)hdrsize, pagesz);
    for (int i = 0; i < L.nsects; i++) {
        const IMAGE_SECTION_HEADER *sect = &L.sects[i];
        uint64_t vsize = pe_section_vsize(sect), extent = LLT_ALIGN(vsize, pagesz);
        uint64_t nraw = sect->SizeOfRawData < vsize ? sect->SizeOfRawData : vsize;
        if (sect->VirtualAddress % pagesz != 0 || sect->VirtualAddress < next_va ||
            sect->VirtualAddress > size || extent > size - sect->VirtualAddress)
            FAIL("sections are not page aligned and in the order of their addresses");
        if (nraw && (sect->PointerToRawData > filesize || nraw > filesize - sect->PointerToRawData))
            FAIL("section outside the file");
        if (pe_section_protection(sect->Characteristics) == 0)
            FAIL("has a writable and executable section");
        next_va = sect->VirtualAddress + extent;
        int used = !(sect->Characteristics & IMAGE_SCN_MEM_DISCARDABLE);
        for (DWORD d = 0; !used && d < IMAGE_NUMBEROF_DIRECTORY_ENTRIES; d++) {
            // the base relocations are read from the file, where the certificates are too
            if (d == IMAGE_DIRECTORY_ENTRY_BASERELOC || d == IMAGE_DIRECTORY_ENTRY_SECURITY)
                continue;
            dir = pe_directory(&nth, d);
            used = dir && dir->VirtualAddress >= sect->VirtualAddress && dir->VirtualAddress - sect->VirtualAddress < extent;
        }
        if (!used || extent == 0)
            L.kind[i] = PE_SKIPPED;
        // Code is mapped from the file if every page of it is a page of the file
        else if (share && (sect->Characteristics & IMAGE_SCN_MEM_EXECUTE) && sect->PointerToRawData % pagesz == 0 &&
                 extent <= sect->SizeOfRawData && extent <= filesize - sect->PointerToRawData)
            L.kind[i] = PE_SHARED;
        else
            L.kind[i] = PE_PRIVATE;
    }

    dir = pe_directory(&nth, IMAGE_DIRECTORY_ENTRY_BASERELOC);
    if (dir && !(nth.FileHeader.Characteristics & IMAGE_FILE_RELOCS_STRIPPED)) {
        int s = pe_section_at(&L, dir->VirtualAddress, dir->Size);
        uint64_t off = s == -1 ? 0 : dir->VirtualAddress - L.sects[s].VirtualAddress;
        if (s == -1 || off > L.sects[s].SizeOfRawData || dir->Size > L.sects[s].SizeOfRawData - off)
            FAIL("malformed base relocations");
        reloc_size = dir->Size;
        reloc = (char*)malloc_s(reloc_size);
        if (!pe_read(file, L.sects[s].PointerToRawData + off, reloc, reloc_size))
            FAIL_WIN32("reading the base relocations");
        if ((why = pe_relocate(&L, reloc, reloc_size, 0, /* apply */ 0)) != NULL)
            goto fail;
    }
    for (int i = 0; i < L.nsects; i++)
        nshared += L.kind[i] == PE_SHARED;
    if (nshared)
        mapping = CreateFileMappingW(file, NULL, PAGE_EXECUTE_READ, 0, 0, NULL);
    if (mapping == NULL) {
        for (int i = 0; i < L.nsects; i++) {
            if (L.kind[i] == PE_SHARED)
                L.kind[i] = PE_PRIVATE;
        }
    }

    base = pe_reserve(&L, size, mapping);
    if (base == NULL)
        FAIL_WIN32("reserving address space");
    L.base = base;
    if (!VirtualAlloc(base, hdrsize, MEM_COMMIT, PAGE_READWRITE))
        FAIL_WIN32("allocating the headers");
    memcpy(base, hdrs, hdrsize);
    for (int i = 0; i < L.nsects; i++) {
        const IMAGE_SECTION_HEADER *sect = &L.sects[i];
        if (L.kind[i] != PE_PRIVATE)
            continue;
        size_t vsize = pe_section_vsize(sect);
        size_t nraw = sect->SizeOfRawData < vsize ? sect->SizeOfRawData : vsize;
        if (!VirtualAlloc(base + sect->VirtualAddress, vsize, MEM_COMMIT, PAGE_READWRITE))
            FAIL_WIN32("allocating a section");
        // the rest of the section stays zero
        if (nraw && !pe_read(file, sect->PointerToRawData, base + sect->VirtualAddress, nraw))
            FAIL_WIN32("reading a section");
    }

    // relocate and bind the imports while the private sections are still writable
    if ((uintptr_t)base != nth.OptionalHeader.ImageBase) {
        if (reloc == NULL)
            FAIL("is not at its base address and has no base relocations");
        why = pe_relocate(&L, reloc, reloc_size, (int64_t)((uintptr_t)base - nth.OptionalHeader.ImageBase), /* apply */ 1);
        if (why)
            goto fail;
    }
    if ((why = pe_bind_imports(&L, err, errlen)) != NULL)
        goto fail;
    if (!VirtualProtect(base, hdrsize, PAGE_READONLY, &oldprot))
        FAIL_WIN32("protecting the headers");
    for (int i = 0; i < L.nsects; i++) {
        if (L.kind[i] == PE_PRIVATE &&
            !VirtualProtect(base + L.sects[i].VirtualAddress, pe_section_vsize(&L.sects[i]),
                            pe_section_protection(L.sects[i].Characteristics), &oldprot))
            FAIL_WIN32("protecting a section");
    }
    FlushInstructionCache(GetCurrentProcess(), base, size);

    img = (pe_image_t*)calloc_s(sizeof(pe_image_t));
    dir = pe_directory(&nth, IMAGE_DIRECTORY_ENTRY_EXPORT);
    if (dir) {
        const IMAGE_EXPORT_DIRECTORY *exp = (const IMAGE_EXPORT_DIRECTORY*)pe_ptr(&L, dir->VirtualAddress, sizeof(*exp));
        if (exp == NULL || dir->Size < sizeof(*exp))
            why = "malformed export table";
        else {
            img->names = (const DWORD*)pe_ptr(&L, exp->AddressOfNames, (uint64_t)exp->NumberOfNames * sizeof(DWORD));
            img->ordinals = (const WORD*)pe_ptr(&L, exp->AddressOfNameOrdinals, (uint64_t)exp->NumberOfNames * sizeof(WORD));
            img->funcs = (const DWORD*)pe_ptr(&L, exp->AddressOfFunctions, (uint64_t)exp->NumberOfFunctions * sizeof(DWORD));
            img->nnames = exp->NumberOfNames;
            img->export_rva = dir->VirtualAddress;
            img->export_size = dir->Size;
            if (img->nnames && (img->names == NULL || img->ordinals == NULL || img->funcs == NULL))
                why = "malformed export table";
            for (DWORD i = 0; !why && i < img->nnames; i++) {
                if (pe_string(&L, img->names[i]) == NULL || img->ordinals[i] >= exp->NumberOfFunctions ||
                    pe_ptr(&L, img->funcs[img->ordinals[i]], 1) == NULL)
                    why = "malformed export table";
            }
        }
        if (why) {
            free(img);
            goto fail;
        }
    }
    // unwind tables, for exception dispatch and for Julia's own backtraces
    dir = pe_directory(&nth, IMAGE_DIRECTORY_ENTRY_EXCEPTION);
    if (dir) {
        img->pdata = (PRUNTIME_FUNCTION)pe_ptr(&L, dir->VirtualAddress, dir->Size);
        if (img->pdata == NULL || !RtlAddFunctionTable(img->pdata, dir->Size / sizeof(RUNTIME_FUNCTION), (DWORD64)(uintptr_t)base)) {
            free(img);
            FAIL("malformed unwind tables");
        }
    }
    img->hdr.size = size;
    img->hdr.path = strdup(path);
    jl_atomic_store_relaxed(&img->hdr.base, (uintptr_t)base);
    jl_mapped_image_add(&img->hdr);
    if (mapping)
        CloseHandle(mapping); // kept alive by its views
    CloseHandle(file);
    free(hdrs);
    free(reloc);
    free(L.kind);
    return base;

fail:
    if (why != err)
        snprintf(err, errlen, "%s", why);
    if (base)
        pe_release(base, size);
    if (mapping)
        CloseHandle(mapping);
    CloseHandle(file);
    free(hdrs);
    free(reloc);
    free(L.kind);
    return NULL;
#undef FAIL
#undef FAIL_WIN32
}

#endif // _CPU_X86_64_

#ifdef __cplusplus
}
#endif
