#include "../src/support/platform.h"
#include "loader.h"

#ifdef _OS_LINUX_

#include <stdio.h>

#include <assert.h>
#include <stddef.h>
#include <stdint.h>
#include <string.h>
#include <unistd.h>
#include <sys/mman.h>
#include <linux/elf.h>

// Read a range of the file `fd` to the same offset in `image`, which is as large as the file.
// Return 0 if the range is not inside the file, or could not be read.
static int read_range(int fd, void *image, size_t image_sz, size_t offset, size_t size)
{
    if (offset > image_sz || size > image_sz - offset)
        return 0;

    while (size > 0) {
        ssize_t nread = pread(fd, (char *)image + offset, size, offset);
        if (nread > 0) {
            offset += nread;
            size -= nread;
        } else if (nread == 0 || errno != EINTR) {
            return 0;
        }
    }
    return 1;
}

static Elf64_Shdr *Elf64_get_section(Elf64_Ehdr *hdr, size_t i)
{
    size_t section_header_sz = hdr->e_shentsize;
    size_t byte_offset = hdr->e_shoff + i * section_header_sz;
    return (Elf64_Shdr *)&((char *)hdr)[byte_offset];
}

static const char *Elf64_get_strtab(Elf64_Ehdr *hdr, Elf64_Shdr *section)
{
    return &((const char *)hdr)[section->sh_offset];
}

static Elf64_Sym *Elf64_get_symbol(Elf64_Ehdr *hdr, Elf64_Shdr *section, size_t i)
{
    size_t byte_offset = section->sh_offset + i * section->sh_entsize;
    return (Elf64_Sym *)&((char *)hdr)[byte_offset];
}

static int Elf64_locate_symbol(int fd, Elf64_Ehdr *hdr, size_t library_sz, const char *symbol)
{
    if (hdr->e_type != ET_DYN)
        return 0;

    if (!read_range(fd, hdr, library_sz, hdr->e_shoff, (size_t)hdr->e_shnum * hdr->e_shentsize))
        return 0;

    for (size_t sect_idx = 0; sect_idx < hdr->e_shnum; sect_idx++) {
        Elf64_Shdr *shdr = Elf64_get_section(hdr, sect_idx);
        if (shdr->sh_type != SHT_DYNSYM)
            continue;

        Elf64_Shdr *strtab_shdr = Elf64_get_section(hdr, shdr->sh_link);
        if (!read_range(fd, hdr, library_sz, shdr->sh_offset, shdr->sh_size) ||
            !read_range(fd, hdr, library_sz, strtab_shdr->sh_offset, strtab_shdr->sh_size))
            return 0;

        const char *strtab = Elf64_get_strtab(hdr, strtab_shdr);

        size_t nsymbols = shdr->sh_size / shdr->sh_entsize;
        for (size_t i = 0; i < nsymbols; i++) {
            Elf64_Sym *sym = Elf64_get_symbol(hdr, shdr, i);
            const char *name = &strtab[sym->st_name];
            if (strcmp(name, symbol) == 0)
                return 1;
        }
    }
    return 0;
}

static Elf32_Shdr *Elf32_get_section(Elf32_Ehdr *hdr, size_t i)
{
    size_t section_header_sz = hdr->e_shentsize;
    size_t byte_offset = hdr->e_shoff + i * section_header_sz;
    return (Elf32_Shdr *)&((char *)hdr)[byte_offset];
}

static const char *Elf32_get_strtab(Elf32_Ehdr *hdr, Elf32_Shdr *section)
{
    return &((const char *)hdr)[section->sh_offset];
}

static Elf32_Sym *Elf32_get_symbol(Elf32_Ehdr *hdr, Elf32_Shdr *section, size_t i)
{
    size_t byte_offset = section->sh_offset + i * section->sh_entsize;
    return (Elf32_Sym *)&((char *)hdr)[byte_offset];
}

static int Elf32_locate_symbol(int fd, Elf32_Ehdr *hdr, size_t library_sz, const char *symbol)
{
    if (hdr->e_type != ET_DYN)
        return 0;

    if (!read_range(fd, hdr, library_sz, hdr->e_shoff, (size_t)hdr->e_shnum * hdr->e_shentsize))
        return 0;

    for (size_t sect_idx = 0; sect_idx < hdr->e_shnum; sect_idx++) {
        Elf32_Shdr *shdr = Elf32_get_section(hdr, sect_idx);
        if (shdr->sh_type != SHT_DYNSYM)
            continue;

        Elf32_Shdr *strtab_shdr = Elf32_get_section(hdr, shdr->sh_link);
        if (!read_range(fd, hdr, library_sz, shdr->sh_offset, shdr->sh_size) ||
            !read_range(fd, hdr, library_sz, strtab_shdr->sh_offset, strtab_shdr->sh_size))
            return 0;

        const char *strtab = Elf32_get_strtab(hdr, strtab_shdr);

        size_t nsymbols = shdr->sh_size / shdr->sh_entsize;
        for (size_t i = 0; i < nsymbols; i++) {
            Elf32_Sym *sym = Elf32_get_symbol(hdr, shdr, i);
            const char *name = &strtab[sym->st_name];
            if (strcmp(name, symbol) == 0)
                return 1;
        }
    }
    return 0;
}

// Match only ELF files for the loader's target architecture.
#if defined(_CPU_X86_64_)
#define JL_ELF_MACHINE EM_X86_64
#elif defined(_CPU_X86_)
#define JL_ELF_MACHINE EM_386
#elif defined(_CPU_AARCH64_)
#define JL_ELF_MACHINE EM_AARCH64
#elif defined(_CPU_ARM_)
#define JL_ELF_MACHINE EM_ARM
#elif defined(_CPU_RISCV64_)
#define JL_ELF_MACHINE EM_RISCV
#elif defined(_CPU_PPC64_)
#define JL_ELF_MACHINE EM_PPC64
#elif defined(_CPU_PPC_)
#define JL_ELF_MACHINE EM_PPC
#else
#error "no ELF machine type is known for this architecture"
#endif

/**
 * Return whether the dynamic symbol table of the file `library` contains `symbol`.
 *
 * This reads the needed parts of the file into anonymous memory and does not map the
 * file: the library may be loaded with `dlopen` next, and valgrind can abort if that
 * overlaps an earlier mapping of the same file, even though it was unmapped
 * (https://github.com/JuliaLang/julia/issues/63820).
 **/
JL_DLLEXPORT int jl_loader_locate_symbol(const char *library, const char *symbol)
{
    size_t library_sz;
    int fd = jl_loader_open(library, &library_sz);
    if (fd < 0)
        return 0;

    void *elf_file = mmap(
        NULL, library_sz, PROT_READ | PROT_WRITE,
        MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, /* offset */ 0
    );
    if (MAP_FAILED == elf_file) {
        close(fd);
        return 0;
    }

    int found = 0;
    const char *hdr = (const char *)elf_file;
    if (!read_range(fd, elf_file, library_sz, 0, EI_NIDENT) || memcmp(hdr, ELFMAG, SELFMAG) != 0)
        goto bail;

    if (hdr[EI_DATA] != ELFDATA2LSB)
        goto bail;
    // Only accept libraries for this loader's pointer size.
#ifdef _P64
    if (hdr[EI_CLASS] != ELFCLASS64)
        goto bail;
#else
    if (hdr[EI_CLASS] != ELFCLASS32)
        goto bail;
#endif
    if (hdr[EI_CLASS] == ELFCLASS32) {
        if (!read_range(fd, elf_file, library_sz, 0, sizeof(Elf32_Ehdr)))
            goto bail;
        Elf32_Ehdr *ehdr = (Elf32_Ehdr *)hdr;
        if (ehdr->e_machine != JL_ELF_MACHINE)
            goto bail;
        found = Elf32_locate_symbol(fd, ehdr, library_sz, symbol);
    } else if (hdr[EI_CLASS] == ELFCLASS64) {
        if (!read_range(fd, elf_file, library_sz, 0, sizeof(Elf64_Ehdr)))
            goto bail;
        Elf64_Ehdr *ehdr = (Elf64_Ehdr *)hdr;
        if (ehdr->e_machine != JL_ELF_MACHINE)
            goto bail;
        found = Elf64_locate_symbol(fd, ehdr, library_sz, symbol);
    }

bail:
    munmap(elf_file, library_sz);
    close(fd);
    return found;
}

#endif
