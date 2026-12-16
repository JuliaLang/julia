// This file is a part of Julia. License is MIT: https://julialang.org/license

// The JIT's stub and trampoline for aarch64 (jl_plt_jit_stubs_t, see src/plt.h):
// those of plt_AOT_stubs.inc. The slot and the entry are addressed by an `adrp`
// and the `ldr` or `add` after it; the resolver is a literal.

#include "../common.h"

    RODATA_SECTION
    .p2align 4
    .globl CNAME(jl_plt_jit_stubs)
    HIDDEN(jl_plt_jit_stubs)
CNAME(jl_plt_jit_stubs):
9:
    .long   10f - 9b
    .long   19f - 10f
    .long   10f - 10f
    .long   12f - 10f
    .long   12f - 10f
    .long   14f - 10f
    .p2align 4
10: // the stub
    .inst   0x90000010 // adrp x16, 0 (GNU as adds a relocation)
    ldr     x16, [x16, #0]
    br      x16
12: // the trampoline
    .inst   0x90000010 // adrp x16, 0 (GNU as adds a relocation)
    add     x16, x16, #0
    str     x16, [sp, #-16]!
    ldr     x16, 14f
    br      x16
    .p2align 3
14: .quad   0
19:
