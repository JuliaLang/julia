// This file is a part of Julia. License is MIT: https://julialang.org/license

// The JIT's stub and trampoline for x86_64 (jl_plt_jit_stubs_t, see src/plt.h):
// those of plt_AOT_stubs.inc. The slot and the entry are addressed RIP-relative,
// each by the 32-bit displacement that ends its instruction; the resolver by the
// immediate of a `movabsq`, its last 8 bytes.

#include "../common.h"

    RODATA_SECTION
    .p2align 4
    .globl CNAME(jl_plt_jit_stubs)
    HIDDEN(jl_plt_jit_stubs)
CNAME(jl_plt_jit_stubs):
9:
    .long   10f - 9b
    .long   19f - 10f
    .long   11f - 4 - 10f
    .long   12f - 10f
    .long   13f - 4 - 10f
    .long   14f - 8 - 10f
    .p2align 4
10: // the stub
    jmpq    *0(%rip)
11:
12: // the trampoline
    pushq   $0
    leaq    0(%rip), %r11
13: pushq   %r11
    movabsq $0, %r11
14: jmpq    *%r11
19:
