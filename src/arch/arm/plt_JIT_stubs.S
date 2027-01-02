// This file is a part of Julia. License is MIT: https://julialang.org/license

// The JIT's stub and trampoline for arm (jl_plt_jit_stubs_t, see src/plt.h):
// those of plt_AOT_stubs.inc, with the addresses to fill in as literals.
// ARM code, like those; `ldr pc` switches to Thumb state for a Thumb target.

#include "../common.h"

    .syntax unified
    .arm
    RODATA_SECTION
    .p2align 4
    .globl CNAME(jl_plt_jit_stubs)
    HIDDEN(jl_plt_jit_stubs)
CNAME(jl_plt_jit_stubs):
9:
    .long   10f - 9b
    .long   19f - 10f
    .long   11f - 10f
    .long   12f - 10f
    .long   13f - 10f
    .long   14f - 10f
    .p2align 4
10: // the stub
    ldr     ip, 11f
    ldr     pc, [ip]
11: .word   0
12: // the trampoline
    ldr     ip, 13f
    str     ip, [sp, #-8]!
    ldr     pc, 14f
13: .word   0
14: .word   0
19:
