// This file is a part of Julia. License is MIT: https://julialang.org/license

// The JIT's stub and trampoline for powerpc64le (jl_plt_jit_stubs_t, see
// src/plt.h): those of plt_AOT_stubs.inc, with the addresses to fill in as
// literals. The stub finds its literal through the address `bcl` leaves in lr,
// and the trampoline through r12, which holds its address, as the stub enters
// it at its global entry point.

#include "../common.h"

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
    mflr    0
    bcl     20, 31, 1f
1:  mflr    11
    mtlr    0
    ld      11, 11f-1b(11)
    ld      12, 0(11)
    mtctr   12
    bctr
    .p2align 3
11: .quad   0
12: // the trampoline
    ld      11, 13f-12b(12)
    ld      12, 14f-12b(12)
    mtctr   12
    bctr
13: .quad   0
14: .quad   0
19:
