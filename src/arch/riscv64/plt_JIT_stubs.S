// This file is a part of Julia. License is MIT: https://julialang.org/license

// The JIT's stub and trampoline for riscv64 (jl_plt_jit_stubs_t, see src/plt.h):
// those of plt_AOT_stubs.inc. The slot and the entry are addressed by an `auipc`
// and the `ld` or `addi` after it; the resolver is a literal. (Not relaxed, so
// that its offsets are constants, which the load gives literally: it cannot refer
// to a label ahead.)

#include "../common.h"

    .option norvc
    .option norelax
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
    .long   13f - 10f
    .long   14f - 10f
    .p2align 4
10: // the stub
    auipc   t3, 0
    ld      t3, 0(t3)
    jr      t3
12: // the trampoline
    auipc   t1, 0
    ld      t1, 28(t1)
13: auipc   t0, 0
    addi    t0, t0, 0
    addi    sp, sp, -16
    sd      t0, 0(sp)
    jr      t1
14: .quad   0
19:
.if 14b - 12b != 28 || (14b - 10b) % 8
.error "the load does not reach the aligned literal"
.endif
