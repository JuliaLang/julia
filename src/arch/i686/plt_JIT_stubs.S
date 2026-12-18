// This file is a part of Julia. License is MIT: https://julialang.org/license

// The JIT's stub and trampoline for i686 (jl_plt_jit_stubs_t, see src/plt.h),
// with absolute addresses, as those of plt_AOT_stubs.inc for Windows. Each
// address to fill in is the last 4 bytes of its instruction. (The placeholders
// do not fit in a byte, so that the assembler encodes them in 4.)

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
    .long   14f - 4 - 10f
    .p2align 4
10: // the stub
    jmpl    *0x7fffffff
11:
12: // the trampoline, which leaves the resolver's address in %eax
    subl    $12, %esp
    pushl   $0x7fffffff
13: movl    $0x7fffffff, %eax
14: jmpl    *%eax
19:
