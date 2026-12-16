// This file is a part of Julia. License is MIT: https://julialang.org/license

// The PLT stub templates of AOT code for riscv64 (see src/plt.h).

static const char *plt_asm_riscv64 =
    "1:  auipc t3, %pcrel_hi(${0})\n"
    "    ld    t3, %pcrel_lo(1b)(t3)\n"
    "    jalr  t1, t3";

static const char *plt_tramp_asm_riscv64 =
    "1: auipc t0, %pcrel_hi(${0})\n"
    "   addi  t0, t0, %pcrel_lo(1b)\n"
    "   addi  sp, sp, -16\n"
    "   sd    t0, 0(sp)\n"
    "   tail  ${1}\n"; // through the PLT: the resolver is in another library
