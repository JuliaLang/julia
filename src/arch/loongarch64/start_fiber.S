// This file is a part of Julia. License is MIT: https://julialang.org/license

#include "../common.h"

#if defined(_CPU_LOONGARCH64_) && !defined(_OS_WINDOWS_)

    .text
    .globl CNAME(jl_start_fiber_on_stack)
    HIDDEN(jl_start_fiber_on_stack)
    DEBUGINFO(jl_start_fiber_on_stack)
    .p2align 2
CNAME(jl_start_fiber_on_stack):
    .cfi_startproc
    .cfi_undefined 1
    // a0 = stack_top, a1 = fn
    move    $r3, $a0            // sp = stk
    move    $r1, $zero          // ra = 0
    move    $r22, $zero         // fp = 0
    jr      $a1                 // jump to fn
    break   0                   // trap (never reached)
    .cfi_endproc
    EXPORT(jl_start_fiber_on_stack)

#endif
