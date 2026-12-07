; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='JuliaMultiVersioning,verify' -S %s | FileCheck %s

; COM: The trampoline takes the name @leaf_alias.
; COM: @caller must call that trampoline.

@jl_fvars = global [2 x ptr] [ptr @leaf, ptr @caller], align 8
@jl_gvar_ptrs = global [0 x ptr] zeroinitializer, align 8
@jl_fvar_idxs = hidden constant [2 x i32] [i32 0, i32 1], align 8
@jl_gvar_idxs = hidden constant [0 x i32] zeroinitializer, align 8

@leaf_alias = alias i32 (i32), ptr @leaf

define i32 @leaf(i32 %0) {
  ret i32 %0
}

; CHECK: define i32 @caller(i32 %0)
; CHECK-NEXT: call i32 @leaf_alias(i32 %0)
define i32 @caller(i32 %0) {
  %2 = call i32 @leaf_alias(i32 %0)
  ret i32 %2
}

; CHECK: define i32 @leaf_alias(i32 %0)
; CHECK-NEXT: top:
; CHECK-NEXT: load ptr, ptr @leaf.reloc_slot

!llvm.module.flags = !{!0, !1}

!0 = !{i32 1, !"julia.mv.enable", i32 1}
!1 = !{i32 1, !"julia.mv.specs", !2}
!2 = !{!3, !4}
!3 = !{!"cpubase", !"-nofeatures", i32 0, i32 0}
!4 = !{!"cpucloneall", !"-cloneall", i32 0, i32 1}
