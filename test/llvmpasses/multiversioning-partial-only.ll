; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='JuliaMultiVersioning' -S %s | FileCheck %s

; COM: There is no clone_all target. @uncloned must still call the selected
; COM: version of @cloned through its relocation slot.

@jl_fvars = global [2 x ptr] [ptr @cloned, ptr @uncloned], align 8
@jl_gvar_ptrs = global [0 x ptr] zeroinitializer, align 8
@jl_fvar_idxs = hidden constant [2 x i32] [i32 0, i32 1], align 8
@jl_gvar_idxs = hidden constant [0 x i32] zeroinitializer, align 8

; CHECK: @cloned.reloc_slot = hidden global ptr @cloned.autoinit_trampoline

define float @cloned(float %0, float %1) {
  %3 = fadd fast float %0, %1
  ret float %3
}

; CHECK: define float @uncloned(float %0) #[[UNCLONED_ATTRS:[0-9]+]]
; CHECK-NEXT: [[FUNC_PTR:%[0-9]+]] = load ptr, ptr @cloned.reloc_slot
; CHECK-NEXT: call float [[FUNC_PTR]](float %0, float %0)
define float @uncloned(float %0) {
  %2 = call float @cloned(float %0, float %0)
  ret float %2
}

; CHECK: define float @cloned.1(

; CHECK: attributes #[[UNCLONED_ATTRS]] = { "julia.mv.clone"="0"

!llvm.module.flags = !{!0, !1}

!0 = !{i32 1, !"julia.mv.enable", i32 1}
!1 = !{i32 1, !"julia.mv.specs", !2}
!2 = !{!3, !4}
!3 = !{!"cpubase", !"-nofeatures", i32 0, i32 0}
!4 = !{!"cpufastmath", !"-fastmathclone", i32 0, i32 8}
