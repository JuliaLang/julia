; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='JuliaMultiVersioning,verify' -S %s | FileCheck %s

; COM: There is no clone_all target. @uncloned must still call the selected
; COM: version of @cloned through its relocation slot.

@jl_fvars = global [6 x ptr] [ptr @cloned, ptr @uncloned, ptr @phi_user, ptr @leaf, ptr @op, ptr @modify_user], align 8
@jl_gvar_ptrs = global [0 x ptr] zeroinitializer, align 8
@jl_fvar_idxs = hidden constant [6 x i32] [i32 0, i32 1, i32 2, i32 3, i32 4, i32 5], align 8
@jl_gvar_idxs = hidden constant [0 x i32] zeroinitializer, align 8

; CHECK: @cloned.reloc_slot = hidden global ptr @cloned.autoinit_trampoline
; CHECK-NOT: @leaf.reloc_slot
; CHECK: @leaf_alias = alias i32 (i32), ptr @leaf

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

define float @other(float %0, float %1) {
  ret float %0
}

; COM: a switch gives the phi two entries for one predecessor, which have to stay equal
; CHECK: define float @phi_user(
; CHECK: [[PHI_PTR:%[0-9]+]] = load ptr, ptr @cloned.reloc_slot
; CHECK-NEXT: switch
; CHECK: %f = phi ptr [ [[PHI_PTR]], %top ], [ [[PHI_PTR]], %top ], [ @other, %default ]
define float @phi_user(float %0, i32 %1) {
top:
  switch i32 %1, label %default [
    i32 0, label %merge
    i32 1, label %merge
  ]
default:
  br label %merge
merge:
  %f = phi ptr [ @cloned, %top ], [ @cloned, %top ], [ @other, %default ]
  %r = call float %f(float %0, float %0)
  ret float %r
}

; COM: @leaf has no clones. Keep @leaf_alias pointed at @leaf and omit the slot.
@leaf_alias = alias i32 (i32), ptr @leaf

define i32 @leaf(i32 %0) {
  ret i32 %0
}

declare { i64, i64 } @julia.atomicmodify.i64(ptr, ptr, i8, i8, ...)

define i64 @op(i64 %0, i64 %1, ptr %2) {
  %4 = sitofp i64 %1 to float
  %5 = fadd fast float %4, 1.0
  %6 = fptosi float %5 to i64
  %7 = add i64 %0, %6
  ret i64 %7
}

; COM: Keep @op as the operator in the second argument.
; COM: Load the final @op argument from its relocation slot.
; CHECK: define i64 @modify_user(
; CHECK-NEXT: [[OP:%.*]] = load ptr, ptr @op.reloc_slot
; CHECK-NEXT: @julia.atomicmodify.i64(ptr align 8 %0, ptr @op, i8 7, i8 1, i64 %1, ptr [[OP]])
define i64 @modify_user(ptr %0, i64 %1) {
  %3 = call { i64, i64 } (ptr, ptr, i8, i8, ...) @julia.atomicmodify.i64(ptr align(8) %0, ptr @op, i8 7, i8 1, i64 %1, ptr @op)
  %4 = extractvalue { i64, i64 } %3, 1
  ret i64 %4
}

; CHECK: define float @cloned.1(

; CHECK: attributes #[[UNCLONED_ATTRS]] = { "julia.mv.clone"="0"

!llvm.module.flags = !{!0, !1}

!0 = !{i32 1, !"julia.mv.enable", i32 1}
!1 = !{i32 1, !"julia.mv.specs", !2}
!2 = !{!3, !4}
!3 = !{!"cpubase", !"-nofeatures", i32 0, i32 0}
!4 = !{!"cpufastmath", !"-fastmathclone", i32 0, i32 8}
