; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='JuliaMultiVersioning' -S %s | FileCheck %s

; COM: This test checks that multiversioning correctly picks up on features that should trigger cloning
; COM: Note that for annotations alone, we don't need jl_fvars or jl_gvars

; COM: Target spec packed_flags() encoding (from llvm-multiversioning.cpp):
; COM:    clone_all       = 1 << 0
; COM:    opt_size        = 1 << 1
; COM:    min_size        = 1 << 2
; COM:    has_new_math    = 1 << 3
; COM:    has_new_simd    = 1 << 4
; COM:    has_new_float16 = 1 << 5
; COM:    has_new_bfloat16 = 1 << 6
; COM:
; COM: clone_flags() always includes LOOP and CPU categories.
; COM: Additionally includes MATH if has_new_math, SIMD if has_new_simd, etc.

; COM: start with the basics, just one feature per function

; COM: boring should only be cloned if clone_all is enabled on the target
; CHECK: @boring{{.*}}#[[BORING_ATTRS:[0-9]+]]
define noundef i32 @boring(i32 noundef %0) {
  ret i32 %0
}

; CHECK: @fastmath_test{{.*}}#[[FASTMATH_TEST_ATTRS:[0-9]+]]
define noundef float @fastmath_test(float noundef %0, float noundef %1) {
  %3 = fadd fast float %0, %1
  ret float %3
}

; CHECK: @loop_test{{.*}}#[[LOOP_TEST_ATTRS:[0-9]+]]
define noundef i32 @loop_test(i32 noundef %0) {
  %2 = icmp sgt i32 %0, 0
  br i1 %2, label %5, label %3

3:                                                ; preds = %5, %1
  %4 = phi i32 [ 0, %1 ], [ %9, %5 ]
  ret i32 %4

5:                                                ; preds = %1, %5
  %6 = phi i32 [ %10, %5 ], [ 0, %1 ]
  %7 = phi i32 [ %9, %5 ], [ 0, %1 ]
  %8 = lshr i32 %6, 1
  %9 = add nuw nsw i32 %8, %7
  %10 = add nuw nsw i32 %6, 1
  %11 = icmp eq i32 %10, %0
  br i1 %11, label %3, label %5, !llvm.loop !9
}

; CHECK: @simd_test{{.*}}#[[SIMD_TEST_ATTRS:[0-9]+]]
define noundef i32 @simd_test(<4 x i32> noundef %0) {
  %2 = extractelement <4 x i32> %0, i64 0
  ret i32 %2
}

; COM: now check all the combinations

; CHECK: @simd_fastmath_test{{.*}}#[[SIMD_FASTMATH_TEST_ATTRS:[0-9]+]]
define noundef float @simd_fastmath_test(<4 x float> noundef %0) {
  %2 = extractelement <4 x float> %0, i64 0
  %3 = extractelement <4 x float> %0, i64 1
  %4 = fadd fast float %2, %3
  ret float %4
}

; CHECK: @loop_fastmath_test{{.*}}#[[LOOP_TEST_ATTRS]]
define noundef i32 @loop_fastmath_test(i32 noundef %0) {
  %2 = icmp sgt i32 %0, 0
  br i1 %2, label %7, label %5

3:                                                ; preds = %7
  %4 = fptosi float %12 to i32
  br label %5

5:                                                ; preds = %3, %1
  %6 = phi i32 [ 0, %1 ], [ %4, %3 ]
  ret i32 %6

7:                                                ; preds = %1, %7
  %8 = phi i32 [ %13, %7 ], [ 0, %1 ]
  %9 = phi float [ %12, %7 ], [ 0.000000e+00, %1 ]
  %10 = lshr i32 %8, 1
  %11 = sitofp i32 %10 to float
  %12 = fadd fast float %9, %11
  %13 = add nuw nsw i32 %8, 1
  %14 = icmp eq i32 %13, %0
  br i1 %14, label %3, label %7, !llvm.loop !9
}

; CHECK: @simd_loop_test{{.*}}#[[LOOP_TEST_ATTRS]]
define dso_local noundef i32 @simd_loop_test(<4 x i32> noundef %0) {
  %2 = extractelement <4 x i32> %0, i64 0
  %3 = icmp sgt i32 %2, 0
  br i1 %3, label %6, label %4

4:                                                ; preds = %6, %1
  %5 = phi i32 [ 0, %1 ], [ %10, %6 ]
  ret i32 %5

6:                                                ; preds = %1, %6
  %7 = phi i32 [ %11, %6 ], [ 0, %1 ]
  %8 = phi i32 [ %10, %6 ], [ 0, %1 ]
  %9 = lshr i32 %7, 1
  %10 = add nuw nsw i32 %9, %8
  %11 = add nuw nsw i32 %7, 1
  %12 = icmp eq i32 %11, %2
  br i1 %12, label %4, label %6, !llvm.loop !9
}

; CHECK: @simd_loop_fastmath_test{{.*}}#[[LOOP_TEST_ATTRS]]
define noundef i32 @simd_loop_fastmath_test(<4 x i32> noundef %0) {
  %2 = extractelement <4 x i32> %0, i64 0
  %3 = icmp sgt i32 %2, 0
  br i1 %3, label %8, label %6

4:                                                ; preds = %8
  %5 = fptosi float %13 to i32
  br label %6

6:                                                ; preds = %4, %1
  %7 = phi i32 [ 0, %1 ], [ %5, %4 ]
  ret i32 %7

8:                                                ; preds = %1, %8
  %9 = phi i32 [ %14, %8 ], [ 0, %1 ]
  %10 = phi float [ %13, %8 ], [ 0.000000e+00, %1 ]
  %11 = lshr i32 %9, 1
  %12 = sitofp i32 %11 to float
  %13 = fadd fast float %10, %12
  %14 = add nuw nsw i32 %9, 1
  %15 = icmp eq i32 %14, %2
  br i1 %15, label %4, label %8, !llvm.loop !9
}

; COM: check for fvar and reloc annotations on functions used by other globals

@func_gv = global i32 (i32)* @func_in_gv, align 8

; CHECK: @func_in_gv{{.*}}#[[FUNC_IN_GV_ATTRS:[0-9]+]]
define noundef i32 @func_in_gv(i32 noundef returned %0) {
  ret i32 %0
}

@aliaser = alias i32 (i32)*, bitcast (i32 (i32)* @aliasee to i32 (i32)**)

; CHECK: @aliasee{{.*}}#[[ALIASEE_ATTRS:[0-9]+]]
define i32 @aliasee(i32 noundef returned %0) {
  ret i32 %0
}

; COM: check for reloc annotations on functions used by other functions
; CHECK: @cloned{{.*}}#[[CLONED_RELOC_ATTRS:[0-9]+]]
define noundef float @cloned(float noundef %0, float noundef %1) {
  %3 = fadd fast float %0, %1
  ret float %3
}

define noundef i32 @uncloned(i32 noundef %0) {
  %2 = sitofp i32 %0 to float
  %3 = call noundef float @cloned(float noundef %2, float noundef %2)
  %4 = fptosi float %3 to i32
  ret i32 %4
}

; COM: Mark both @inlined and its caller for fast-math cloning.
; COM: The alwaysinline helper needs no relocation slot.
; CHECK: @inlined{{.*}}#[[INLINED_ATTRS:[0-9]+]]
define internal float @inlined(float %0, float %1) alwaysinline {
  %3 = fadd fast float %0, %1
  ret float %3
}

; CHECK: @inliner{{.*}}#[[FASTMATH_TEST_ATTRS]]
define noundef i32 @inliner(i32 noundef %0) {
  %2 = sitofp i32 %0 to float
  %3 = call float @inlined(float %2, float %2)
  %4 = fptosi float %3 to i32
  ret i32 %4
}

; COM: A direct llvmcall body and its caller share clone flags.
; COM: Leave julia.mv.reloc off the body.
; CHECK: @llvmcall_body{{.*}}#[[LLVMCALL_ATTRS:[0-9]+]]
define internal float @llvmcall_body(float %0, float %1) "julia.llvmcall" {
  %3 = fadd fast float %0, %1
  ret float %3
}

; CHECK: @llvmcall_caller{{.*}}#[[FASTMATH_TEST_ATTRS]]
define noundef i32 @llvmcall_caller(i32 noundef %0) {
  %2 = sitofp i32 %0 to float
  %3 = call float @llvmcall_body(float %2, float %2)
  %4 = fptosi float %3 to i32
  ret i32 %4
}

; COM: A noinline call to an llvmcall body still shares the body's clone flags.
; COM: The body still needs no relocation slot.
; CHECK: @kept_llvmcall_body{{.*}}#[[KEPT_LLVMCALL_ATTRS:[0-9]+]]
define internal float @kept_llvmcall_body(float %0, float %1) alwaysinline "julia.llvmcall" {
  %3 = fadd fast float %0, %1
  ret float %3
}

; CHECK: @kept_llvmcall_caller{{.*}}#[[FASTMATH_TEST_ATTRS]]
define float @kept_llvmcall_caller(float %0) {
  %2 = call float @kept_llvmcall_body(float %0, float %0) noinline
  ret float %2
}

; CHECK: @plain_llvmcall_body{{.*}}#[[LLVMCALL_ATTRS]]
define internal float @plain_llvmcall_body(float %0) "julia.llvmcall" {
  ret float %0
}

define float @plain_llvmcall_caller(float %0) {
  %2 = call float @plain_llvmcall_body(float %0)
  %3 = fadd fast float %2, %0
  ret float %3
}

; COM: An alwaysinline attribute on the call makes @callsite_inliner
; COM: inherit @cloned's fast-math clone flag.
; CHECK: @callsite_inliner{{.*}}#[[FASTMATH_TEST_ATTRS]]
define noundef i32 @callsite_inliner(i32 noundef %0) {
  %2 = sitofp i32 %0 to float
  %3 = call float @cloned(float %2, float %2) alwaysinline
  %4 = fptosi float %3 to i32
  ret i32 %4
}

; COM: The noinline call keeps @inlined_kept callable. Mark the callee for
; COM: relocation and leave the caller out of the fast-math clone set.
; CHECK: @inlined_kept{{.*}}#[[INLINED_KEPT_ATTRS:[0-9]+]]
define internal float @inlined_kept(float %0, float %1) alwaysinline {
  %3 = fadd fast float %0, %1
  ret float %3
}

; CHECK: @inlined_kept_caller{{.*}}#[[BORING_ATTRS]]
define noundef i32 @inlined_kept_caller(i32 noundef %0) {
  %2 = sitofp i32 %0 to float
  %3 = call float @inlined_kept(float %2, float %2) noinline
  %4 = fptosi float %3 to i32
  ret i32 %4
}

; COM: The definition is noinline, but this call is alwaysinline.
; COM: Mark the caller for fast-math cloning too.
; CHECK: @noinline_def{{.*}}#[[NOINLINE_DEF_ATTRS:[0-9]+]]
define float @noinline_def(float %0, float %1) noinline {
  %3 = fadd fast float %0, %1
  ret float %3
}

; CHECK: @noinline_def_inliner{{.*}}#[[FASTMATH_TEST_ATTRS]]
define noundef i32 @noinline_def_inliner(i32 noundef %0) {
  %2 = sitofp i32 %0 to float
  %3 = call float @noinline_def(float %2, float %2) alwaysinline
  %4 = fptosi float %3 to i32
  ret i32 %4
}

; COM: A vector field in the return struct marks the function for SIMD cloning.
; CHECK: @simd_aggregate_test{{.*}}#[[SIMD_TEST_ATTRS]]
define { <4 x i32> } @simd_aggregate_test(ptr %0) {
  %2 = load { <4 x i32> }, ptr %0
  ret { <4 x i32> } %2
}

; COM: Note that these strings are hex-encoded bits of the target indices that will be cloned
; CHECK-DAG: attributes #[[BORING_ATTRS]] = { "julia.mv.clones"="2" }
; CHECK-DAG: attributes #[[FASTMATH_TEST_ATTRS]] = { "julia.mv.clones"="6" }
; CHECK-DAG: attributes #[[LOOP_TEST_ATTRS]] = { "julia.mv.clones"="1E" }
; CHECK-DAG: attributes #[[SIMD_TEST_ATTRS]] = { "julia.mv.clones"="12" }
; CHECK-DAG: attributes #[[SIMD_FASTMATH_TEST_ATTRS]] = { "julia.mv.clones"="16" }
; CHECK-DAG: attributes #[[FUNC_IN_GV_ATTRS]]
; CHECK-SAME: "julia.mv.clones"="2"
; CHECK-SAME: "julia.mv.fvar"
; CHECK-DAG: attributes #[[ALIASEE_ATTRS]]
; CHECK-SAME: "julia.mv.clones"="2"
; CHECK-SAME: "julia.mv.reloc"
; CHECK-DAG: attributes #[[CLONED_RELOC_ATTRS]]
; CHECK-SAME: "julia.mv.clones"="6"
; CHECK-SAME: "julia.mv.reloc"
; CHECK-DAG: attributes #[[INLINED_ATTRS]] = { alwaysinline "julia.mv.clones"="6" }
; CHECK-DAG: attributes #[[LLVMCALL_ATTRS]] = { "julia.llvmcall" "julia.mv.clones"="6" }
; CHECK-DAG: attributes #[[KEPT_LLVMCALL_ATTRS]] = { alwaysinline "julia.llvmcall" "julia.mv.clones"="6" }
; CHECK-DAG: attributes #[[INLINED_KEPT_ATTRS]] = { alwaysinline "julia.mv.clones"="6" "julia.mv.reloc" }
; CHECK-DAG: attributes #[[NOINLINE_DEF_ATTRS]] = { noinline "julia.mv.clones"="6" "julia.mv.reloc" }

; CHECK-LABEL: !llvm.module.flags

!llvm.module.flags = !{!0, !1, !2}

; CHECK-DAG: julia.mv.enable
; CHECK-DAG: julia.mv.skipcloning
; CHECK-DAG: julia.mv.specs
; CHECK-DAG: julia.mv.annotated
; CHECK-DAG: julia.mv.veccall

!0 = !{i32 1, !"julia.mv.enable", i32 1}
!1 = !{i32 1, !"julia.mv.skipcloning", i32 1}
!2 = !{i32 1, !"julia.mv.specs", !3}
!3 = !{!4, !5, !6, !7, !8}
!4 = !{!"cpubase", !"nofeatures", i32 0, i32 0}
!5 = !{!"cpucloneall", !"cloneall", i32 0, i32 1}
!6 = !{!"cpufastmath", !"fastmathclone", i32 0, i32 8}
!7 = !{!"cpuloop", !"loopclone", i32 0, i32 0}
!8 = !{!"cpusimd", !"simdclone", i32 0, i32 16}
!9 = !{!9}
