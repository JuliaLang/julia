; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -mtriple=aarch64-linux-gnu -passes='CPUFeatures,simplifycfg' -S %s | FileCheck %s
; REQUIRES: aarch64

target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-n32:64-S128"
target triple = "aarch64-linux-gnu"

declare i1 @julia.cpu.have_fma.f16()
declare half @with_fma_f16(half %0, half %1, half %2)
declare half @without_fma_f16(half %0, half %1, half %2)

; FEAT_FP16 (fullfp16) provides half-precision fmadd

; CHECK: @fma_f16_fullfp16
define half @fma_f16_fullfp16(half %0, half %1, half %2) #0 {
top:
  %3 = call i1 @julia.cpu.have_fma.f16()
  br i1 %3, label %L1, label %L2

; CHECK-NOT: @julia.cpu.have_fma
; CHECK: @with_fma_f16
L1:                                               ; preds = %top
  %4 = call half @with_fma_f16(half %0, half %1, half %2)
  ret half %4

L2:                                               ; preds = %top
  %5 = call half @without_fma_f16(half %0, half %1, half %2)
  ret half %5
}

; CHECK: @fma_f16_no_fullfp16
define half @fma_f16_no_fullfp16(half %0, half %1, half %2) #1 {
top:
  %3 = call i1 @julia.cpu.have_fma.f16()
  br i1 %3, label %L1, label %L2

; CHECK-NOT: @julia.cpu.have_fma
; CHECK: @without_fma_f16
L1:                                               ; preds = %top
  %4 = call half @with_fma_f16(half %0, half %1, half %2)
  ret half %4

L2:                                               ; preds = %top
  %5 = call half @without_fma_f16(half %0, half %1, half %2)
  ret half %5
}

attributes #0 = { "target-cpu"="generic" "target-features"="+neon,+fullfp16" }
attributes #1 = { "target-cpu"="generic" "target-features"="+neon,-fullfp16" }
