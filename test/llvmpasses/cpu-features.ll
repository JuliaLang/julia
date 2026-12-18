; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='CPUFeatures,simplifycfg' -S %s | FileCheck %s
; REQUIRES: x86_64
target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-f80:128-n8:16:32:64-S128-ni:10:11:12:13"
target triple = "x86_64-linux-gnu"

declare i1 @julia.cpu.have_fma.f64()
declare i1 @julia.cpu.have_fma.f16()
declare half @with_fma_f16(half %0, half %1, half %2)
declare half @without_fma_f16(half %0, half %1, half %2)
declare double @with_fma(double %0, double %1, double %2)
declare double @without_fma(double %0, double %1, double %2)

; CHECK: @fma1
define double @fma1(double %0, double %1, double %2) #0 {
top:
  %3 = call i1 @julia.cpu.have_fma.f64()
  br i1 %3, label %L1, label %L2

; CHECK-NOT: @julia.cpu.have_fma
; CHECK: @with_fma
L1:                                               ; preds = %top
  %4 = call double @with_fma(double %0, double %1, double %2)
  ret double %4

L2:                                               ; preds = %top
  %5 = call double @without_fma(double %0, double %1, double %2)
  ret double %5
}

; CHECK: @fma2
define double @fma2(double %0, double %1, double %2) #1 {
top:
  %3 = call i1 @julia.cpu.have_fma.f64()
  br i1 %3, label %L1, label %L2

; CHECK-NOT: @julia.cpu.have_fma
; CHECK: @without_fma
L1:                                               ; preds = %top
  %4 = call double @with_fma(double %0, double %1, double %2)
  ret double %4

L2:                                               ; preds = %top
  %5 = call double @without_fma(double %0, double %1, double %2)
  ret double %5
}

; AVX512-FP16 provides vfmadd*ph; plain FMA3 only covers single and double precision

; CHECK: @fma_f16_avx512fp16
define half @fma_f16_avx512fp16(half %0, half %1, half %2) #2 {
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

; CHECK: @fma_f16_fma3
define half @fma_f16_fma3(half %0, half %1, half %2) #0 {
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

attributes #0 = { "target-features"="+fma" }
attributes #1 = { "target-features"="-fma" }
attributes #2 = { "target-features"="+fma,+avx512fp16" }
