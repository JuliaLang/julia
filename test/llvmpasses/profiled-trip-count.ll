; This file is a part of Julia. License is MIT: https://julialang.org/license

; REQUIRES: x86_64
; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes="julia<level=2>" -S %s | FileCheck %s

; A profile with short loops does not prevent vectorization.

target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-f80:128-n8:16:32:64-S128-ni:10:11:12:13"
target triple = "x86_64-unknown-linux-gnu"

; CHECK-LABEL: @short_loops_in_profile(
; CHECK: fadd <{{[0-9]+}} x double>
define void @short_loops_in_profile(ptr noalias %a, ptr noalias %b, i64 %n) !prof !0 {
top:
  br label %loop
loop:
  %i = phi i64 [0, %top], [%nexti, %loop]
  %aptr = getelementptr double, ptr %a, i64 %i
  %bptr = getelementptr double, ptr %b, i64 %i
  %aval = load double, ptr %aptr
  %bval = load double, ptr %bptr
  %cval = fadd double %aval, %bval
  store double %cval, ptr %aptr
  %nexti = add nuw nsw i64 %i, 1
  %done = icmp eq i64 %nexti, %n
  br i1 %done, label %exit, label %loop, !prof !1
exit:
  ret void
}

!0 = !{!"function_entry_count", i64 100}
!1 = !{!"branch_weights", i32 100, i32 100}
