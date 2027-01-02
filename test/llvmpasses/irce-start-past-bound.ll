; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(HideLoopsFromIRCE,irce)' -irce-skip-profitability-checks -S %s | FileCheck %s

; The loops leave when %next > %n, and IRCE takes %n for the last value of %i. It must not touch
; them if %i can start past %n.

; COM: %i < 21 is known up to %n, but not for a start of %n + 6 = 21.
; CHECK-LABEL: @start_past_bound
; CHECK-NOT: br i1 true
; CHECK: br i1 %inbounds, label %latch, label %fail
; CHECK-NOT: br i1 true
; CHECK: ret i64 -1
define i64 @start_past_bound(ptr %data, i64 %start, i64 %m) {
top:
  %n = and i64 %m, 15
  %n.7 = add nuw nsw i64 %n, 7
  %guard = icmp ult i64 %start, %n.7
  br i1 %guard, label %loop, label %exit

loop:
  %i = phi i64 [ %start, %top ], [ %next, %latch ]
  %inbounds = icmp ult i64 %i, 21
  br i1 %inbounds, label %latch, label %fail

latch:
  %ptr = getelementptr i64, ptr %data, i64 %i
  store i64 0, ptr %ptr
  %next = add i64 %i, 7
  %cond = icmp ugt i64 %next, %n
  br i1 %cond, label %exit, label %loop

exit:
  ret i64 0

fail:
  ret i64 -1
}

; COM: The guard rules out a start past %n.
; CHECK-LABEL: @start_within_bound
; CHECK: br i1 true, label %latch
define i64 @start_within_bound(ptr %data, i64 %start, i64 %m) {
top:
  %n = and i64 %m, 15
  %guard = icmp ule i64 %start, %n
  br i1 %guard, label %loop, label %exit

loop:
  %i = phi i64 [ %start, %top ], [ %next, %latch ]
  %inbounds = icmp ult i64 %i, 21
  br i1 %inbounds, label %latch, label %fail

latch:
  %ptr = getelementptr i64, ptr %data, i64 %i
  store i64 0, ptr %ptr
  %next = add i64 %i, 7
  %cond = icmp ugt i64 %next, %n
  br i1 %cond, label %exit, label %loop

exit:
  ret i64 0

fail:
  ret i64 -1
}
