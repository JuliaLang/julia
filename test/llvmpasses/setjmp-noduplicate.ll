; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='julia<level=2>' -S %s | FileCheck %s
; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='julia<level=3>' -S %s | FileCheck %s

; When a loop around a `setjmp` is rotated, there is a second call at its end. Then %body computes
; %p for the next round, although %handler still needs the old value if @callee throws. The phi
; must stay in front of the only `setjmp`.

declare i32 @__sigsetjmp(ptr, i32) returns_twice
declare double @callee(i64)

; CHECK-LABEL: @marked(
; CHECK-NOT: call i32 @__sigsetjmp
; CHECK: %p = phi double
; CHECK: call i32 @__sigsetjmp
; CHECK-NOT: call i32 @__sigsetjmp
; CHECK: [ %p, %loop ]
; CHECK-NOT: call i32 @__sigsetjmp
; CHECK: ret double
define double @marked(ptr %buf, i64 %n, double %q0) {
top:
  br label %loop

loop:
  %i = phi i64 [ 1, %top ], [ %i1, %next ]
  %p = phi double [ 0.0, %top ], [ %q, %next ]
  %q = phi double [ %q0, %top ], [ %m, %next ]
  %sj = call i32 @__sigsetjmp(ptr %buf, i32 0) returns_twice noduplicate
  %first = icmp eq i32 %sj, 0
  br i1 %first, label %body, label %handler

body:
  %m = call double @callee(i64 %i)
  %last = icmp eq i64 %i, %n
  br i1 %last, label %done, label %next

next:
  %i1 = add i64 %i, 1
  br label %loop

handler:
  ret double %p

done:
  ret double %m
}

; Without the attribute there are two calls. If this fails because LLVM has learned not to
; duplicate a call that returns twice, the attribute is no longer needed.
; CHECK-LABEL: @unmarked(
; CHECK: call i32 @__sigsetjmp
; CHECK: call i32 @__sigsetjmp
; CHECK: }
define double @unmarked(ptr %buf, i64 %n, double %q0) {
top:
  br label %loop

loop:
  %i = phi i64 [ 1, %top ], [ %i1, %next ]
  %p = phi double [ 0.0, %top ], [ %q, %next ]
  %q = phi double [ %q0, %top ], [ %m, %next ]
  %sj = call i32 @__sigsetjmp(ptr %buf, i32 0) returns_twice
  %first = icmp eq i32 %sj, 0
  br i1 %first, label %body, label %handler

body:
  %m = call double @callee(i64 %i)
  %last = icmp eq i64 %i, %n
  br i1 %last, label %done, label %next

next:
  %i1 = add i64 %i, 1
  br label %loop

handler:
  ret double %p

done:
  ret double %m
}
