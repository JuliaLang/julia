; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(HideLoopsFromIRCE,irce)' -irce-skip-profitability-checks -S %s | FileCheck %s
; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(print<scalar-evolution>,HideLoopsFromIRCE,irce)' -irce-skip-profitability-checks -S %s 2>/dev/null | FileCheck %s

; IRCE makes a loop without the range check for the iterations in which it is known to
; succeed. It must not touch loops that the latch condition may not end, because the index can
; wrap around there.

declare void @use(i8)
declare void @throw_boundserror(i64)

; COM: For %n = 127, %i is 0, 2, ..., 126, -128, and then the range check fails.
; CHECK-LABEL: @signed_up
; CHECK-NOT: br i1 true
; CHECK: br i1 %inbounds, label %latch, label %fail
; CHECK-NOT: br i1 true
; CHECK: ret i8 2
define i8 @signed_up(i8 %n) {
top:
  %guard = icmp slt i8 0, %n
  br i1 %guard, label %loop, label %exit

loop:
  %i = phi i8 [ 0, %top ], [ %next, %latch ]
  call void @use(i8 %i)
  %next = add i8 %i, 2
  %offset = sub i8 %next, %n
  %inbounds = icmp slt i8 %offset, 2
  br i1 %inbounds, label %latch, label %fail

latch:
  %cond = icmp slt i8 %next, %n
  br i1 %cond, label %loop, label %exit

exit:
  ret i8 0

fail:
  ret i8 2
}

; COM: For %n = 5, %i is 5, 2, and then -1.
; CHECK-LABEL: @unsigned_down
; CHECK-NOT: br i1 true
; CHECK: br i1 %inbounds, label %latch, label %fail
; CHECK-NOT: br i1 true
; CHECK: unreachable
define void @unsigned_down(ptr %data, i64 %len, i64 %n) {
top:
  %guard = icmp ugt i64 %n, 1
  br i1 %guard, label %loop, label %exit

loop:
  %i = phi i64 [ %n, %top ], [ %next, %latch ]
  %k = phi i64 [ 0, %top ], [ %k.next, %latch ]
  %k.cond = icmp eq i64 %k, 1000
  br i1 %k.cond, label %exit, label %check

check:
  %idx = add i64 %i, -1
  %inbounds = icmp ult i64 %idx, %len
  br i1 %inbounds, label %latch, label %fail

latch:
  %ptr = getelementptr i64, ptr %data, i64 %idx
  store i64 0, ptr %ptr
  %next = add i64 %i, -3
  %k.next = add i64 %k, 1
  %cond = icmp ult i64 1, %next
  br i1 %cond, label %loop, label %exit

exit:
  ret void

fail:
  call void @throw_boundserror(i64 %i)
  unreachable
}

; COM: %i is 126 and then -127. Only this first step wraps around: %next is {-127,+,3} for SCEV,
; COM: which has "nsw" once `print<scalar-evolution>` ran.
; CHECK-LABEL: @first_step
; CHECK-NOT: br i1 true
; CHECK: br i1 %inbounds, label %latch, label %fail
; CHECK-NOT: br i1 true
; CHECK: ret i8 2
define i8 @first_step(i8 %n) {
top:
  %guard = icmp slt i8 126, %n
  br i1 %guard, label %loop, label %exit

loop:
  %i = phi i8 [ 126, %top ], [ %next, %latch ]
  %k = phi i8 [ 0, %top ], [ %k.next, %latch ]
  %k.cond = icmp eq i8 %k, 18
  br i1 %k.cond, label %exit, label %check

check:
  %inbounds = icmp sgt i8 %i, -1
  br i1 %inbounds, label %latch, label %fail

latch:
  %next = add i8 %i, 3
  %k.next = add i8 %k, 1
  %cond = icmp slt i8 %next, %n
  br i1 %cond, label %loop, label %exit

exit:
  ret i8 0

fail:
  ret i8 2
}

; COM: SCEV has an exit count for this latch, 19, which it got by running the loop. It ends
; COM: after %i has wrapped around.
; CHECK-LABEL: @constant_bounds
; CHECK-NOT: br i1 true
; CHECK: br i1 %inbounds, label %latch, label %fail
; CHECK-NOT: br i1 true
; CHECK: ret i32 1
define i32 @constant_bounds() {
top:
  br label %loop

loop:
  %i = phi i32 [ 0, %top ], [ %next, %latch ]
  %next = add i32 %i, 318767104
  %inbounds = icmp sgt i32 %i, -1
  br i1 %inbounds, label %latch, label %fail

latch:
  %cond = icmp slt i32 %next, 2013265920
  br i1 %cond, label %loop, label %exit

exit:
  ret i32 0

fail:
  ret i32 1
}

; COM: A step of 1 can't go past %n.
; CHECK-LABEL: @step_one
; CHECK: br i1 true, label %latch
define void @step_one(ptr %data, i64 %len, i64 %n) {
top:
  %guard = icmp slt i64 0, %n
  br i1 %guard, label %loop, label %exit

loop:
  %i = phi i64 [ 0, %top ], [ %next, %latch ]
  %inbounds = icmp ult i64 %i, %len
  br i1 %inbounds, label %latch, label %fail

latch:
  %ptr = getelementptr i64, ptr %data, i64 %i
  store i64 0, ptr %ptr
  %next = add i64 %i, 1
  %cond = icmp slt i64 %next, %n
  br i1 %cond, label %loop, label %exit

exit:
  ret void

fail:
  call void @throw_boundserror(i64 %i)
  unreachable
}

; COM: %n is small enough for a step of 2 past it.
; CHECK-LABEL: @small_bound
; CHECK: br i1 true, label %latch
define void @small_bound(ptr %data, i64 %len, ptr %n.ptr) {
top:
  %n = load i64, ptr %n.ptr, !range !0
  %guard = icmp slt i64 0, %n
  br i1 %guard, label %loop, label %exit

loop:
  %i = phi i64 [ 0, %top ], [ %next, %latch ]
  %inbounds = icmp ult i64 %i, %len
  br i1 %inbounds, label %latch, label %fail

latch:
  %ptr = getelementptr i64, ptr %data, i64 %i
  store i64 0, ptr %ptr
  %next = add i64 %i, 2
  %cond = icmp slt i64 %next, %n
  br i1 %cond, label %loop, label %exit

exit:
  ret void

fail:
  call void @throw_boundserror(i64 %i)
  unreachable
}

; COM: The same, but the program checks %n itself.
; CHECK-LABEL: @checked_bound
; CHECK: br i1 true, label %latch
define void @checked_bound(ptr %data, i64 %len, i64 %n) {
top:
  %small = icmp slt i64 %n, 1000000000
  br i1 %small, label %top2, label %exit

top2:
  %guard = icmp slt i64 0, %n
  br i1 %guard, label %loop, label %exit

loop:
  %i = phi i64 [ 0, %top2 ], [ %next, %latch ]
  %k = phi i64 [ 0, %top2 ], [ %k.next, %latch ]
  %k.cond = icmp eq i64 %k, 1000
  br i1 %k.cond, label %exit, label %check

check:
  %inbounds = icmp ult i64 %i, %len
  br i1 %inbounds, label %latch, label %fail

latch:
  %ptr = getelementptr i64, ptr %data, i64 %i
  store i64 0, ptr %ptr
  %next = add i64 %i, 2
  %k.next = add i64 %k, 1
  %cond = icmp slt i64 %next, %n
  br i1 %cond, label %loop, label %exit

exit:
  ret void

fail:
  call void @throw_boundserror(i64 %i)
  unreachable
}

!0 = !{i64 0, i64 9223372036854775806}
