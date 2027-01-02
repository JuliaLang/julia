; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='julia<level=2>' -S %s | FileCheck %s
; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='julia<level=1>' -S %s | FileCheck %s

; A function that calls `setjmp` keeps %value and its changed copy apart: when @callee throws,
; the loop starts over with %value. MemCpyOpt would merge the two, because by the CFG no path
; leads from the changes of %copy to a use of %value.

declare i32 @__sigsetjmp(ptr, i32) returns_twice
declare void @init(ptr nocapture writeonly) nounwind
declare void @change(ptr nocapture) nounwind
declare void @callee()
declare i64 @result(ptr nocapture readonly) nounwind
declare void @llvm.memcpy.p0.p0.i64(ptr noalias nocapture writeonly, ptr noalias nocapture readonly, i64, i1 immarg)

; CHECK-LABEL: @retry(
; CHECK: %value = alloca [9 x i64]
; CHECK: %copy = alloca [9 x i64]
; CHECK: call void @init(ptr {{.*}}%value)
; CHECK: call void @llvm.memcpy{{.*}}(ptr {{.*}}%copy, ptr {{.*}}%value,
; CHECK: call void @change(ptr {{.*}}%copy)
define i64 @retry(ptr %buf) {
top:
  %value = alloca [9 x i64], align 8
  %copy = alloca [9 x i64], align 8
  call void @init(ptr %value)
  br label %loop

loop:
  %sj = call i32 @__sigsetjmp(ptr %buf, i32 0) returns_twice
  %first = icmp eq i32 %sj, 0
  br i1 %first, label %body, label %loop

body:
  call void @llvm.memcpy.p0.p0.i64(ptr align 8 %copy, ptr align 8 %value, i64 72, i1 false)
  call void @change(ptr %copy)
  call void @callee()
  %r = call i64 @result(ptr %copy)
  ret i64 %r
}

; CHECK-LABEL: @no_setjmp(
; CHECK: alloca [9 x i64]
; CHECK-NOT: alloca
; CHECK: ret i64
define i64 @no_setjmp() {
top:
  %value = alloca [9 x i64], align 8
  %copy = alloca [9 x i64], align 8
  call void @init(ptr %value)
  call void @llvm.memcpy.p0.p0.i64(ptr align 8 %copy, ptr align 8 %value, i64 72, i1 false)
  call void @change(ptr %copy)
  call void @callee()
  %r = call i64 @result(ptr %copy)
  ret i64 %r
}
