; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='UnifyLoopAddrspaces' -S %s | FileCheck %s
; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='UnifyLoopAddrspaces,loop-vectorize,GCInvariantVerifier' -force-vector-width=4 -force-vector-interleave=1 -S %s | FileCheck %s --check-prefix=VEC --implicit-check-not=ptrto

target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-f80:128-n8:16:32:64-S128-ni:10:11:12:13"

; The check for an overlap has to compare pointers, which are uses of the object, and not integers.

define void @load_untracked(ptr addrspace(13) %a, ptr %p, i64 %n) {
; CHECK-LABEL: @load_untracked
; CHECK: top:
; CHECK-NEXT: [[P:%.*]] = addrspacecast ptr %p to ptr addrspace(13)
; CHECK: %src = getelementptr inbounds i64, ptr addrspace(13) [[P]], i64 %i
; CHECK-NEXT: load i64, ptr addrspace(13) %src, align 1
; CHECK: store i64 %v, ptr addrspace(13) %dst, align 8
; VEC-LABEL: @load_untracked
; VEC: vector.memcheck:
; VEC: icmp ult ptr addrspace(13) %a,
; VEC: load <4 x i64>
top:
  br label %loop

loop:
  %i = phi i64 [ 0, %top ], [ %next, %loop ]
  %src = getelementptr inbounds i64, ptr %p, i64 %i
  %v = load i64, ptr %src, align 1
  %dst = getelementptr inbounds i64, ptr addrspace(13) %a, i64 %i
  store i64 %v, ptr addrspace(13) %dst, align 8
  %next = add nuw nsw i64 %i, 1
  %done = icmp eq i64 %next, %n
  br i1 %done, label %exit, label %loop

exit:
  ret void
}

; Other uses of the address keep the untracked pointer
define i1 @store_untracked(ptr addrspace(13) %a, ptr %p, ptr %end, i64 %n) {
; CHECK-LABEL: @store_untracked
; CHECK: [[P:%.*]] = addrspacecast ptr %p to ptr addrspace(13)
; CHECK: %base = getelementptr inbounds i64, ptr addrspace(13) [[P]], i64 %i
; CHECK-NEXT: [[BASE:%.*]] = getelementptr inbounds i64, ptr %p, i64 %i
; CHECK-NEXT: %dst = getelementptr inbounds i8, ptr addrspace(13) %base, i64 8
; CHECK-NEXT: [[DST:%.*]] = getelementptr inbounds i8, ptr [[BASE]], i64 8
; CHECK-NEXT: store i64 %v, ptr addrspace(13) %dst, align 1
; CHECK-NEXT: icmp eq ptr [[DST]], %end
; VEC-LABEL: @store_untracked
; VEC: vector.memcheck:
; VEC: icmp ult ptr addrspace(13)
; VEC: store <4 x i64>
top:
  br label %loop

loop:
  %i = phi i64 [ 0, %top ], [ %next, %loop ]
  %src = getelementptr inbounds i64, ptr addrspace(13) %a, i64 %i
  %v = load i64, ptr addrspace(13) %src, align 8
  %base = getelementptr inbounds i64, ptr %p, i64 %i
  %dst = getelementptr inbounds i8, ptr %base, i64 8
  store i64 %v, ptr %dst, align 1
  %last = icmp eq ptr %dst, %end
  %next = add nuw nsw i64 %i, 1
  %done = icmp eq i64 %next, %n
  br i1 %done, label %exit, label %loop

exit:
  %r = phi i1 [ %last, %loop ]
  ret i1 %r
}

; LLVM still has to know the distance between %p and %p1, or it would compare them
define void @offset(ptr addrspace(13) %a, ptr %p, i64 %n) {
; CHECK-LABEL: @offset
; CHECK: [[P:%.*]] = addrspacecast ptr %p to ptr addrspace(13)
; CHECK: %p1 = getelementptr inbounds i8, ptr addrspace(13) [[P]], i64 8
; CHECK-NOT: addrspacecast
; VEC-LABEL: @offset
; VEC-COUNT-2: icmp ult ptr addrspace(13)
; VEC-NOT: icmp ult ptr
; VEC: store <4 x i64>
top:
  %p1 = getelementptr inbounds i8, ptr %p, i64 8
  br label %loop

loop:
  %i = phi i64 [ 0, %top ], [ %next, %loop ]
  %srca = getelementptr inbounds i64, ptr addrspace(13) %a, i64 %i
  %va = load i64, ptr addrspace(13) %srca, align 8
  %src = getelementptr inbounds i64, ptr %p1, i64 %i
  %vp = load i64, ptr %src, align 1
  %v = add i64 %va, %vp
  %dst = getelementptr inbounds i64, ptr %p, i64 %i
  store i64 %v, ptr %dst, align 1
  %next = add nuw nsw i64 %i, 1
  %done = icmp eq i64 %next, %n
  br i1 %done, label %exit, label %loop

exit:
  ret void
}

define void @derived(ptr addrspace(11) %a, ptr %p, i64 %n) {
; CHECK-LABEL: @derived
; CHECK: addrspacecast ptr %p to ptr addrspace(11)
; CHECK: store i64 %v, ptr addrspace(11)
; VEC-LABEL: @derived
; VEC: icmp ult ptr addrspace(11)
; VEC: store <4 x i64>
top:
  br label %loop

loop:
  %i = phi i64 [ 0, %top ], [ %next, %loop ]
  %src = getelementptr inbounds i64, ptr addrspace(11) %a, i64 %i
  %v = load i64, ptr addrspace(11) %src, align 8
  %dst = getelementptr inbounds i64, ptr %p, i64 %i
  store i64 %v, ptr %dst, align 1
  %next = add nuw nsw i64 %i, 1
  %done = icmp eq i64 %next, %n
  br i1 %done, label %exit, label %loop

exit:
  ret void
}

; The array in address space 13 doesn't need a check
define void @derived_and_loaded(ptr addrspace(13) noalias %b, ptr addrspace(11) %a, ptr %p, i64 %n) {
; CHECK-LABEL: @derived_and_loaded
; CHECK: addrspacecast ptr %p to ptr addrspace(11)
; CHECK: store i64 %v, ptr addrspace(11)
; VEC-LABEL: @derived_and_loaded
; VEC: icmp ult ptr addrspace(11)
; VEC: store <4 x i64>
top:
  br label %loop

loop:
  %i = phi i64 [ 0, %top ], [ %next, %loop ]
  %srca = getelementptr inbounds i64, ptr addrspace(11) %a, i64 %i
  %va = load i64, ptr addrspace(11) %srca, align 8
  %srcb = getelementptr inbounds i64, ptr addrspace(13) %b, i64 %i
  %vb = load i64, ptr addrspace(13) %srcb, align 8
  %v = add i64 %va, %vb
  %dst = getelementptr inbounds i64, ptr %p, i64 %i
  store i64 %v, ptr %dst, align 1
  %next = add nuw nsw i64 %i, 1
  %done = icmp eq i64 %next, %n
  br i1 %done, label %exit, label %loop

exit:
  ret void
}

; Nothing to do if the untracked memory only has to be checked against itself
define void @separate(ptr addrspace(13) %a, ptr addrspace(13) %b, ptr %p, ptr %q, i64 %n) {
; CHECK-LABEL: @separate
; CHECK-NOT: addrspacecast
; CHECK: load i64, ptr %srcp
; VEC-LABEL: @separate
; VEC-DAG: icmp ult ptr addrspace(13)
; VEC-DAG: icmp ult ptr %p
; VEC: store <4 x i64>
top:
  br label %loop

loop:
  %i = phi i64 [ 0, %top ], [ %next, %loop ]
  %srca = getelementptr inbounds i64, ptr addrspace(13) %a, i64 %i
  %va = load i64, ptr addrspace(13) %srca, align 8, !tbaa !1
  %dstb = getelementptr inbounds i64, ptr addrspace(13) %b, i64 %i
  store i64 %va, ptr addrspace(13) %dstb, align 8, !tbaa !1
  %srcp = getelementptr inbounds i64, ptr %p, i64 %i
  %vp = load i64, ptr %srcp, align 1, !tbaa !2
  %dstq = getelementptr inbounds i64, ptr %q, i64 %i
  store i64 %vp, ptr %dstq, align 1, !tbaa !2
  %next = add nuw nsw i64 %i, 1
  %done = icmp eq i64 %next, %n
  br i1 %done, label %exit, label %loop

exit:
  ret void
}

; An object that is loaded through the untracked pointer needs a root of its own. With an
; address in the address space of a GC object, LateLowerGCFrame would do without.
define ptr addrspace(10) @load_object(ptr addrspace(13) %a, ptr %p, i64 %n) {
; CHECK-LABEL: @load_object
; CHECK-NOT: addrspacecast
; CHECK: load ptr addrspace(10), ptr %src
top:
  br label %loop

loop:
  %i = phi i64 [ 0, %top ], [ %next, %loop ]
  %src = getelementptr inbounds i64, ptr %p, i64 %i
  %v = load ptr addrspace(10), ptr %src, align 8, !invariant.load !0
  %dst = getelementptr inbounds i64, ptr addrspace(13) %a, i64 %i
  store i64 %i, ptr addrspace(13) %dst, align 8
  %next = add nuw nsw i64 %i, 1
  %done = icmp eq i64 %next, %n
  br i1 %done, label %exit, label %loop

exit:
  ret ptr addrspace(10) %v
}

; The pointer advances in the loop
define ptr @advancing(ptr addrspace(13) %a, ptr %p, i64 %n) {
; CHECK-LABEL: @advancing
; CHECK: top:
; CHECK-NEXT: [[P:%.*]] = addrspacecast ptr %p to ptr addrspace(13)
; CHECK: %q = phi ptr addrspace(13) [ [[P]], %top ], [ %qnext, %loop ]
; CHECK-NOT: phi ptr
; CHECK: load i64, ptr addrspace(13) %q
; CHECK: %qnext = getelementptr inbounds i8, ptr addrspace(13) %q, i64 8
; CHECK-NOT: getelementptr
; VEC-LABEL: @advancing
; VEC: icmp ult ptr addrspace(13)
; VEC: load <4 x i64>
top:
  br label %loop

loop:
  %i = phi i64 [ 0, %top ], [ %next, %loop ]
  %q = phi ptr [ %p, %top ], [ %qnext, %loop ]
  %v = load i64, ptr %q, align 1
  %dst = getelementptr inbounds i64, ptr addrspace(13) %a, i64 %i
  store i64 %v, ptr addrspace(13) %dst, align 8
  %qnext = getelementptr inbounds i8, ptr %q, i64 8
  %next = add nuw nsw i64 %i, 1
  %done = icmp eq i64 %next, %n
  br i1 %done, label %exit, label %loop

exit:
  ret ptr %p
}

define void @select(ptr addrspace(13) %a, ptr %p, ptr %q, i64 %n) {
; CHECK-LABEL: @select
; CHECK-COUNT-2: addrspacecast
; CHECK: %pq = select i1 %first, ptr addrspace(13)
; CHECK-NOT: ptr %
; VEC-LABEL: @select
; VEC-COUNT-4: icmp ult ptr addrspace(13)
; VEC: store <4 x i64>
top:
  br label %loop

loop:
  %i = phi i64 [ 0, %top ], [ %next, %loop ]
  %first = icmp ult i64 %i, 100
  %pq = select i1 %first, ptr %p, ptr %q
  %src = getelementptr inbounds i64, ptr %pq, i64 %i
  %v = load i64, ptr %src, align 1
  %dst = getelementptr inbounds i64, ptr addrspace(13) %a, i64 %i
  store i64 %v, ptr addrspace(13) %dst, align 8
  %next = add nuw nsw i64 %i, 1
  %done = icmp eq i64 %next, %n
  br i1 %done, label %exit, label %loop

exit:
  ret void
}

; It takes a cast of all untracked pointers, but one is loaded in the loop
define void @indirect(ptr addrspace(13) %a, ptr %p, ptr %q, i64 %n) {
; CHECK-LABEL: @indirect
; CHECK-NOT: addrspacecast
; CHECK: load ptr, ptr %src
top:
  br label %loop

loop:
  %i = phi i64 [ 0, %top ], [ %next, %loop ]
  %src = getelementptr inbounds ptr, ptr %p, i64 %i
  %ptr = load ptr, ptr %src, align 8
  %v = load i64, ptr %ptr, align 1
  %dst = getelementptr inbounds i64, ptr addrspace(13) %a, i64 %i
  store i64 %v, ptr addrspace(13) %dst, align 8
  %next = add nuw nsw i64 %i, 1
  %done = icmp eq i64 %next, %n
  br i1 %done, label %exit, label %loop

exit:
  ret void
}

; A loop that can't be vectorized anyway is left alone
define void @call(ptr addrspace(13) %a, ptr %p, i64 %n) {
; CHECK-LABEL: @call
; CHECK-NOT: addrspacecast
; CHECK: load i64, ptr %src
top:
  br label %loop

loop:
  %i = phi i64 [ 0, %top ], [ %next, %loop ]
  %src = getelementptr inbounds i64, ptr %p, i64 %i
  %v = load i64, ptr %src, align 1
  %dst = getelementptr inbounds i64, ptr addrspace(13) %a, i64 %i
  store i64 %v, ptr addrspace(13) %dst, align 8
  call void @f()
  %next = add nuw nsw i64 %i, 1
  %done = icmp eq i64 %next, %n
  br i1 %done, label %exit, label %loop

exit:
  ret void
}

; LoopVectorize first merges the two latches, and must not see an older analysis of the loop
define void @two_latches(ptr addrspace(13) noalias %a, ptr %p, i64 %n, i1 %c) {
; VEC-LABEL: @two_latches
; VEC: store <4 x i64>
top:
  br label %loop

loop:
  %i = phi i64 [ 0, %top ], [ %next, %latch1 ], [ %next, %latch2 ]
  %src = getelementptr inbounds i64, ptr %p, i64 %i
  %v = load i64, ptr %src, align 1
  %dst = getelementptr inbounds i64, ptr addrspace(13) %a, i64 %i
  store i64 %v, ptr addrspace(13) %dst, align 8
  %next = add nuw nsw i64 %i, 1
  %done = icmp eq i64 %next, %n
  br i1 %done, label %exit, label %latch1

latch1:
  br i1 %c, label %latch2, label %loop

latch2:
  br label %loop

exit:
  ret void
}

declare void @f()

!0 = !{}
!1 = !{!3, !3, i64 0}
!2 = !{!4, !4, i64 0}
!3 = !{!"array", !5, i64 0}
!4 = !{!"data", !5, i64 0}
!5 = !{!"root"}
