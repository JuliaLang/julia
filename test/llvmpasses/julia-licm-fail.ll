; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='JuliaLICM' -S %s | FileCheck %s --check-prefixes=CHECK,OPAQUE

; COM: This file contains functions that should not trigger allocations to be hoisted out of loops

@tag = external addrspace(10) global {}, align 16

; COM: Tests that an escape in a loop prevents hoisting of the allocation
; CHECK-LABEL: @julia_escape_alloc
define void @julia_escape_alloc(i1 %ret) {
top:
  %pgcstack = call {}*** @julia.get_pgcstack()
  %current_task = bitcast {}*** %pgcstack to {}**
; CHECK: br label %preheader
  br label %preheader
; CHECK: preheader:
preheader:
; CHECK-NOT: julia.gc_alloc_obj
; CHECK-NEXT: br label %loop
  br label %loop
; CHECK: loop:
loop:
; OPAQUE-NEXT: %alloc = call noalias nonnull ptr addrspace(10) @julia.gc_alloc_obj(ptr nonnull %current_task, i64 8, ptr addrspace(10) @tag)
  %alloc = call noalias nonnull {} addrspace(10)* @julia.gc_alloc_obj({}** nonnull %current_task, i64 8, {} addrspace(10)* @tag)
; OPAQUE-NEXT: %ignore = call ptr addrspace(10) @escape(ptr addrspace(10) %alloc)
  %ignore = call {} addrspace(10)* @escape({} addrspace(10)* %alloc)
  br i1 %ret, label %return, label %loop
return:
  ret void
}

; COM: Tests that addrescape in a loop prevents hoisting of the allocation
; CHECK-LABEL: @julia_addrescape_alloc
define void @julia_addrescape_alloc(i1 %ret) {
top:
  %pgcstack = call {}*** @julia.get_pgcstack()
  %current_task = bitcast {}*** %pgcstack to {}**
; CHECK: br label %preheader
  br label %preheader
; CHECK: preheader:
preheader:
; CHECK-NOT: julia.gc_alloc_obj
; CHECK-NEXT: br label %loop
  br label %loop
; CHECK: loop:
loop:
; OPAQUE-NEXT: %alloc = call noalias nonnull ptr addrspace(10) @julia.gc_alloc_obj(ptr nonnull %current_task, i64 8, ptr addrspace(10) @tag)
  %alloc = call noalias nonnull {} addrspace(10)* @julia.gc_alloc_obj({}** nonnull %current_task, i64 8, {} addrspace(10)* @tag)
; OPAQUE-NEXT: %cast = addrspacecast ptr addrspace(10) %alloc to ptr addrspace(11)
  %cast = addrspacecast {} addrspace(10)* %alloc to {} addrspace(11)*
; OPAQUE-NEXT: %ptr = call nonnull ptr @julia.pointer_from_objref(ptr addrspace(11) %cast)
  %ptr = call nonnull {}* @julia.pointer_from_objref({} addrspace(11)* %cast)
  br i1 %ret, label %return, label %loop
return:
  ret void
}

declare void @julia.object_write_barrier(ptr addrspace(10), ...)
declare void @julia.field_write_barrier.p11(ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...)
declare void @julia.cancellation_point()
declare void @safepoint_call()
declare void @readonly_call() memory(read)
declare void @narrowed_safepoint() memory(argmem: read) "julia.safepoint"

; COM: Do not hoist write barriers out of a loop containing a safepoint before the barrier.
; CHECK-LABEL: @no_hoist_wb_safepoint_before
; CHECK: preheader:
; CHECK-NOT: write_barrier
; CHECK-NEXT: br label %loop
; CHECK: loop:
; CHECK: call void @safepoint_call()
; CHECK: call void {{.*}}@julia.field_write_barrier.p11
define void @no_hoist_wb_safepoint_before(ptr addrspace(10) noundef nonnull %parent, ptr addrspace(10) noundef nonnull %child, i1 %done) {
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  br label %preheader
preheader:
  br label %loop
loop:
  call void @safepoint_call()
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; COM: Do not hoist write barriers even when the safepoint occurs after the barrier in the loop.
; CHECK-LABEL: @no_hoist_wb_safepoint_after
; CHECK: preheader:
; CHECK-NOT: write_barrier
; CHECK-NEXT: br label %loop
; CHECK: loop:
; CHECK: call void {{.*}}@julia.field_write_barrier.p11
; CHECK: call void @safepoint_call()
define void @no_hoist_wb_safepoint_after(ptr addrspace(10) noundef nonnull %parent, ptr addrspace(10) noundef nonnull %child, i1 %done) {
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  br label %preheader
preheader:
  br label %loop
loop:
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  call void @safepoint_call()
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; COM: Calls tagged "julia.safepoint" with narrowed memory effects block hoisting.
; CHECK-LABEL: @no_hoist_wb_safepoint_attr
; CHECK: preheader:
; CHECK-NOT: write_barrier
; CHECK-NEXT: br label %loop
; CHECK: loop:
; CHECK: call void {{.*}}@julia.object_write_barrier
define void @no_hoist_wb_safepoint_attr(ptr addrspace(10) noundef nonnull %parent, ptr addrspace(10) noundef nonnull %child, i1 %done) {
  br label %preheader
preheader:
  br label %loop
loop:
  call void @narrowed_safepoint()
  call void (ptr addrspace(10), ...) @julia.object_write_barrier(ptr addrspace(10) %parent, ptr addrspace(10) %child)
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; COM: GC transitions add safepoints even on readonly calls and must block hoisting.
; CHECK-LABEL: @no_hoist_wb_gc_transition
; CHECK: preheader:
; CHECK-NOT: write_barrier
; CHECK-NEXT: br label %loop
; CHECK: loop:
; CHECK: call void {{.*}}@julia.object_write_barrier
define void @no_hoist_wb_gc_transition(ptr addrspace(10) noundef nonnull %parent, ptr addrspace(10) noundef nonnull %child, ptr %ptls, i1 %done) {
  br label %preheader
preheader:
  br label %loop
loop:
  call void @readonly_call() [ "gc-transition"(ptr %ptls) ]
  call void (ptr addrspace(10), ...) @julia.object_write_barrier(ptr addrspace(10) %parent, ptr addrspace(10) %child)
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; COM: Cancellation points lower to safepoints and must block hoisting.
; CHECK-LABEL: @no_hoist_wb_cancellation_point
; CHECK: preheader:
; CHECK-NOT: write_barrier
; CHECK-NEXT: br label %loop
; CHECK: loop:
; CHECK: call void {{.*}}@julia.object_write_barrier
define void @no_hoist_wb_cancellation_point(ptr addrspace(10) noundef nonnull %parent, ptr addrspace(10) noundef nonnull %child, i1 %done) {
  br label %preheader
preheader:
  br label %loop
loop:
  call void @julia.cancellation_point()
  call void (ptr addrspace(10), ...) @julia.object_write_barrier(ptr addrspace(10) %parent, ptr addrspace(10) %child)
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; COM: Do not speculatively hoist a conditional write barrier when the parent may be null.
; CHECK-LABEL: @no_hoist_wb_nullable_parent
; CHECK: preheader:
; CHECK-NOT: write_barrier
; CHECK-NEXT: br label %loop
; CHECK: do_wb:
; CHECK: call void {{.*}}@julia.field_write_barrier.p11
define void @no_hoist_wb_nullable_parent(ptr addrspace(10) %parent, ptr addrspace(10) noundef nonnull %child, i1 %done) {
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  %ok = icmp ne ptr addrspace(10) %parent, null
  br label %preheader
preheader:
  br label %loop
loop:
  br i1 %ok, label %do_wb, label %latch
do_wb:
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  br label %latch
latch:
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; COM: Do not speculatively hoist a conditional write barrier when a child may be null.
; CHECK-LABEL: @no_hoist_wb_nullable_child
; CHECK: preheader:
; CHECK-NOT: write_barrier
; CHECK-NEXT: br label %loop
; CHECK: do_wb:
; CHECK: call void {{.*}}@julia.field_write_barrier.p11
define void @no_hoist_wb_nullable_child(ptr addrspace(10) noundef nonnull %parent, ptr addrspace(10) %child, i1 %done) {
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  %ok = icmp ne ptr addrspace(10) %child, null
  br label %preheader
preheader:
  br label %loop
loop:
  br i1 %ok, label %do_wb, label %latch
do_wb:
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  br label %latch
latch:
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; COM: Do not speculatively hoist a conditional write barrier when a child may be poison.
; CHECK-LABEL: @no_hoist_wb_poison_child
; CHECK: preheader:
; CHECK-NEXT: %child = phi ptr addrspace(10)
; CHECK-NEXT: br label %loop
; CHECK: do_wb:
; CHECK: call void {{.*}}@julia.field_write_barrier.p11
define void @no_hoist_wb_poison_child(ptr addrspace(10) noundef nonnull %parent, ptr addrspace(10) noundef nonnull %valid, i1 %flag, i1 %done) {
entry:
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  br i1 %flag, label %set, label %preheader
set:
  br label %preheader
preheader:
  %child = phi ptr addrspace(10) [ %valid, %set ], [ poison, %entry ]
  br label %loop
loop:
  br i1 %flag, label %do_wb, label %latch
do_wb:
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  br label %latch
latch:
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

declare {}*** @julia.get_pgcstack()

; Function Attrs: allocsize(1)
declare noalias nonnull {} addrspace(10)* @julia.gc_alloc_obj({}**, i64, {} addrspace(10)*) #1

; Function Attrs: argmemonly nofree nosync nounwind willreturn
declare void @llvm.lifetime.start.p0i8(i64 immarg, i8* nocapture) #2

; Function Attrs: argmemonly nofree nosync nounwind willreturn
declare void @llvm.lifetime.end.p0i8(i64 immarg, i8* nocapture) #2

; Function Attrs: inaccessiblemem_or_argmemonly
declare void @ijl_gc_queue_root({} addrspace(10)*) #3

declare noalias nonnull {} addrspace(10)* @ijl_gc_small_alloc(i8*, i32, i32, i8*)

declare noalias nonnull {} addrspace(10)* @ijl_gc_big_alloc(i8*, i64)

; COM: escape to make it easy to find
declare nonnull {} addrspace(10)* @escape({} addrspace(10)*)

; COM: addrescape function
declare nonnull {}* @julia.pointer_from_objref({} addrspace(11)*)

attributes #0 = { "probe-stack"="inline-asm" }
attributes #1 = { allocsize(1) }
attributes #2 = { argmemonly nofree nosync nounwind willreturn }
attributes #3 = { inaccessiblemem_or_argmemonly }

!llvm.module.flags = !{!0, !1}

!0 = !{i32 2, !"Dwarf Version", i32 4}
!1 = !{i32 2, !"Debug Info Version", i32 3}
