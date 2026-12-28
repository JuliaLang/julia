; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='JuliaLICM' -S %s | FileCheck %s --check-prefixes=CHECK,OPAQUE
; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(loop-mssa(JuliaLICM)),verify' -verify-memoryssa -S %s | FileCheck %s --check-prefixes=CHECK,OPAQUE

@tag = external addrspace(10) global {}, align 16

declare void @julia.object_write_barrier({} addrspace(10)*, ...)
declare void @julia.field_write_barrier.p11({} addrspace(10)*, {} addrspace(11)*, {} addrspace(10)*, ...)
declare void @julia.field_write_barrier.p13({} addrspace(10)*, {} addrspace(13)*, {} addrspace(10)*, ...)
declare {} addrspace(13)* @julia.gc_loaded({} addrspace(10)*, i8*)

declare {}*** @julia.get_pgcstack()

declare token @llvm.julia.gc_preserve_begin(...)

declare void @llvm.julia.gc_preserve_end(token)

declare void @use({} addrspace(10)*)

; COM: check basic preserve hoist/sink functionality
; CHECK-LABEL: @hoist_sink_preserves
define void @hoist_sink_preserves({} addrspace(10)* %obj, i1 %ret) {
top:
  %pgcstack = call {}*** @julia.get_pgcstack()
  %current_task = bitcast {}*** %pgcstack to {}**
; CHECK: br label %preheader
  br label %preheader
; CHECK: preheader:
preheader:
; CHECK-NEXT: %preserve_token = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %obj) [[NODUP:#[0-9]+]]
; CHECK-NEXT: br label %loop
  br label %loop
; CHECK: loop:
loop:
; CHECK-NOT: call token (...) @llvm.julia.gc_preserve_begin
  %preserve_token = call token (...) @llvm.julia.gc_preserve_begin({} addrspace(10)* %obj)
; CHECK-NOT: call void @llvm.julia.gc_preserve_end
  call void @llvm.julia.gc_preserve_end(token %preserve_token)
; CHECK-NEXT: br i1 %ret
  br i1 %ret, label %return, label %loop
; CHECK: return:
return:
; CHECK-NEXT: call void @llvm.julia.gc_preserve_end(token %preserve_token)
; CHECK-NEXT: ret void
  ret void
}

; COM: check sink functionality when there are multiple loop exit blocks
; CHECK-LABEL: @hoist_multisink_preserves
define void @hoist_multisink_preserves({} addrspace(10)* %obj, i1 %ret) {
top:
  %pgcstack = call {}*** @julia.get_pgcstack()
  %current_task = bitcast {}*** %pgcstack to {}**
; CHECK: br label %preheader
  br label %preheader
; CHECK: preheader:
preheader:
; CHECK-NEXT: %preserve_token = call token (...) @llvm.julia.gc_preserve_begin
; CHECK-NEXT: br label %loop
  br label %loop
; CHECK: loop:
loop:
; CHECK-NOT: call token (...) @llvm.julia.gc_preserve_begin
  %preserve_token = call token (...) @llvm.julia.gc_preserve_begin({} addrspace(10)* %obj)
; CHECK-NOT: call void @llvm.julia.gc_preserve_end
  call void @llvm.julia.gc_preserve_end(token %preserve_token)
; CHECK-NEXT: br i1 %ret
  br i1 %ret, label %return, label %loop2
; CHECK: loop2:
loop2:
; CHECK-NEXT: br i1 %ret
  br i1 %ret, label %return2, label %loop
; CHECK: return:
return:
; CHECK-NEXT: call void @llvm.julia.gc_preserve_end(token %preserve_token)
; CHECK-NEXT: ret void
  ret void
; CHECK: return2:
return2:
; CHECK-NEXT: call void @llvm.julia.gc_preserve_end(token %preserve_token)
; CHECK-NEXT: ret void
  ret void
}

; COM: a loop-varying slot must not block hoisting; the hoisted barrier becomes an object barrier
; CHECK-LABEL: @hoist_write_barrier_varying_slot
define void @hoist_write_barrier_varying_slot({} addrspace(10)* %obj, {} addrspace(10)* %child, i1 %ret) {
top:
  %pgcstack = call {}*** @julia.get_pgcstack()
  %derived = addrspacecast {} addrspace(10)* %obj to {} addrspace(11)*
; CHECK: br label %preheader
  br label %preheader
; CHECK: preheader:
preheader:
; CHECK-NEXT: call void {{.*}}@julia.object_write_barrier(ptr addrspace(10) %obj, ptr addrspace(10) %child)
; CHECK-NEXT: br label %loop
  br label %loop
; CHECK: loop:
loop:
; CHECK-NOT: write_barrier
  %i = phi i64 [ 0, %preheader ], [ %inext, %loop ]
  %slot = getelementptr inbounds {} addrspace(10)*, {} addrspace(11)* %derived, i64 %i
  call void ({} addrspace(10)*, {} addrspace(11)*, {} addrspace(10)*, ...) @julia.field_write_barrier.p11({} addrspace(10)* %obj, {} addrspace(11)* %slot, {} addrspace(10)* %child)
  %inext = add i64 %i, 1
  br i1 %ret, label %return, label %loop
return:
; CHECK: ret void
  ret void
}

; COM: Loaded slots into Memory data hoist the same way
; CHECK-LABEL: @hoist_write_barrier_varying_slot_loaded
define void @hoist_write_barrier_varying_slot_loaded({} addrspace(10)* %obj, {} addrspace(10)* %child, i8* %data, i1 %ret) {
top:
  %pgcstack = call {}*** @julia.get_pgcstack()
  %ldata = call {} addrspace(13)* @julia.gc_loaded({} addrspace(10)* %obj, i8* %data)
; CHECK: br label %preheader
  br label %preheader
; CHECK: preheader:
preheader:
; CHECK-NEXT: call void {{.*}}@julia.object_write_barrier(ptr addrspace(10) %obj, ptr addrspace(10) %child)
; CHECK-NEXT: br label %loop
  br label %loop
; CHECK: loop:
loop:
; CHECK-NOT: write_barrier
  %i = phi i64 [ 0, %preheader ], [ %inext, %loop ]
  %slot = getelementptr inbounds {} addrspace(10)*, {} addrspace(13)* %ldata, i64 %i
  call void ({} addrspace(10)*, {} addrspace(13)*, {} addrspace(10)*, ...) @julia.field_write_barrier.p13({} addrspace(10)* %obj, {} addrspace(13)* %slot, {} addrspace(10)* %child)
  %inext = add i64 %i, 1
  br i1 %ret, label %return, label %loop
return:
; CHECK: ret void
  ret void
}

; COM: a multi-pair field barrier with varying slots demotes to one object barrier
; COM: carrying all of its children
; CHECK-LABEL: @hoist_write_barrier_varying_slot_pairs
define void @hoist_write_barrier_varying_slot_pairs({} addrspace(10)* %obj, {} addrspace(10)* %c1, {} addrspace(10)* %c2, i1 %ret) {
top:
  %pgcstack = call {}*** @julia.get_pgcstack()
  %derived = addrspacecast {} addrspace(10)* %obj to {} addrspace(11)*
; CHECK: br label %preheader
  br label %preheader
; CHECK: preheader:
preheader:
; CHECK-NEXT: call void {{.*}}@julia.object_write_barrier(ptr addrspace(10) %obj, ptr addrspace(10) %c1, ptr addrspace(10) %c2)
; CHECK-NEXT: br label %loop
  br label %loop
; CHECK: loop:
loop:
; CHECK-NOT: write_barrier
  %i = phi i64 [ 0, %preheader ], [ %inext, %loop ]
  %ioff = add i64 %i, 8
  %s1 = getelementptr inbounds i8, {} addrspace(11)* %derived, i64 %i
  %s2 = getelementptr inbounds i8, {} addrspace(11)* %derived, i64 %ioff
  call void ({} addrspace(10)*, {} addrspace(11)*, {} addrspace(10)*, ...) @julia.field_write_barrier.p11({} addrspace(10)* %obj, {} addrspace(11)* %s1, {} addrspace(10)* %c1, {} addrspace(11)* %s2, {} addrspace(10)* %c2)
  %inext = add i64 %i, 1
  br i1 %ret, label %return, label %loop
return:
; CHECK: ret void
  ret void
}

; COM: check basic allocation hoisting functionality
; CHECK-LABEL: @julia_allocation_hoist
define nonnull {} addrspace(10)* @julia_allocation_hoist(i64 signext %0) #0 {
top:
  %1 = call {}*** @julia.get_pgcstack()
  %2 = icmp sgt i64 %0, 0
  br i1 %2, label %L4, label %L3

L3.loopexit:                                      ; preds = %L22
  %.lcssa = phi {} addrspace(10)* [ %3, %L22 ]
  br label %L3

L3:                                               ; preds = %L3.loopexit, %top
  %merge = phi {} addrspace(10)* [ addrspacecast ({}* inttoptr (i64 139952239804424 to {}*) to {} addrspace(10)*), %top ], [ %.lcssa, %L3.loopexit ]
  ret {} addrspace(10)* %merge

L4:                                               ; preds = %top
  %current_task112 = getelementptr inbounds {}**, {}*** %1, i64 -12
  %current_task1 = bitcast {}*** %current_task112 to {}**

  ; OPAQUE: %3 = call noalias nonnull ptr addrspace(10) @julia.gc_alloc_obj(ptr nonnull %current_task1, i64 8, ptr addrspace(10) @tag)
  ; OPAQUE-NEXT: call void @llvm.memset.p10.i64(ptr addrspace(10) align {{[0-9]+}} %3, i8 0, i64 8, i1 false)

  ; CHECK-NEXT: br label %L22
  br label %L22

L22:                                              ; preds = %L4, %L22
  %value_phi5 = phi i64 [ 1, %L4 ], [ %5, %L22 ]

  ; OPAQUE: %value_phi5 = phi i64 [ 1, %L4 ], [ %5, %L22 ]
  ; OPAQUE-NEXT %4 = bitcast ptr addrspace(10) %3 to ptr addrspace(10)
  %3 = call noalias nonnull {} addrspace(10)* @julia.gc_alloc_obj({}** nonnull %current_task1, i64 8, {} addrspace(10)* @tag) #1
  %4 = bitcast {} addrspace(10)* %3 to i64 addrspace(10)*
  store i64 %value_phi5, i64 addrspace(10)* %4, align 8, !tbaa !2
  %.not = icmp eq i64 %value_phi5, %0
  %5 = add i64 %value_phi5, 1
  br i1 %.not, label %L3.loopexit, label %L22
}

; COM: check that we hoist the allocation out of the loop despite returning the allocation
; CHECK-LABEL: @julia_hoist_returned
define nonnull {} addrspace(10)* @julia_hoist_returned(i64 signext %n, i1 zeroext %ret) {
top:
  %pgcstack = call {}*** @julia.get_pgcstack()
  %current_task = bitcast {}*** %pgcstack to {}**
; CHECK: br label %preheader
  br label %preheader
; CHECK: preheader:
preheader:

; OPAQUE-NEXT: %alloc = call noalias nonnull ptr addrspace(10) @julia.gc_alloc_obj(ptr nonnull %current_task, i64 8, ptr addrspace(10) @tag)
; OPAQUE-NEXT: call void @llvm.memset.p10.i64(ptr addrspace(10) align {{[0-9]+}} %alloc, i8 0, i64 8, i1 false)

; CHECK-NEXT: br label %loop
  br label %loop
loop:
  %alloc = call noalias nonnull {} addrspace(10)* @julia.gc_alloc_obj({}** nonnull %current_task, i64 8, {} addrspace(10)* @tag)
  br i1 %ret, label %return, label %loop
return:
  ret {} addrspace(10)* %alloc
}

; COM: An exception that `@use` throws after the loop continues at the setjmp in the loop. The next
; COM: iteration then needs a new object if `@use` got the last one, but not if it stayed in the loop.
; CHECK-LABEL: @julia_setjmp_continues_loop
define void @julia_setjmp_continues_loop(ptr %buf) {
top:
  %pgcstack = call ptr @julia.get_pgcstack()
; CHECK: preheader:
; CHECK-NEXT: %local = call noalias nonnull ptr addrspace(10) @julia.gc_alloc_obj
  br label %preheader
preheader:
  br label %loop
; CHECK: loop:
; CHECK-NEXT: %escaped = call noalias nonnull ptr addrspace(10) @julia.gc_alloc_obj
loop:
  %escaped = call noalias nonnull ptr addrspace(10) @julia.gc_alloc_obj(ptr nonnull %pgcstack, i64 8, ptr addrspace(10) @tag)
  %local = call noalias nonnull ptr addrspace(10) @julia.gc_alloc_obj(ptr nonnull %pgcstack, i64 8, ptr addrspace(10) @tag)
  store i64 1, ptr addrspace(10) %local, align 8
  %val = call i32 @sigsetjmp(ptr %buf, i32 0) returns_twice
  %caught = icmp ne i32 %val, 0
  br i1 %caught, label %loop, label %return
return:
  call void @use(ptr addrspace(10) %escaped)
  ret void
}

; COM: No iteration can follow the use here: the handler always leaves the loop, and a cancellation
; COM: point doesn't return again after the object may have escaped.
; CHECK-LABEL: @julia_setjmp_leaves_loop
define void @julia_setjmp_leaves_loop(ptr %buf, i1 zeroext %ret) {
top:
  %pgcstack = call ptr @julia.get_pgcstack()
; CHECK: preheader:
; CHECK-NEXT: %alloc = call noalias nonnull ptr addrspace(10) @julia.gc_alloc_obj
  br label %preheader
preheader:
  br label %loop
loop:
  %code = call i32 @julia.cancellation_point()
  %alloc = call noalias nonnull ptr addrspace(10) @julia.gc_alloc_obj(ptr nonnull %pgcstack, i64 8, ptr addrspace(10) @tag)
  %val = call i32 @sigsetjmp(ptr %buf, i32 0) returns_twice
  %nothrow = icmp eq i32 %val, 0
  br i1 %nothrow, label %try, label %catch
try:
  br i1 %ret, label %return, label %loop
return:
  call void @use(ptr addrspace(10) %alloc)
  ret void
catch:
  ret void
}

declare i32 @julia.cancellation_point() returns_twice

declare i32 @sigsetjmp(ptr, i32) returns_twice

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

attributes #0 = { "probe-stack"="inline-asm" }
attributes #1 = { allocsize(1) }
attributes #2 = { argmemonly nofree nosync nounwind willreturn }
attributes #3 = { inaccessiblemem_or_argmemonly }

!llvm.module.flags = !{!0, !1}

!0 = !{i32 2, !"Dwarf Version", i32 4}
!1 = !{i32 2, !"Debug Info Version", i32 3}
!2 = !{!3, !3, i64 0}
!3 = !{!"jtbaa_mutab", !4, i64 0}
!4 = !{!"jtbaa_value", !5, i64 0}
!5 = !{!"jtbaa_data", !6, i64 0}
!6 = !{!"jtbaa", !7, i64 0}
!7 = !{!"jtbaa"}

; COM: The region ends before %return, although its `end` doesn't dominate that, but not before
; COM: %fail. The `begin` must not be duplicated, since LLVM may find out that %err is always true
; CHECK-LABEL: @nested_loop_exits
define void @nested_loop_exits(ptr addrspace(10) %obj, i1 %err, i1 %c1, i1 %c2) {
; CHECK: top:
; CHECK: %token = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %obj) [[NODUP]]
; CHECK-NEXT: br label %outer
; CHECK-NOT: gc_preserve
top:
  %pgcstack = call ptr @julia.get_pgcstack()
  br label %outer
outer:
  %i = phi i32 [ 0, %top ], [ %i.next, %outer.latch ]
  br label %inner
inner:
  %j = phi i32 [ 0, %outer ], [ %j.next, %latch ]
  %j.next = add i32 %j, 1
  %inner.done = icmp eq i32 %j.next, 4
  br i1 %inner.done, label %outer.latch, label %body
body:
  %token = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %obj)
  br i1 %err, label %fail, label %latch
latch:
  call void @llvm.julia.gc_preserve_end(token %token)
  br i1 %c1, label %found, label %inner
found:
  br i1 %c2, label %return, label %outer.latch
outer.latch:
  %i.next = add i32 %i, 1
  %outer.done = icmp eq i32 %i.next, 4
  br i1 %outer.done, label %return, label %outer
fail:
  unreachable
; CHECK: return:
; CHECK-NEXT: call void @llvm.julia.gc_preserve_end(token %token)
; CHECK-NEXT: ret void
return:
  ret void
}

; COM: %inner always ends, so the `begin` in front of it can be duplicated, but not the one in
; COM: front of %outer, since LLVM may find out that %wait1 and %wait2 are endless
; CHECK-LABEL: @finite_loop_preserves
define void @finite_loop_preserves(ptr addrspace(10) %obj1, i1 %c) {
; CHECK: top:
; CHECK: %token1 = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %obj1) [[NODUP]]
; CHECK: outer:
; CHECK: %token2 = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %obj2){{$}}
; CHECK: inner:
top:
  %pgcstack = call ptr @julia.get_pgcstack()
  br label %outer
outer:
  %obj2 = phi ptr addrspace(10) [ %obj1, %top ], [ null, %outer.latch ]
  %i = phi i32 [ 0, %top ], [ %i.next, %outer.latch ]
  br label %inner
inner:
  %j = phi i32 [ 0, %outer ], [ %j.next, %inner ]
  %token1 = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %obj1)
  %token2 = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %obj2)
  call void @llvm.julia.gc_preserve_end(token %token2)
  call void @llvm.julia.gc_preserve_end(token %token1)
  %j.next = add i32 %j, 1
  %inner.done = icmp eq i32 %j.next, 4
  br i1 %inner.done, label %inner.exit, label %inner
inner.exit:
  br i1 %c, label %wait1, label %wait2
wait1:
  br label %wait2
wait2:
  br i1 %c, label %wait1, label %outer.latch
outer.latch:
  %i.next = add i32 %i, 1
  %outer.done = icmp eq i32 %i.next, 4
  br i1 %outer.done, label %return, label %outer
return:
  ret void
}

; COM: Keep loop-local preserve tokens inside their defining loop, while still
; COM: sinking ends for tokens defined outside all loops to every exit.
; CHECK-LABEL: @nested_loop_preserves
define void @nested_loop_preserves({} addrspace(10)* %obj1, {} addrspace(10)* %obj2, i1 %inner_exit, i1 %outer_exit, i1 %err) {
top:
  %pgcstack = call {}*** @julia.get_pgcstack()
  %current_task = bitcast {}*** %pgcstack to {}**
  %global_token = call token (...) @llvm.julia.gc_preserve_begin({} addrspace(10)* %obj1)
  br label %outer
; CHECK: outer:
outer:
  %obj = phi {} addrspace(10)* [ %obj1, %top ], [ %obj2, %outer.latch ]
  br label %inner.preheader
; CHECK: inner.preheader:
; CHECK-NEXT: %preserve_token = call token (...) @llvm.julia.gc_preserve_begin
; CHECK-NEXT: br label %inner
inner.preheader:
  br label %inner
; CHECK: inner:
inner:
; CHECK-NOT: call token (...) @llvm.julia.gc_preserve_begin
  %preserve_token = call token (...) @llvm.julia.gc_preserve_begin({} addrspace(10)* %obj)
; CHECK-NEXT: call void @use(ptr addrspace(10) %obj)
; CHECK-NEXT: call void @use(ptr addrspace(10) %obj1)
  call void @use({} addrspace(10)* %obj)
  call void @use({} addrspace(10)* %obj1)
; CHECK-NOT: call void @llvm.julia.gc_preserve_end
  call void @llvm.julia.gc_preserve_end(token %preserve_token)
  call void @llvm.julia.gc_preserve_end(token %global_token)
; CHECK-NEXT: br i1 %err
  br i1 %err, label %fail, label %inner.latch
; CHECK: inner.latch:
inner.latch:
  br i1 %inner_exit, label %outer.latch, label %inner
; CHECK: outer.latch:
; CHECK-NEXT: call void @llvm.julia.gc_preserve_end(token %preserve_token)
; CHECK-NEXT: br i1 %outer_exit
outer.latch:
  br i1 %outer_exit, label %return, label %outer
; CHECK: fail:
; CHECK-NEXT: call void @llvm.julia.gc_preserve_end(token %global_token)
; CHECK-NOT: @llvm.julia.gc_preserve_end(token %preserve_token)
; CHECK: ret void
fail:
  ret void
; CHECK: return:
; CHECK-NEXT: call void @llvm.julia.gc_preserve_end(token %global_token)
; CHECK-NEXT: ret void
return:
  ret void
}

; Invariant slots retain the field barrier when hoisted.
; CHECK-LABEL: @hoist_write_barrier_invariant_slot
; CHECK: preheader:
; CHECK: call void {{.*}}@julia.field_write_barrier.p11
; CHECK: br label %loop
; CHECK: loop:
; CHECK-NOT: call void {{.*}}write_barrier
; CHECK: ret void
define void @hoist_write_barrier_invariant_slot(ptr addrspace(10) %parent, ptr addrspace(10) %child, i1 %done) {
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  br label %preheader
preheader:
  br label %loop
loop:
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; Every child must be invariant, including children in variadic pairs.
; CHECK-LABEL: @keep_write_barrier_varying_child
; CHECK: preheader:
; CHECK-NOT: call void {{.*}}write_barrier
; CHECK: loop:
; CHECK: call void {{.*}}@julia.field_write_barrier.p11
; CHECK: ret void
define void @keep_write_barrier_varying_child(ptr addrspace(10) %parent, ptr addrspace(10) %child, i1 %done) {
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  br label %preheader
preheader:
  br label %loop
loop:
  %other = load ptr addrspace(10), ptr addrspace(11) %slot
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child, ptr addrspace(11) %slot, ptr addrspace(10) %other)
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; A barrier in front of the loop reads the tags of the parent and the children on every
; path. If the store may never run, they must be known to be objects.

@object_global = external constant ptr
declare void @may_throw()
declare ptr addrspace(10) @new_object()

; The variable is null if it is undefined.
; CHECK-LABEL: @keep_write_barrier_null_child
; CHECK: preheader:
; CHECK-NEXT: {{.*}} = phi
; CHECK-NEXT: br label %loop
; CHECK: store:
; CHECK-NEXT: call void {{.*}}@julia.field_write_barrier.p11
define void @keep_write_barrier_null_child(ptr addrspace(10) noundef nonnull %parent, i1 %defined, i64 %n) {
top:
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  br i1 %defined, label %define, label %preheader
define:
  %object = call nonnull ptr addrspace(10) @new_object()
  br label %preheader
preheader:
  %child = phi ptr addrspace(10) [ null, %top ], [ %object, %define ]
  br label %loop
loop:
  %i = phi i64 [ 0, %preheader ], [ %inext, %latch ]
  %notfirst = icmp ne i64 %i, 0
  %cond = and i1 %defined, %notfirst
  br i1 %cond, label %store, label %latch
store:
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  br label %latch
latch:
  %inext = add i64 %i, 1
  %done = icmp eq i64 %inext, %n
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; CHECK-LABEL: @keep_write_barrier_poison_child
; CHECK: preheader:
; CHECK-NEXT: {{.*}} = phi
; CHECK-NEXT: br label %loop
; CHECK: store:
; CHECK-NEXT: call void {{.*}}@julia.field_write_barrier.p11
define void @keep_write_barrier_poison_child(ptr addrspace(10) noundef nonnull %parent, i1 %defined, i1 %done) {
top:
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  br i1 %defined, label %define, label %preheader
define:
  %object = call nonnull ptr addrspace(10) @new_object()
  br label %preheader
preheader:
  %child = phi ptr addrspace(10) [ poison, %top ], [ %object, %define ]
  br label %loop
loop:
  br i1 %defined, label %store, label %latch
store:
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  br label %latch
latch:
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; CHECK-LABEL: @keep_write_barrier_null_parent
; CHECK: preheader:
; CHECK-NOT: call
; CHECK: br label %loop
; CHECK: store:
; CHECK-NEXT: call void {{.*}}@julia.field_write_barrier.p11
define void @keep_write_barrier_null_parent(ptr addrspace(10) noundef %parent, ptr addrspace(10) noundef nonnull %child, i1 %defined, i1 %done) {
top:
  br label %preheader
preheader:
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  br label %loop
loop:
  br i1 %defined, label %store, label %latch
store:
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  br label %latch
latch:
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; The call may throw before the first store.
; CHECK-LABEL: @keep_write_barrier_behind_throw
; CHECK: loop:
; CHECK-NEXT: call void @may_throw()
; CHECK-NEXT: call void {{.*}}@julia.field_write_barrier.p11
define void @keep_write_barrier_behind_throw(ptr addrspace(10) noundef nonnull %parent, ptr addrspace(10) %child, i1 %done) {
top:
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  br label %preheader
preheader:
  br label %loop
loop:
  call void @may_throw()
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; A stack slot may not have been written yet.
; CHECK-LABEL: @keep_write_barrier_stack_child
; CHECK: preheader:
; CHECK-NEXT: br label %loop
; CHECK: store:
; CHECK-NEXT: call void {{.*}}@julia.field_write_barrier.p11
define void @keep_write_barrier_stack_child(ptr addrspace(10) noundef nonnull %parent, i1 %defined, i1 %done) {
top:
  %stack = alloca ptr addrspace(10), align 8
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  br i1 %defined, label %define, label %join
define:
  %object = call nonnull ptr addrspace(10) @new_object()
  store ptr addrspace(10) %object, ptr %stack, align 8
  br label %join
join:
  %child = load ptr addrspace(10), ptr %stack, align 8, !nonnull !{}
  br label %preheader
preheader:
  br label %loop
loop:
  br i1 %defined, label %store, label %latch
store:
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  br label %latch
latch:
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; A load that isn't `noundef` may have been moved to where the program doesn't run it. `%object`
; can be of a type without this field then.
; CHECK-LABEL: @keep_write_barrier_speculated_child
; CHECK: preheader:
; CHECK-NEXT: br label %loop
; CHECK: store:
; CHECK-NEXT: call void {{.*}}@julia.field_write_barrier.p11
define void @keep_write_barrier_speculated_child(ptr addrspace(10) noundef nonnull %parent, ptr addrspace(10) noundef nonnull align 8 dereferenceable(8) %object, i1 %hasfield, i1 %done) {
top:
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  %field = addrspacecast ptr addrspace(10) %object to ptr addrspace(11)
  %child = load ptr addrspace(10), ptr addrspace(11) %field, align 8, !nonnull !{}
  br label %preheader
preheader:
  br label %loop
loop:
  br i1 %hasfield, label %store, label %latch
store:
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  br label %latch
latch:
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; Arguments, results of calls and `noundef` loads are objects, unless they are null.
; CHECK-LABEL: @hoist_write_barrier_known_objects
; CHECK: preheader:
; CHECK-NEXT: {{.*}} = phi
; CHECK-NEXT: call void {{.*}}@julia.field_write_barrier.p11
; CHECK-NEXT: br label %loop
; CHECK: loop:
; CHECK-NOT: write_barrier
; CHECK: ret void
define void @hoist_write_barrier_known_objects(ptr addrspace(10) noundef nonnull %parent, ptr addrspace(10) noundef nonnull %arg, i1 %c, i1 %cond, i1 %done) {
top:
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  %object = call nonnull ptr addrspace(10) @new_object()
  %loaded = load ptr addrspace(10), ptr addrspace(11) %slot, align 8, !noundef !{}
  %isnull = icmp eq ptr addrspace(10) %loaded, null
  br i1 %isnull, label %exit, label %pass
pass:
  br i1 %c, label %other, label %preheader
other:
  br label %preheader
preheader:
  %phi = phi ptr addrspace(10) [ %arg, %pass ], [ %object, %other ]
  br label %loop
loop:
  call void @may_throw()
  br i1 %cond, label %store, label %latch
store:
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %loaded, ptr addrspace(11) %slot, ptr addrspace(10) %phi)
  br label %latch
latch:
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; A constant object is known through its `addrspacecast`, and the tag of the constant null isn't read.
; CHECK-LABEL: @hoist_write_barrier_constants
; CHECK: preheader:
; CHECK-NEXT: {{.*}} = phi
; CHECK-NEXT: call void {{.*}}@julia.field_write_barrier.p11
; CHECK-NEXT: br label %loop
; CHECK: loop:
; CHECK-NOT: write_barrier
; CHECK: ret void
define void @hoist_write_barrier_constants(ptr addrspace(10) noundef nonnull %arg, i1 %c, i1 %cond, i1 %done) {
top:
  %global = load ptr, ptr @object_global, align 8, !nonnull !{}
  %parent = addrspacecast ptr %global to ptr addrspace(10)
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  br i1 %c, label %other, label %preheader
other:
  br label %preheader
preheader:
  %phi = phi ptr addrspace(10) [ %arg, %top ], [ addrspacecast (ptr inttoptr (i64 4096 to ptr) to ptr addrspace(10)), %other ]
  br label %loop
loop:
  br i1 %cond, label %store, label %latch
store:
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) null, ptr addrspace(11) %slot, ptr addrspace(10) %phi)
  br label %latch
latch:
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; The store is sure to run, once the barrier in front of it has left the loop as well.
; CHECK-LABEL: @hoist_write_barriers_sure_to_run
; CHECK: preheader:
; CHECK-NEXT: call void {{.*}}@julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child1)
; CHECK-NEXT: call void {{.*}}@julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child2)
; CHECK-NEXT: br label %loop
define void @hoist_write_barriers_sure_to_run(ptr addrspace(10) %parent, ptr addrspace(10) %child1, ptr addrspace(10) %child2, i1 %done) {
top:
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  br label %preheader
preheader:
  br label %loop
loop:
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child1)
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child2)
  call void @may_throw()
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; CHECK: attributes [[NODUP]] = { noduplicate }
