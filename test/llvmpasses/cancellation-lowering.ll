; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='CancellationLowering' -S %s | FileCheck %s

; NOTE: the CHECK lines assume a 64-bit non-Windows host (the jl_reset_ctx_t
; field offsets 8/16/24 and the two-argument setjmp form); the llvmpasses
; suite only runs in such environments.

declare i32 @julia.cancellation_point()
declare ptr @julia.get_pgcstack()
declare void @some_unsafe_call()
declare void @some_safe_call()
declare ptr @julia.gc_alloc_obj(ptr, i64, ptr)
declare ptr @julia.gc_alloc_memory(ptr, i64, ptr, i64, i1)
declare ptr @ijl_box_int64(i64)
declare ptr @ijl_apply_generic(ptr, ptr, i32)
declare i32 @tail_target(ptr)
declare ptr @julia.pointer_from_objref(ptr addrspace(11))
declare ptr addrspace(10) @next_object(ptr addrspace(11))
declare <2 x ptr addrspace(10)> @next_objects()
declare i64 @next_value(i64)
declare token @llvm.julia.gc_preserve_begin(...)
declare void @llvm.julia.gc_preserve_end(token)
declare void @fill(ptr)
declare void @gather(<2 x ptr addrspace(11)>)
declare <4 x ptr addrspace(11)> @llvm.vector.insert.v4p11.v2p11(<4 x ptr addrspace(11)>, <2 x ptr addrspace(11)>, i64)

@constant = private unnamed_addr constant i64 1
@table = private unnamed_addr constant [2 x ptr addrspace(11)] [ptr addrspace(11) addrspacecast (ptr @constant to ptr addrspace(11)), ptr addrspace(11) null]
declare ptr addrspace(10) @julia.typeof(ptr addrspace(10))

; Test basic cancellation point lowering with reset_ctx cleared before return
define i32 @test_cancellation_point() {
entry:
; CHECK-LABEL: @test_cancellation_point
; CHECK: %cancel_ucontext = alloca
; CHECK: %pgcstack = call ptr @julia.get_pgcstack()
; CHECK: %current_task = getelementptr i8, ptr %pgcstack
; CHECK: %reset_ctx_ptr = getelementptr i8, ptr %current_task
; If this frame's region is still published (an earlier point of this frame
; established it and nothing tore it), the whole establishment - safepoint
; included - is skipped: landing at the earlier setjmp is equivalent.
; CHECK: %reset_ctx_prev = load atomic volatile ptr, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: %region_live = icmp eq ptr %reset_ctx_prev, %cancel_ucontext
; CHECK-NEXT: br i1 %region_live, label %cancel_pt_cont, label %cancel_establish
; The buffer may only be published while its contents are valid: unpublish,
; write it (setjmp), then publish it. All the bookkeeping stores are volatile
; (delivery observes them asynchronously), and the signal fence keeps the
; buffer writes from being reordered above the unpublish. A GC safepoint is
; emitted while the buffer is unpublished.
; CHECK: cancel_establish:
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK: call void @julia.safepoint(ptr %safepoint)
; The sp discriminator word is stamped first; then the task's gcstack and eh
; are saved (restored by a delivered reset); the jump buffer lives after them.
; CHECK: store atomic volatile i64 %{{.*}}, ptr %cancel_ucontext monotonic
; CHECK-NEXT: %saved_gcstack = load ptr, ptr %pgcstack
; CHECK-NEXT: %cancel_gcstack_slot = getelementptr i8, ptr %cancel_ucontext, i64 8
; CHECK-NEXT: store volatile ptr %saved_gcstack, ptr %cancel_gcstack_slot
; CHECK-NEXT: %saved_eh = load ptr, ptr %eh_field_ptr
; CHECK-NEXT: %cancel_eh_slot = getelementptr i8, ptr %cancel_ucontext, i64 16
; CHECK-NEXT: store volatile ptr %saved_eh, ptr %cancel_eh_slot
; CHECK-NEXT: %cancel_mctx = getelementptr i8, ptr %cancel_ucontext, i64 24
; CHECK-NEXT: %{{.*}} = call i32 @{{.*}}setjmp{{.*}}(ptr %cancel_mctx, i32 0)
; CHECK-NEXT: store atomic volatile ptr %cancel_ucontext, ptr %reset_ctx_ptr release
; The point's value merges 0 (region already live) with the setjmp return
; CHECK: cancel_pt_cont:
; CHECK-NEXT: %{{.*}} = phi i32 [ 0, %entry ], [ %{{.*}}, %cancel_establish ]
; CHECK-NOT: call i32 @julia.cancellation_point()
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: ret i32
  %pgcstack = call ptr @julia.get_pgcstack()
  %result = call i32 @julia.cancellation_point()
  ret i32 %result
}

; Test that unsafe calls get reset_ctx = NULL inserted before them, separated
; from the call by a signal fence so no later pass can move the call above
; the clear
define void @test_unsafe_call() {
entry:
; CHECK-LABEL: @test_unsafe_call
; CHECK: %cancel_ucontext = alloca
; CHECK: %pgcstack = call ptr @julia.get_pgcstack()
; CHECK: %current_task = getelementptr i8, ptr %pgcstack
; CHECK: %reset_ctx_ptr = getelementptr i8, ptr %current_task
; CHECK: call i32 @{{.*}}setjmp
; CHECK-NEXT: store atomic volatile ptr %cancel_ucontext, ptr %reset_ctx_ptr release
; The unsafe call should have reset_ctx = NULL (plus the fence) before it
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK-NEXT: call void @some_unsafe_call()
; Also reset_ctx = NULL before the return (no fence needed: an early clear
; only drops a delivery)
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: ret void
  %pgcstack = call ptr @julia.get_pgcstack()
  %result = call i32 @julia.cancellation_point()
  call void @some_unsafe_call()
  ret void
}

; Test that calls with reset_safe metadata don't get reset_ctx = NULL before them
; but still get reset_ctx = NULL before return
define void @test_safe_call() {
entry:
; CHECK-LABEL: @test_safe_call
; CHECK: %cancel_ucontext = alloca
; CHECK: %pgcstack = call ptr @julia.get_pgcstack()
; CHECK: %current_task = getelementptr i8, ptr %pgcstack
; CHECK: %reset_ctx_ptr = getelementptr i8, ptr %current_task
; CHECK: call i32 @{{.*}}setjmp
; The safe call should NOT have reset_ctx = NULL before it
; CHECK: call void @some_safe_call(), !julia.reset_safe
; But reset_ctx = NULL should be before the return
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: ret void
  %pgcstack = call ptr @julia.get_pgcstack()
  %result = call i32 @julia.cancellation_point()
  call void @some_safe_call(), !julia.reset_safe !0
  ret void
}

; Test function without cancellation points is unchanged: it is not marked
; julia.ipo_reset_safe, so no reset region can be open while it runs and no
; instrumentation is needed - even around allocation.
define ptr @test_no_cancellation_point(i64 %v) {
entry:
; CHECK-LABEL: @test_no_cancellation_point
; CHECK-NOT: setjmp
; CHECK-NOT: reset_ctx
; CHECK: call void @some_unsafe_call()
; CHECK-NOT: reset_ctx
; CHECK: call ptr @julia.gc_alloc_obj
  %pgcstack = call ptr @julia.get_pgcstack()
  call void @some_unsafe_call()
  %obj = call ptr @julia.gc_alloc_obj(ptr %pgcstack, i64 16, ptr null)
  ret ptr %obj
}

; A function codegen marked julia.ipo_reset_safe (its own IPO effects are
; reset_safe) may be running inside a caller's reset region kept open across
; a reset_safe call, so machinery the runtime inserts implicitly - runtime
; library calls - and any call not itself tagged reset_safe eagerly drops
; the reset context. Tagged (non-implicit) calls stay spanned. Allocations
; and write barriers do not drop: sites that may execute with a region
; published are annotated with julia.reset_region instead, and FinalLowerGC
; lowers them to reset-safe runtime entry points that unpublish/republish
; the region themselves. A site on a path where the region was already
; dropped (here: after the untagged call) is not annotated. No region is
; established (no setjmp), and the region is NOT cleared at the return: it
; belongs to the caller.
define ptr @test_implicit_runtime_drop(i64 %v) "julia.ipo_reset_safe" {
entry:
; CHECK-LABEL: @test_implicit_runtime_drop
; CHECK-NOT: setjmp
; CHECK: %reset_ctx_ptr = getelementptr i8, ptr %current_task
; CHECK: %obj = call ptr @julia.gc_alloc_obj({{.*}}), !julia.reset_region
; CHECK-NEXT: call void @some_safe_call(), !julia.reset_safe
; CHECK-NEXT: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK-NEXT: %box = call ptr @ijl_box_int64(i64 %v)
; CHECK: %obj2 = call ptr @julia.gc_alloc_obj({{.*}}){{$}}
; CHECK-NOT: setjmp
; CHECK-NOT: store
; CHECK: ret ptr %obj
  %pgcstack = call ptr @julia.get_pgcstack()
  %obj = call ptr @julia.gc_alloc_obj(ptr %pgcstack, i64 16, ptr null)
  call void @some_safe_call(), !julia.reset_safe !0
  %box = call ptr @ijl_box_int64(i64 %v)
  %obj2 = call ptr @julia.gc_alloc_obj(ptr %pgcstack, i64 16, ptr null)
  ret ptr %obj
}

; Intrinsics that neither access memory nor have side effects (here
; llvm.maximum, llvm.fma and julia.objref_slot) are pure computation and do
; not drop the reset context; the untagged call after them still does.
define double @test_pure_intrinsics(<2 x double> %a, <2 x double> %b, ptr addrspace(11) %obj) "julia.ipo_reset_safe" {
entry:
; CHECK-LABEL: @test_pure_intrinsics
; CHECK-NOT: store
; CHECK: %m = call <2 x double> @llvm.maximum.v2f64
; CHECK-NOT: store
; CHECK: %f = call double @llvm.fma.f64
; CHECK-NEXT: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK-NEXT: call void @some_unsafe_call()
  %pgcstack = call ptr @julia.get_pgcstack()
  %m = call <2 x double> @llvm.maximum.v2f64(<2 x double> %a, <2 x double> %b)
  %e = extractelement <2 x double> %m, i64 0
  %slot = call ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %obj)
  %f = call double @llvm.fma.f64(double %e, double %e, double %e)
  call void @some_unsafe_call()
  ret double %f
}
declare <2 x double> @llvm.maximum.v2f64(<2 x double>, <2 x double>)
declare double @llvm.fma.f64(double, double, double)
declare ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11))

; Reading the type tag of an object does not drop the reset context.
define ptr addrspace(10) @test_typeof(ptr addrspace(10) %obj) {
entry:
; CHECK-LABEL: @test_typeof
; CHECK: call i32 @{{.*}}setjmp
; CHECK-NEXT: store atomic volatile ptr %cancel_ucontext, ptr %reset_ctx_ptr release
; CHECK: cancel_pt_cont:
; CHECK-NOT: store
; CHECK: %tag = call ptr addrspace(10) @julia.typeof(ptr addrspace(10) %obj)
; CHECK-NEXT: call void @some_safe_call(), !julia.reset_safe
; CHECK-NEXT: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: ret ptr addrspace(10) %tag
  %pgcstack = call ptr @julia.get_pgcstack()
  %result = call i32 @julia.cancellation_point()
  %tag = call ptr addrspace(10) @julia.typeof(ptr addrspace(10) %obj)
  call void @some_safe_call(), !julia.reset_safe !0
  ret ptr addrspace(10) %tag
}

; In a function with cancellation points of its own, an allocation site
; between the region's publication and the next drop is annotated (not
; dropped): FinalLowerGC lowers it to a reset-safe entry point.
define ptr @test_alloc_in_region() {
entry:
; CHECK-LABEL: @test_alloc_in_region
; CHECK: call i32 @{{.*}}setjmp
; CHECK-NEXT: store atomic volatile ptr %cancel_ucontext, ptr %reset_ctx_ptr release
; CHECK: cancel_pt_cont:
; CHECK: %obj = call ptr @julia.gc_alloc_obj({{.*}}), !julia.reset_region
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: ret ptr %obj
  %pgcstack = call ptr @julia.get_pgcstack()
  %result = call i32 @julia.cancellation_point()
  %obj = call ptr @julia.gc_alloc_obj(ptr %pgcstack, i64 16, ptr null)
  ret ptr %obj
}

; A Memory allocation is only lowered to a reset-safe entry point if its size is
; known to fit inline. Otherwise the region is closed before the call to the
; runtime, even when the allocation is tagged reset_safe.
define ptr @test_memory_alloc_in_region(i64 %n) {
entry:
; CHECK-LABEL: @test_memory_alloc_in_region
; CHECK: call i32 @{{.*}}setjmp
; CHECK: %small = call ptr @julia.gc_alloc_memory({{.*}}), !julia.reset_region
; CHECK-NEXT: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK-NEXT: %large = call ptr @julia.gc_alloc_memory({{.*}}), !julia.reset_safe
  %pgcstack = call ptr @julia.get_pgcstack()
  %result = call i32 @julia.cancellation_point()
  %small = call ptr @julia.gc_alloc_memory(ptr %pgcstack, i64 32, ptr null, i64 4, i1 false)
  %large = call ptr @julia.gc_alloc_memory(ptr %pgcstack, i64 %n, ptr null, i64 %n, i1 false), !julia.reset_safe !0
  ret ptr %small
}

; Even a reset_safe-tagged call is an unsafe point when it is
; implicitly-inserted runtime machinery: the tag describes the source
; statement's IPO contract, not the runtime frames implementing it (e.g. a
; dynamic dispatch inside a reset_safe statement).
define void @test_tagged_implicit_still_unsafe(ptr %x) {
entry:
; CHECK-LABEL: @test_tagged_implicit_still_unsafe
; CHECK: call i32 @{{.*}}setjmp
; CHECK-NEXT: store atomic volatile ptr %cancel_ucontext, ptr %reset_ctx_ptr release
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK-NEXT: %r = call ptr @ijl_apply_generic
  %pgcstack = call ptr @julia.get_pgcstack()
  %result = call i32 @julia.cancellation_point()
  %r = call ptr @ijl_apply_generic(ptr %x, ptr null, i32 0), !julia.reset_safe !0
  ret void
}

; Atomic stores are unsafe points like plain ones: a reset delivered around
; e.g. a lock-release store would leave the lock owned forever. Only the
; pass's own bookkeeping stores (which carry the reset_safe metadata) are
; exempt.
define void @test_atomic_store_unsafe(ptr %lock) {
entry:
; CHECK-LABEL: @test_atomic_store_unsafe
; CHECK: call i32 @{{.*}}setjmp
; CHECK-NEXT: store atomic volatile ptr %cancel_ucontext, ptr %reset_ctx_ptr release
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK-NEXT: store atomic i64 0, ptr %lock release
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: ret void
  %pgcstack = call ptr @julia.get_pgcstack()
  %result = call i32 @julia.cancellation_point()
  store atomic i64 0, ptr %lock release, align 8
  ret void
}

; Atomic read-modify-write operations publish state a reset could tear
; (e.g. a cmpxchg acquiring a user spin lock).
define void @test_atomic_rmw_unsafe(ptr %lock, ptr %counter) {
entry:
; CHECK-LABEL: @test_atomic_rmw_unsafe
; CHECK: call i32 @{{.*}}setjmp
; CHECK-NEXT: store atomic volatile ptr %cancel_ucontext, ptr %reset_ctx_ptr release
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK-NEXT: cmpxchg ptr %lock, i64 0, i64 1 acq_rel monotonic
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK-NEXT: atomicrmw add ptr %counter, i64 1 seq_cst
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: ret void
  %pgcstack = call ptr @julia.get_pgcstack()
  %result = call i32 @julia.cancellation_point()
  %acq = cmpxchg ptr %lock, i64 0, i64 1 acq_rel monotonic, align 8
  %old = atomicrmw add ptr %counter, i64 1 seq_cst, align 8
  ret void
}

; Volatile loads can have side effects (MMIO, read-to-clear hardware
; registers): a reset delivered after the load has taken effect must not
; silently abandon it.
define i64 @test_volatile_load_unsafe(ptr %mmio) {
entry:
; CHECK-LABEL: @test_volatile_load_unsafe
; CHECK: call i32 @{{.*}}setjmp
; CHECK-NEXT: store atomic volatile ptr %cancel_ucontext, ptr %reset_ctx_ptr release
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK-NEXT: %v = load volatile i64, ptr %mmio
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: ret i64 %v
  %pgcstack = call ptr @julia.get_pgcstack()
  %result = call i32 @julia.cancellation_point()
  %v = load volatile i64, ptr %mmio, align 8
  ret i64 %v
}

; A musttail call must stay immediately adjacent to its return, so the
; return teardown is inserted in front of the call - unconditionally, even
; when the unsafe-point clear before the call already tore the region down
; (metadata is not a reliable proxy: exempt calls get no clear).
define i32 @test_musttail(ptr %arg) {
entry:
; CHECK-LABEL: @test_musttail
; CHECK: call i32 @{{.*}}setjmp
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK-NEXT: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: %r = musttail call i32 @tail_target(ptr %arg)
; CHECK-NEXT: ret i32 %r
  %pgcstack = call ptr @julia.get_pgcstack()
  %result = call i32 @julia.cancellation_point()
  %r = musttail call i32 @tail_target(ptr %arg)
  ret i32 %r
}

; A reset_safe-tagged musttail call gets no unsafe-point clear, so the
; return teardown goes in front of the call instead (no fence needed: an
; early clear only drops a delivery).
define i32 @test_musttail_safe(ptr %arg) {
entry:
; CHECK-LABEL: @test_musttail_safe
; CHECK: call i32 @{{.*}}setjmp
; CHECK-NEXT: store atomic volatile ptr %cancel_ucontext, ptr %reset_ctx_ptr release
; CHECK: cancel_pt_cont:
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: %r = musttail call i32 @tail_target(ptr %arg), !julia.reset_safe
; CHECK-NEXT: ret i32 %r
  %pgcstack = call ptr @julia.get_pgcstack()
  %result = call i32 @julia.cancellation_point()
  %r = musttail call i32 @tail_target(ptr %arg), !julia.reset_safe !0
  ret i32 %r
}

; Instructions not reachable from any cancellation point can never observe
; an open region: no clears are inserted for them (the store and call before
; the point below are untouched; only those after it are guarded).
define void @test_unreachable_before_point(ptr %p) {
entry:
; CHECK-LABEL: @test_unreachable_before_point
; CHECK: %reset_ctx_ptr = getelementptr i8, ptr %current_task
; CHECK-NOT: store atomic volatile
; CHECK: store i64 1, ptr %p
; CHECK-NEXT: call void @some_unsafe_call()
; CHECK: call i32 @{{.*}}setjmp
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK-NEXT: store i64 2, ptr %p
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: ret void
  %pgcstack = call ptr @julia.get_pgcstack()
  store i64 1, ptr %p
  call void @some_unsafe_call()
  %result = call i32 @julia.cancellation_point()
  store i64 2, ptr %p
  ret void
}

; An exempt call (no unsafe-point clear, e.g. julia.pointer_from_objref)
; that is a musttail still must not leave the stack reset context published
; past the return: the teardown goes in front of the call.
define ptr @test_musttail_exempt(ptr addrspace(11) %obj) {
entry:
; CHECK-LABEL: @test_musttail_exempt
; CHECK: call i32 @{{.*}}setjmp
; CHECK-NEXT: store atomic volatile ptr %cancel_ucontext, ptr %reset_ctx_ptr release
; CHECK: cancel_pt_cont:
; CHECK: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: %r = musttail call ptr @julia.pointer_from_objref(ptr addrspace(11) %obj)
; CHECK-NEXT: ret ptr %r
  %pgcstack = call ptr @julia.get_pgcstack()
  %result = call i32 @julia.cancellation_point()
  %r = musttail call ptr @julia.pointer_from_objref(ptr addrspace(11) %obj)
  ret ptr %r
}

; %field changes in each round and is used behind the point. LateLowerGC could
; not root it if it were loaded from an alloca, so its object is saved instead.
define void @test_changing_derived(ptr addrspace(11) %field0) {
entry:
; CHECK-LABEL: @test_changing_derived
; CHECK: %reset_ctx_prev = load atomic volatile ptr, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK-NEXT: %region_live = icmp eq ptr %reset_ctx_prev, %cancel_ucontext
; CHECK-NEXT: store volatile ptr addrspace(10) %obj, ptr %obj.saved
; CHECK-NEXT: br i1 %region_live, label %cancel_update, label %cancel_establish
; CHECK: cancel_update:
; CHECK-NEXT: store atomic volatile ptr %cancel_ucontext, ptr %reset_ctx_ptr release
; CHECK: cancel_pt_cont:
; CHECK-NEXT: [[OBJ:%.*]] = load volatile ptr addrspace(10), ptr %obj.saved
; CHECK-NEXT: [[FIELD:%.*]] = addrspacecast ptr addrspace(10) [[OBJ]] to ptr addrspace(11)
; CHECK-NEXT: call ptr addrspace(10) @next_object(ptr addrspace(11) [[FIELD]])
  %pgcstack = call ptr @julia.get_pgcstack()
  %obj0 = call ptr addrspace(10) @next_object(ptr addrspace(11) %field0)
  br label %loop
loop:
  %obj = phi ptr addrspace(10) [ %obj0, %entry ], [ %next, %loop ]
  %field = addrspacecast ptr addrspace(10) %obj to ptr addrspace(11)
  %result = call i32 @julia.cancellation_point()
  %next = call ptr addrspace(10) @next_object(ptr addrspace(11) %field), !julia.reset_safe !0
  br label %loop
}

; %field is an address in %memory or in %obj, as for a small union. A reset needs
; the address, and the object if there is one.
define void @test_changing_derived_phi(ptr %memory) {
entry:
; CHECK-LABEL: @test_changing_derived_phi
; CHECK: [[OBJ:%.*]] = phi ptr addrspace(10) [ null, %entry ], [ %obj, %cancel_pt_cont ]
; CHECK: %field.address = addrspacecast ptr addrspace(11) %field to ptr
; CHECK-DAG: store volatile ptr %field.address, ptr %field.address.saved
; CHECK-DAG: store volatile ptr addrspace(10) [[OBJ]], ptr [[SAVED:%.*]], align
; CHECK: call i32 @{{.*}}setjmp
; CHECK-DAG: [[ADDRESS:%.*]] = load volatile ptr, ptr %field.address.saved
; CHECK-DAG: [[OBJ:%.*]] = load volatile ptr addrspace(10), ptr [[SAVED]]
; CHECK: [[LOADED:%.*]] = call ptr addrspace(13) @julia.gc_loaded(ptr addrspace(10) [[OBJ]], ptr [[ADDRESS]])
; CHECK-NEXT: [[FIELD:%.*]] = addrspacecast ptr addrspace(13) [[LOADED]] to ptr addrspace(11)
; CHECK-NEXT: call ptr addrspace(10) @next_object(ptr addrspace(11) [[FIELD]])
  %pgcstack = call ptr @julia.get_pgcstack()
  %unboxed = addrspacecast ptr %memory to ptr addrspace(11)
  br label %loop
loop:
  %field = phi ptr addrspace(11) [ %unboxed, %entry ], [ %boxed, %loop ]
  %result = call i32 @julia.cancellation_point()
  %obj = call ptr addrspace(10) @next_object(ptr addrspace(11) %field), !julia.reset_safe !0
  %boxed = addrspacecast ptr addrspace(10) %obj to ptr addrspace(11)
  br label %loop
}

; %slot is the address of a reference in %obj, or in the data of a Memory
define void @test_changing_objref_slot(ptr addrspace(11) %field0) {
entry:
; CHECK-LABEL: @test_changing_objref_slot
; CHECK: %slot.address = addrspacecast ptr addrspace(11) %slot to ptr
; CHECK: %data_slot.address = addrspacecast ptr addrspace(13) %data_slot to ptr
; CHECK: cancel_pt_cont:
; CHECK-DAG: [[OBJ:%.*]] = load volatile ptr addrspace(10), ptr %obj.saved
; CHECK-DAG: [[SLOT:%.*]] = load volatile ptr, ptr %slot.address.saved
; CHECK-DAG: [[DATA_SLOT:%.*]] = load volatile ptr, ptr %data_slot.address.saved
; CHECK-DAG: call ptr addrspace(13) @julia.gc_loaded(ptr addrspace(10) [[OBJ]], ptr [[SLOT]])
; CHECK-DAG: call ptr addrspace(13) @julia.gc_loaded(ptr addrspace(10) [[OBJ]], ptr [[DATA_SLOT]])
; CHECK: load atomic ptr addrspace(10), ptr addrspace(11)
; CHECK: load atomic ptr addrspace(10), ptr addrspace(13)
  %pgcstack = call ptr @julia.get_pgcstack()
  %obj0 = call ptr addrspace(10) @next_object(ptr addrspace(11) %field0)
  br label %loop
loop:
  %obj = phi ptr addrspace(10) [ %obj0, %entry ], [ %next, %loop ]
  %derived = addrspacecast ptr addrspace(10) %obj to ptr addrspace(11)
  %field = getelementptr inbounds i8, ptr addrspace(11) %derived, i64 8
  %slot = call ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %field)
  %raw = call ptr @julia.pointer_from_objref(ptr addrspace(11) %derived)
  %data = call ptr addrspace(13) @julia.gc_loaded(ptr addrspace(10) %obj, ptr %raw)
  %data_slot = call ptr addrspace(13) @julia.objref_slot.p13(ptr addrspace(13) %data)
  %result = call i32 @julia.cancellation_point()
  %x = load atomic ptr addrspace(10), ptr addrspace(11) %slot unordered, align 8
  %y = load atomic ptr addrspace(10), ptr addrspace(13) %data_slot unordered, align 8
  %x_derived = addrspacecast ptr addrspace(10) %x to ptr addrspace(11)
  %y_derived = addrspacecast ptr addrspace(10) %y to ptr addrspace(11)
  %z = call ptr addrspace(10) @next_object(ptr addrspace(11) %x_derived), !julia.reset_safe !0
  %next = call ptr addrspace(10) @next_object(ptr addrspace(11) %y_derived), !julia.reset_safe !0
  br label %loop
}
declare ptr addrspace(13) @julia.gc_loaded(ptr addrspace(10), ptr)
declare ptr addrspace(13) @julia.objref_slot.p13(ptr addrspace(13))

; The same for the elements of a vector, as the LoopVectorizer makes for a gather
define void @test_changing_derived_vector(ptr addrspace(11) %field) {
entry:
; CHECK-LABEL: @test_changing_derived_vector
; CHECK: cancel_pt_cont:
; CHECK: [[OBJ:%.*]] = load volatile ptr addrspace(10), ptr %obj.saved
; CHECK: call ptr addrspace(13) @julia.gc_loaded(ptr addrspace(10) [[OBJ]], ptr
; CHECK: call ptr addrspace(13) @julia.gc_loaded(ptr addrspace(10) [[OBJ]], ptr
; CHECK: [[FIELDS0:%.*]] = insertelement <2 x ptr addrspace(11)> poison, ptr addrspace(11) %{{.*}}, i64 0
; CHECK-NEXT: [[FIELDS:%.*]] = insertelement <2 x ptr addrspace(11)> [[FIELDS0]], ptr addrspace(11) %{{.*}}, i64 1
; CHECK-NEXT: call void @gather(<2 x ptr addrspace(11)> [[FIELDS]])
  %pgcstack = call ptr @julia.get_pgcstack()
  br label %loop
loop:
  %obj = call ptr addrspace(10) @next_object(ptr addrspace(11) %field)
  %derived = addrspacecast ptr addrspace(10) %obj to ptr addrspace(11)
  %fields = getelementptr i8, ptr addrspace(11) %derived, <2 x i64> <i64 8, i64 72>
  %result = call i32 @julia.cancellation_point()
  call void @gather(<2 x ptr addrspace(11)> %fields), !julia.reset_safe !0
  br label %loop
}

; The objects of %all are only in its upper half, and %i is not constant.
define void @test_changing_element(i64 %i) {
entry:
; CHECK-LABEL: @test_changing_element
; CHECK-DAG: [[OBJ0:%.*]] = extractelement <2 x ptr addrspace(10)> %objs, i64 0
; CHECK-DAG: [[OBJ1:%.*]] = extractelement <2 x ptr addrspace(10)> %objs, i64 1
; CHECK: [[ALL0:%.*]] = insertelement <4 x ptr addrspace(10)> <ptr addrspace(10) null, ptr addrspace(10) null, {{.*}}>, ptr addrspace(10) [[OBJ0]], i64 2
; CHECK: [[ALL:%.*]] = insertelement <4 x ptr addrspace(10)> [[ALL0]], ptr addrspace(10) [[OBJ1]], i64 3
; CHECK-NEXT: [[OBJ:%.*]] = extractelement <4 x ptr addrspace(10)> [[ALL]], i64 %i
; CHECK: store volatile ptr addrspace(10) [[OBJ]], ptr %.saved
  %pgcstack = call ptr @julia.get_pgcstack()
  br label %loop
loop:
  %objs = call <2 x ptr addrspace(10)> @next_objects()
  %derived = addrspacecast <2 x ptr addrspace(10)> %objs to <2 x ptr addrspace(11)>
  %all = call <4 x ptr addrspace(11)> @llvm.vector.insert.v4p11.v2p11(<4 x ptr addrspace(11)> poison, <2 x ptr addrspace(11)> %derived, i64 2)
  %one = extractelement <4 x ptr addrspace(11)> %all, i64 %i
  %result = call i32 @julia.cancellation_point()
  call ptr addrspace(10) @next_object(ptr addrspace(11) %one), !julia.reset_safe !0
  br label %loop
}

; LateLowerGC accepts the load of a derived pointer if it finds the constant
; memory by the address. That is loaded from an alloca behind the point.
define void @test_changing_table_address(i64 %i0) {
entry:
; CHECK-LABEL: @test_changing_table_address
; CHECK: [[ADDRESS:%.*]] = load volatile ptr, ptr %address.saved
; CHECK-NEXT: [[RAW:%.*]] = load ptr, ptr [[ADDRESS]]
; CHECK-NEXT: [[FIELD:%.*]] = addrspacecast ptr [[RAW]] to ptr addrspace(11)
; CHECK-NEXT: call ptr addrspace(10) @next_object(ptr addrspace(11) [[FIELD]])
  %pgcstack = call ptr @julia.get_pgcstack()
  br label %loop
loop:
  %i = phi i64 [ %i0, %entry ], [ %inext, %loop ]
  %address = getelementptr inbounds [2 x ptr addrspace(11)], ptr @table, i64 0, i64 %i
  %result = call i32 @julia.cancellation_point()
  %field = load ptr addrspace(11), ptr %address
  call ptr addrspace(10) @next_object(ptr addrspace(11) %field), !julia.reset_safe !0
  %inext = call i64 @next_value(i64 %i), !julia.reset_safe !0
  br label %loop
}

; Nothing uses %obj and %owner behind the point, but they have to stay alive there.
define void @test_changing_preserved(ptr addrspace(11) %field) {
entry:
; CHECK-LABEL: @test_changing_preserved
; CHECK: %inner = getelementptr
; CHECK-NEXT: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK-NEXT: store volatile ptr addrspace(10) %obj, ptr %obj.preserved
; CHECK-NEXT: store volatile ptr addrspace(10) %owner, ptr %owner.preserved
; CHECK: cancel_pt_cont:
; CHECK-NEXT: call void @some_safe_call()
; CHECK-NEXT: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK-NEXT: store volatile ptr addrspace(10) null, ptr %obj.preserved
; CHECK-NEXT: store volatile ptr addrspace(10) null, ptr %owner.preserved
; CHECK-NEXT: br label %loop
  %pgcstack = call ptr @julia.get_pgcstack()
  br label %loop
loop:
  %obj = call ptr addrspace(10) @next_object(ptr addrspace(11) %field)
  %owner = call ptr addrspace(10) @next_object(ptr addrspace(11) %field)
  %owner_derived = addrspacecast ptr addrspace(10) %owner to ptr addrspace(11)
  %inner = getelementptr inbounds i8, ptr addrspace(11) %owner_derived, i64 8
  %token = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %obj, ptr addrspace(11) %inner)
  %result = call i32 @julia.cancellation_point()
  call void @some_safe_call(), !julia.reset_safe !0
  call void @llvm.julia.gc_preserve_end(token %token)
  br label %loop
}

; %x is only computed after the store has ended the region, so it is up to date
; in its slot whenever the region is found published. It has to be saved since
; LLVM may move the addition behind the point, where %i may have changed.
define void @test_changing_after_clear(i64 %i0, ptr %p) {
entry:
; CHECK-LABEL: @test_changing_after_clear
; CHECK: br i1 %region_live, label %cancel_pt_cont, label %cancel_establish
; CHECK: store volatile i64 %x, ptr %x.saved
; CHECK-NEXT: call i32 @{{.*}}setjmp
; CHECK: [[X:%.*]] = load volatile i64, ptr %x.saved
; CHECK-NEXT: %inext = call i64 @next_value(i64 [[X]])
  %pgcstack = call ptr @julia.get_pgcstack()
  br label %loop
loop:
  %i = phi i64 [ %i0, %entry ], [ %inext, %loop ]
  store i64 %i, ptr %p
  %x = add i64 %i, 1
  %result = call i32 @julia.cancellation_point()
  %inext = call i64 @next_value(i64 %x), !julia.reset_safe !0
  br label %loop
}

; A reset goes on from the point that was crossed last, which may be another one
; than that of the setjmp. %i is stored at the first point only, since it is the
; same at the second.
define void @test_two_points() {
entry:
; CHECK-LABEL: @test_two_points
; CHECK: store volatile i64 %i, ptr %i.saved
; CHECK-NEXT: store volatile i32 1, ptr %cancel_last_point
; CHECK: call i32 @{{.*}}setjmp
; CHECK-NEXT: store atomic volatile ptr %cancel_ucontext, ptr %reset_ctx_ptr release
; CHECK-NEXT: br label %cancel_landing
; CHECK: call void @some_unsafe_call()
; CHECK-NOT: %i.saved
; CHECK: store volatile i32 0, ptr %cancel_last_point
; CHECK: call i32 @{{.*}}setjmp
; CHECK-NEXT: store atomic volatile ptr %cancel_ucontext, ptr %reset_ctx_ptr release
; CHECK-NEXT: br label %cancel_landing
; CHECK: cancel_landing:
; CHECK: [[LAST:%.*]] = load volatile i32, ptr %cancel_last_point
; CHECK-NEXT: switch i32 [[LAST]], label %cancel_pt_cont [
; CHECK-NEXT: i32 1, label %cancel_pt_cont1
; CHECK: cancel_pt_cont:
; CHECK-NEXT: [[I:%.*]] = load volatile i64, ptr %i.saved
; CHECK-NEXT: %inext = call i64 @next_value(i64 [[I]])
  %pgcstack = call ptr @julia.get_pgcstack()
  br label %loop
loop:
  %i = phi i64 [ 0, %entry ], [ %inext, %loop ]
  %result1 = call i32 @julia.cancellation_point()
  call void @some_unsafe_call()
  %result2 = call i32 @julia.cancellation_point()
  %inext = call i64 @next_value(i64 %i), !julia.reset_safe !0
  br label %loop
}

; %x is computed only once, but does not dominate the block that both `setjmp`s
; lead to.
define void @test_two_branches(i1 %c) {
entry:
; CHECK-LABEL: @test_two_branches
; CHECK: store volatile i64 %x, ptr %x.saved
; CHECK: [[X:%.*]] = load volatile i64, ptr %x.saved
; CHECK-NEXT: call i64 @next_value(i64 [[X]])
  %pgcstack = call ptr @julia.get_pgcstack()
  br i1 %c, label %left, label %right
left:
  %x = call i64 @next_value(i64 0)
  %result1 = call i32 @julia.cancellation_point()
  call i64 @next_value(i64 %x), !julia.reset_safe !0
  ret void
right:
  %result2 = call i32 @julia.cancellation_point()
  ret void
}

; %memory is still needed behind the point when the next round overwrites it, so
; the region has to end before the call even though it is reset_safe.
define void @test_overwritten_memory() {
entry:
; CHECK-LABEL: @test_overwritten_memory
; CHECK: loop:
; CHECK-NEXT: store atomic volatile ptr null, ptr %reset_ctx_ptr monotonic
; CHECK-NEXT: fence syncscope("singlethread") seq_cst
; CHECK-NEXT: call void @fill(ptr %memory)
  %memory = alloca i64
  %pgcstack = call ptr @julia.get_pgcstack()
  br label %loop
loop:
  call void @fill(ptr %memory), !julia.reset_safe !0
  %result = call i32 @julia.cancellation_point()
  %x = load i64, ptr %memory
  call i64 @next_value(i64 %x), !julia.reset_safe !0
  br label %loop
}

!0 = !{}
