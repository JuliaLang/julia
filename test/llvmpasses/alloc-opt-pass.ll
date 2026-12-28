; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(AllocOpt)' -S %s | FileCheck %s --check-prefixes=CHECK,OPAQUE

@tag = external addrspace(10) global {}

; Test that the gc_preserve intrinsics are deleted directly.

; CHECK-LABEL: @preserve_branches
; OPAQUE: call ptr @julia.ptls_states()
; CHECK: L1:
; CHECK-NOT: @llvm.julia.gc_preserve_begin
; CHECK-NEXT: @external_function()
; CHECK-NEXT: br i1 %b2, label %L2, label %L3

; CHECK: L2:
; CHECK: @external_function()
; CHECK-NEXT: br label %L3

; CHECK: L3:
define void @preserve_branches(ptr %fptr, i1 %b, i1 %b2) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %ptls_i8 = bitcast ptr %ptls to ptr
  br i1 %b, label %L1, label %L3

L1:                                               ; preds = %0
  %v = call noalias ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls_i8, i64 8, ptr addrspace(10) @tag)
  %tok = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) nonnull %v)
  call void @external_function()
  br i1 %b2, label %L2, label %L3

L2:                                               ; preds = %L1
  call void @external_function()
  br label %L3

L3:                                               ; preds = %L2, %L1, %0
  ret void
}
; CHECK-LABEL: }{{$}}

; CHECK-LABEL: @preserve_branches2
; OPAQUE: call ptr @julia.ptls_states()
; CHECK: L1:
; OPAQUE-NEXT: @llvm.julia.gc_preserve_begin{{.*}}ptr addrspace(10) %v2
; CHECK-NEXT: @external_function()
; CHECK-NEXT: br i1 %b2, label %L2, label %L3

; CHECK: L2:
; CHECK: @external_function()
; CHECK-NEXT: br label %L3

; CHECK: L3:
define void @preserve_branches2(ptr %fptr, i1 %b, i1 %b2) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %ptls_i8 = bitcast ptr %ptls to ptr
  %v2 = call ptr addrspace(10) @external_function2()
  br i1 %b, label %L1, label %L3

L1:                                               ; preds = %0
  %v = call noalias ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls_i8, i64 8, ptr addrspace(10) @tag)
  %tok = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %v, ptr addrspace(10) nonnull %v2)
  call void @external_function()
  br i1 %b2, label %L2, label %L3

L2:                                               ; preds = %L1
  call void @external_function()
  br label %L3

L3:                                               ; preds = %L2, %L1, %0
  ret void
}
; CHECK-LABEL: }{{$}}

declare void @external_function()

declare ptr addrspace(10) @external_function2()

; Keep forwarding the tag through `julia.typeof` when an escaping allocation cannot be eliminated.
; CHECK-LABEL: @typeof_escaping_alloc(
; CHECK: %obj = call noalias ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 8, ptr addrspace(10) %tag)
; CHECK: call void @escape_alloc(ptr addrspace(10) %obj)
; CHECK-NOT: @julia.typeof
; CHECK-NEXT: ret ptr addrspace(10) %tag
define ptr addrspace(10) @typeof_escaping_alloc(ptr %ptls, ptr addrspace(10) %tag) {
  %obj = call noalias ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 8, ptr addrspace(10) %tag)
  call void @escape_alloc(ptr addrspace(10) %obj)
  %type = call ptr addrspace(10) @julia.typeof(ptr addrspace(10) %obj)
  ret ptr addrspace(10) %type
}

declare void @escape_alloc(ptr addrspace(10))

declare ptr addrspace(10) @julia.typeof(ptr addrspace(10))

; `julia.objref_slot` doesn't keep an object on the heap, nor does a memset with 0.
; CHECK-LABEL: @objref_slot(
; CHECK-NOT: @julia.gc_alloc_obj
; CHECK: ret ptr addrspace(10) %ref
define ptr addrspace(10) @objref_slot(ptr %ptls, ptr addrspace(10) %ref) {
  %obj = call noalias ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 16, ptr addrspace(10) @tag)
  %data = addrspacecast ptr addrspace(10) %obj to ptr addrspace(11)
  call void @llvm.memset.p11.i64(ptr addrspace(11) align 8 %data, i8 0, i64 16, i1 false)
  %field = getelementptr inbounds i8, ptr addrspace(11) %data, i64 8
  store ptr addrspace(10) %ref, ptr addrspace(11) %field, align 8
  %slot = call ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %field)
  %x = load ptr addrspace(10), ptr addrspace(11) %slot, align 8
  ret ptr addrspace(10) %x
}

; These objects have numbers where another type has a reference. On the stack, or without the call,
; LLVM would know that it can load the reference in front of the check.
; CHECK-LABEL: @objref_slot_store(
; CHECK: @julia.gc_alloc_obj
; CHECK: %slot = call ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %data)
; CHECK: load ptr addrspace(10), ptr addrspace(11) %slot
define ptr addrspace(10) @objref_slot_store(ptr %ptls, i64 %n, i1 %check) {
  %obj = call noalias ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 8, ptr addrspace(10) @tag)
  %data = addrspacecast ptr addrspace(10) %obj to ptr addrspace(11)
  store i64 %n, ptr addrspace(11) %data, align 8
  br i1 %check, label %other, label %exit
other:
  %slot = call ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %data)
  %x = load ptr addrspace(10), ptr addrspace(11) %slot, align 8
  br label %exit
exit:
  %y = phi ptr addrspace(10) [ %x, %other ], [ null, %0 ]
  ret ptr addrspace(10) %y
}

; CHECK-LABEL: @objref_slot_memset(
; CHECK: @julia.gc_alloc_obj
; CHECK: %slot = call ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %data)
; CHECK: load ptr addrspace(10), ptr addrspace(11) %slot
define ptr addrspace(10) @objref_slot_memset(ptr %ptls, i8 %n, i1 %check) {
  %obj = call noalias ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 32, ptr addrspace(10) @tag)
  %data = addrspacecast ptr addrspace(10) %obj to ptr addrspace(11)
  call void @llvm.memset.p11.i64(ptr addrspace(11) align 8 %data, i8 %n, i64 32, i1 false)
  br i1 %check, label %other, label %exit
other:
  %slot = call ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %data)
  %x = load ptr addrspace(10), ptr addrspace(11) %slot, align 8
  br label %exit
exit:
  %y = phi ptr addrspace(10) [ %x, %other ], [ null, %0 ]
  ret ptr addrspace(10) %y
}

declare ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11))


; CHECK-LABEL: @legal_int_types
; Test that allocations use i64 chunks (capped at 64 bits for backend compatibility)
; A 12-byte allocation rounds up to 16 bytes, giving [2 x i64]
; CHECK: alloca [2 x i64], align 16
; CHECK: call void @llvm.memset.p0.i64(ptr align 16 %var1,
; CHECK: ret void
define void @legal_int_types() {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %ptls_i8 = bitcast ptr %ptls to ptr
  %var1 = call ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls_i8, i64 12, ptr addrspace(10) @tag)
  %var2 = addrspacecast ptr addrspace(10) %var1 to ptr addrspace(11)
  %var3 = call ptr @julia.pointer_from_objref(ptr addrspace(11) %var2)
  ret void
}
; CHECK-LABEL: }{{$}}


; CHECK-LABEL: @memref_collision
; OPAQUE: call ptr @julia.ptls_states()
; OPAQUE-NOT: store ptr
; CHECK: store i
; OPAQUE-NOT: store ptr
; CHECK: L1:
; OPAQUE: load ptr
; CHECK: L2:
; CHECK: load i
define void @memref_collision(i64 %x) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %ptls_i8 = bitcast ptr %ptls to ptr
  %v = call noalias ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls_i8, i64 8, ptr addrspace(10) @tag)
  %v_p = bitcast ptr addrspace(10) %v to ptr addrspace(10)
  store i64 %x, ptr addrspace(10) %v_p, align 4
  br i1 false, label %L1, label %L2

L1:                                               ; preds = %0
  %v1 = bitcast ptr addrspace(10) %v to ptr addrspace(10)
  %v1_x = load ptr addrspace(10), ptr addrspace(10) %v1, align 8
  ret void

L2:                                               ; preds = %0
  %v2 = bitcast ptr addrspace(10) %v to ptr addrspace(10)
  %v2_x = load i64, ptr addrspace(10) %v2, align 4
  ret void
}

; CHECK-LABEL: }{{$}}

; CHECK-LABEL: @lifetime_no_preserve_end
; CHECK: alloca
; CHECK-NOT: call token(...) @llvm.julia.gc_preserve_begin
; CHECK: call void @llvm.lifetime.start
; CHECK: call void @llvm.memset.p0.i64(ptr align 16 %v,
; CHECK-NOT: call void @llvm.lifetime.end
define void @lifetime_no_preserve_end(ptr noalias nocapture noundef nonnull sret({}) %0) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %ptls_i8 = bitcast ptr %ptls to ptr
  %v = call noalias ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls_i8, i64 8, ptr addrspace(10) @tag)
  %token = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %v)
  %v_derived = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  %ptr = call nonnull ptr @julia.pointer_from_objref(ptr addrspace(11) %v_derived)
  %ptr_raw = bitcast ptr %ptr to ptr
  call void @external_function()
  %ret_raw = bitcast ptr %0 to ptr
  call void @llvm.memcpy.p0.p0.i64(ptr align 8 %ret_raw, ptr align 8 %ptr_raw, i64 0, i1 false)
  %ret_raw2 = bitcast ptr %0 to ptr
  ret void
}
; CHECK-LABEL: }{{$}}


; The object stays alive in the outer region when the inner one has ended.
; CHECK-LABEL: @lifetime_nested_preserve
; CHECK: call void @llvm.lifetime.start
; CHECK-NOT: call void @llvm.lifetime.end
define void @lifetime_nested_preserve(ptr %ptls) {
  %v = call noalias ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 8, ptr addrspace(10) @tag)
  %v11 = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  %p = call ptr @julia.pointer_from_objref(ptr addrspace(11) %v11)
  %outer = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %v)
  %inner = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %v)
  br label %next

next:
  call void @llvm.julia.gc_preserve_end(token %inner)
  call void @external_function()
  ret void
}
; CHECK-LABEL: }{{$}}

; %join is still in the region if it is reached from %loop, so the lifetime can't end there. It
; ends where the next iteration starts.
; CHECK-LABEL: @lifetime_preserve_end_on_one_path
; CHECK: loop:
; CHECK-NEXT: call void @llvm.lifetime.end
; CHECK-NEXT: call void @llvm.lifetime.start
; CHECK-NOT: call void @llvm.lifetime.end
define void @lifetime_preserve_end_on_one_path(ptr %ptls, i1 %b) {
  br label %loop

loop:
  %v = call noalias ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 8, ptr addrspace(10) @tag)
  %v11 = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  %p = call ptr @julia.pointer_from_objref(ptr addrspace(11) %v11)
  %token = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %v)
  br i1 %b, label %end, label %join

end:
  call void @llvm.julia.gc_preserve_end(token %token)
  br i1 %b, label %loop, label %after

after:
  br label %join

join:
  call void @external_function()
  br label %join
}
; CHECK-LABEL: }{{$}}

; CHECK-LABEL: @initializers
; Small allocations (1, 2, 3 bytes) all round up to 8 bytes, giving i64
; CHECK-DAG: alloca i64, align 16
; CHECK-DAG: call void @llvm.memset.p0.i64(ptr align 16 %var1,
; CHECK-DAG: call void @llvm.memset.p0.i64(ptr align 16 %var7,
; CHECK: ret void
define void @initializers() {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %ptls_i8 = bitcast ptr %ptls to ptr
  %var1 = call ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls_i8, i64 1, ptr addrspace(10) @tag) #4
  %var2 = addrspacecast ptr addrspace(10) %var1 to ptr addrspace(11)
  %var3 = call ptr @julia.pointer_from_objref(ptr addrspace(11) %var2)
  %var4 = call ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls_i8, i64 2, ptr addrspace(10) @tag) #7
  %var5 = addrspacecast ptr addrspace(10) %var4 to ptr addrspace(11)
  %var6 = call ptr @julia.pointer_from_objref(ptr addrspace(11) %var5)
  %var7 = call ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls_i8, i64 3, ptr addrspace(10) @tag) #1
  %var8 = addrspacecast ptr addrspace(10) %var7 to ptr addrspace(11)
  %var9 = call ptr @julia.pointer_from_objref(ptr addrspace(11) %var8)
  ret void
}
; CHECK-LABEL: }{{$}}

; Test that the pass handles dead basic blocks with references to the allocation
; CHECK-LABEL: @nopreds
; CHECK: alloca i8, i64 0, align 1
; CHECK: call void @llvm.lifetime.start
define swiftcc { ptr addrspace(10), i8 } @nopreds() {
top:
  %0 = call ptr addrspace(10) @julia.gc_alloc_obj(ptr null, i64 0, ptr addrspace(10) null)
  %1 = addrspacecast ptr addrspace(10) %0 to ptr addrspace(11)
  br label %common.ret

common.ret:                                       ; preds = %union_move9, %top
  ret { ptr addrspace(10), i8 } zeroinitializer

union_move9:                                      ; No predecessors!
  call void @llvm.memcpy.p0.p11.i64(ptr null, ptr addrspace(11) %1, i64 0, i1 false)
  br label %common.ret
}
; CHECK-LABEL: }{{$}}

@0 = private unnamed_addr constant ptr inttoptr (i64 4373799056 to ptr), !julia.constgv !0
@1 = private unnamed_addr constant i64 0, align 8

; CHECK-LABEL: @cmpxchg
; CHECK: alloca
; CHECK: alloca
; CHECK:  %20 = cmpxchg ptr %2,
define swiftcc i64 @"cmpxchg"(ptr nonnull swiftself "gcstack" %0) #0 {
  %2 = alloca i64, align 16
  %3 = call ptr @julia.get_pgcstack()
  %4 = getelementptr inbounds i8, ptr %3, i32 -152
  %5 = getelementptr inbounds i8, ptr %4, i32 168
  %6 = load ptr, ptr %5, align 8, !tbaa !4
  %7 = getelementptr inbounds i8, ptr %6, i32 16
  %8 = load ptr, ptr %7, align 8, !tbaa !8, !invariant.load !0
  fence syncscope("singlethread") seq_cst
  call void @julia.safepoint(ptr %8)
  fence syncscope("singlethread") seq_cst
  %9 = load ptr, ptr @0, align 8, !tbaa !8, !invariant.load !0, !alias.scope !10, !noalias !13, !nonnull !0, !dereferenceable !18, !align !19
  %10 = ptrtoint ptr %9 to i64
  %11 = inttoptr i64 %10 to ptr
  %12 = getelementptr inbounds i8, ptr %3, i32 -152
  %13 = addrspacecast ptr %11 to ptr addrspace(10)
  call void @llvm.lifetime.start.p0(i64 8, ptr %2)
  %14 = call noalias nonnull align 8 dereferenceable(8) ptr addrspace(10) @julia.gc_alloc_obj(ptr %12, i64 8, ptr addrspace(10) %13) #7
  %15 = addrspacecast ptr addrspace(10) %14 to ptr addrspace(11)
  call void @llvm.memcpy.p11.p0.i64(ptr addrspace(11) align 8 %15, ptr align 8 @1, i64 8, i1 false), !tbaa !20, !alias.scope !23, !noalias !24
  %16 = addrspacecast ptr addrspace(10) %14 to ptr addrspace(11)
  %17 = load atomic i64, ptr addrspace(11) %16 monotonic, align 8, !tbaa !25, !alias.scope !23, !noalias !24
  br label %19

18:                                               ; preds = %19
  ret i64 %21

19:                                               ; preds = %19, %1
  %20 = phi i64 [ %17, %1 ], [ %23, %19 ]
  %21 = call swiftcc i64 @"jlsys_+_47"(ptr nonnull swiftself "gcstack" %3, i64 signext %20, i64 signext 1)
  %22 = cmpxchg ptr addrspace(11) %16, i64 %20, i64 %21 seq_cst monotonic, align 8, !tbaa !25, !alias.scope !23, !noalias !24
  %23 = extractvalue { i64, i1 } %22, 0
  %24 = extractvalue { i64, i1 } %22, 1
  br i1 %24, label %18, label %19
}

; CHECK-LABEL: }{{$}}
; CHECK-LABEL: @atomicrmw
; CHECK: alloca
; CHECK: alloca
; CHECK: atomicrmw xchg ptr %2,
define swiftcc i64 @"atomicrmw"(ptr nonnull swiftself "gcstack" %0) #0 {
  %2 = alloca i64, align 16
  %3 = call ptr @julia.get_pgcstack()
  %4 = getelementptr inbounds i8, ptr %3, i32 -152
  %5 = getelementptr inbounds i8, ptr %4, i32 168
  %6 = load ptr, ptr %5, align 8, !tbaa !4
  %7 = getelementptr inbounds i8, ptr %6, i32 16
  %8 = load ptr, ptr %7, align 8, !tbaa !8, !invariant.load !0
  fence syncscope("singlethread") seq_cst
  call void @julia.safepoint(ptr %8)
  fence syncscope("singlethread") seq_cst
  %9 = load ptr, ptr @0, align 8, !tbaa !8, !invariant.load !0, !alias.scope !10, !noalias !13, !nonnull !0, !dereferenceable !18, !align !19
  %10 = ptrtoint ptr %9 to i64
  %11 = inttoptr i64 %10 to ptr
  %12 = getelementptr inbounds i8, ptr %3, i32 -152
  %13 = addrspacecast ptr %11 to ptr addrspace(10)
  call void @llvm.lifetime.start.p0(i64 8, ptr %2)
  %14 = call noalias nonnull align 8 dereferenceable(8) ptr addrspace(10) @julia.gc_alloc_obj(ptr %12, i64 8, ptr addrspace(10) %13) #7
  %15 = addrspacecast ptr addrspace(10) %14 to ptr addrspace(11)
  call void @llvm.memcpy.p11.p0.i64(ptr addrspace(11) align 8 %15, ptr align 8 @1, i64 8, i1 false), !tbaa !20, !alias.scope !23, !noalias !24
  %16 = addrspacecast ptr addrspace(10) %14 to ptr addrspace(11)
  %17 = load atomic i64, ptr addrspace(11) %16 monotonic, align 8, !tbaa !25, !alias.scope !23, !noalias !24
  %18 = call swiftcc i64 @"jlsys_+_47"(ptr nonnull swiftself "gcstack" %3, i64 signext %17, i64 signext 1)
  %19 = atomicrmw xchg ptr addrspace(11) %16, i64 %18 seq_cst, align 8, !tbaa !25, !alias.scope !23, !noalias !24                                    ; preds = %19
  ret i64 %19
}

; Test that an allocation used as the value operand of atomicrmw escapes
; CHECK-LABEL: @atomicrmw_obj_val_escape
; CHECK: call{{.*}}@julia.gc_alloc_obj
; CHECK: ret void
define void @atomicrmw_obj_val_escape(ptr addrspace(10) %holder) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %v = call noalias nonnull align 8 dereferenceable(8) ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 8, ptr addrspace(10) @tag) #7
  %v_derived = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store ptr addrspace(10) null, ptr addrspace(11) %v_derived, align 8, !tbaa !20
  %holder_derived = addrspacecast ptr addrspace(10) %holder to ptr addrspace(11)
  %old = atomicrmw xchg ptr addrspace(11) %holder_derived, ptr addrspace(10) %v seq_cst, align 8, !tbaa !20
  ret void
}
; CHECK-LABEL: }{{$}}

; Test that an objref field is not falsely marked as multiloc on first access
; CHECK-LABEL: @objref_no_multiloc
; CHECK-NOT: @julia.gc_alloc_obj
; CHECK: ret ptr addrspace(10) %val
define ptr addrspace(10) @objref_no_multiloc(ptr addrspace(10) %val) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %v = call noalias nonnull align 8 dereferenceable(8) ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 8, ptr addrspace(10) @tag) #7
  %v_derived = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store ptr addrspace(10) %val, ptr addrspace(11) %v_derived, align 8, !tbaa !20
  %tok = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %v)
  %loaded = load ptr addrspace(10), ptr addrspace(11) %v_derived, align 8, !tbaa !20
  call void @llvm.julia.gc_preserve_end(token %tok)
  ret ptr addrspace(10) %loaded
}
; CHECK-LABEL: }{{$}}

; Test that a `gc_preserve_begin` that must not be duplicated stays so with other operands
; CHECK-LABEL: @preserve_noduplicate
; CHECK-NOT: @julia.gc_alloc_obj
; CHECK: call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %val) [[NODUP:#[0-9]+]]
; CHECK: ret void
define void @preserve_noduplicate(ptr addrspace(10) %val) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %v = call noalias nonnull align 8 dereferenceable(8) ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 8, ptr addrspace(10) @tag) #7
  %v_derived = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store ptr addrspace(10) %val, ptr addrspace(11) %v_derived, align 8, !tbaa !20
  %w = call noalias ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 8, ptr addrspace(10) @tag) #7
  %tok = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) nonnull %w, ptr addrspace(10) %v) noduplicate
  call void @external_function()
  ret void
}
; CHECK-LABEL: }{{$}}

; Test that an allocation with ref fields and an escaped address stays on the heap.
; pointer_from_objref sets addrescaped; the ref store sets has_ref.
; moveToStack with has_ref would create alloca T_prjlvalue[], causing the GC to
; scan all slots as pointers, but non-ref data may be written through the escaped address.
; CHECK-LABEL: @ref_with_addrescaped_no_stack
; CHECK: call{{.*}}@julia.gc_alloc_obj
; CHECK: ret void
define void @ref_with_addrescaped_no_stack(ptr addrspace(10) %val) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %v = call noalias nonnull align 8 dereferenceable(16) ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 16, ptr addrspace(10) @tag) #7
  %v_derived = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store ptr addrspace(10) %val, ptr addrspace(11) %v_derived, align 8, !tbaa !20
  %raw = call ptr @julia.pointer_from_objref(ptr addrspace(11) %v_derived)
  %tok = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %v)
  call void @external_function()
  call void @llvm.julia.gc_preserve_end(token %tok)
  ret void
}
; CHECK-LABEL: }{{$}}

; Test that higher alignment from the original allocation is inherited
; 8 bytes with 32-byte alignment uses i64 (element size capped at 64 bits)
; CHECK-LABEL: @align_inherit
; CHECK: alloca i64, align 32
; CHECK: ret void
define void @align_inherit() {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %ptls_i8 = bitcast ptr %ptls to ptr
  %var1 = call align 32 ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls_i8, i64 8, ptr addrspace(10) @tag)
  %var2 = addrspacecast ptr addrspace(10) %var1 to ptr addrspace(11)
  %var3 = call ptr @julia.pointer_from_objref(ptr addrspace(11) %var2)
  ret void
}
; CHECK-LABEL: }{{$}}

; Test that 8-byte allocation uses i64 with GC alignment
; CHECK-LABEL: @legal_int_i64
; CHECK: alloca i64, align 16
; CHECK: ret void
define void @legal_int_i64() {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %ptls_i8 = bitcast ptr %ptls to ptr
  %var1 = call ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls_i8, i64 8, ptr addrspace(10) @tag)
  %var2 = addrspacecast ptr addrspace(10) %var1 to ptr addrspace(11)
  %var3 = call ptr @julia.pointer_from_objref(ptr addrspace(11) %var2)
  ret void
}
; CHECK-LABEL: }{{$}}

; Test that atomicrmw on a non-escaping ref field is lowered to load+store
; CHECK-LABEL: @atomicrmw_ref_split
; CHECK-NOT: @julia.gc_alloc_obj
; CHECK-NOT: atomicrmw
; CHECK: ret ptr addrspace(10)
define ptr addrspace(10) @atomicrmw_ref_split(ptr addrspace(10) %val) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %v = call noalias nonnull align 8 dereferenceable(8) ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 8, ptr addrspace(10) @tag) #7
  %v_derived = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store ptr addrspace(10) null, ptr addrspace(11) %v_derived, align 8, !tbaa !20
  %tok = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %v)
  %old = atomicrmw xchg ptr addrspace(11) %v_derived, ptr addrspace(10) %val seq_cst, align 8, !tbaa !20
  call void @llvm.julia.gc_preserve_end(token %tok)
  ret ptr addrspace(10) %old
}
; CHECK-LABEL: }{{$}}

; Test that two disjoint objref fields (offsets 0 and 8) stay separate fields.
; Regression test for the buggy version of AllocUseInfo::getField that would
; merge these into a single multiloc=1 field and fail to promote the allocation
; to an alloca.
; CHECK-LABEL: @two_objref_fields_no_merge
; CHECK-NOT: @julia.gc_alloc_obj
; CHECK: ret ptr addrspace(10)
define ptr addrspace(10) @two_objref_fields_no_merge(ptr addrspace(10) %a, ptr addrspace(10) %b) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %v = call noalias nonnull align 8 dereferenceable(16) ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 16, ptr addrspace(10) @tag) #7
  %v_derived = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store ptr addrspace(10) %a, ptr addrspace(11) %v_derived, align 8, !tbaa !20
  %f1 = getelementptr inbounds i8, ptr addrspace(11) %v_derived, i64 8
  store ptr addrspace(10) %b, ptr addrspace(11) %f1, align 8, !tbaa !20
  %tok = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %v)
  %l0 = load ptr addrspace(10), ptr addrspace(11) %v_derived, align 8, !tbaa !20
  %l1 = load ptr addrspace(10), ptr addrspace(11) %f1, align 8, !tbaa !20
  call void @llvm.julia.gc_preserve_end(token %tok)
  ret ptr addrspace(10) %l1
}
; CHECK-LABEL: }{{$}}

; A memset that begins in a field without any other use still sets the fields behind it.
; CHECK-LABEL: @memset_unused_field
; CHECK-NOT: @julia.gc_alloc_obj
; CHECK: call void @llvm.memset.p0.i64(ptr [[LAST:%.*]], i8 0, i64 8, i1 false)
; CHECK: [[Y:%.*]] = load i64, ptr [[LAST]]
; CHECK: add i64 {{.*}}, [[Y]]
define i64 @memset_unused_field(ptr %ptls) {
  %v = call noalias ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 24, ptr addrspace(10) @tag) #7
  %first = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store i64 1, ptr addrspace(11) %first, align 8
  %unused = getelementptr inbounds i8, ptr addrspace(11) %first, i64 8
  call void @llvm.memset.p11.i64(ptr addrspace(11) align 8 %unused, i8 0, i64 16, i1 false)
  %last = getelementptr inbounds i8, ptr addrspace(11) %first, i64 16
  %x = load i64, ptr addrspace(11) %first, align 8
  %y = load i64, ptr addrspace(11) %last, align 8
  %sum = add i64 %x, %y
  ret i64 %sum
}
; CHECK-LABEL: }{{$}}

; An object isn't split if a memset sets only a part of a reference.
; CHECK-LABEL: @memset_partial_objref
; CHECK: @julia.gc_alloc_obj
; CHECK: call void @llvm.memset.p11.i64(ptr {{.*}}, i8 0, i64 12, i1 false)
; CHECK: ret ptr
define ptr addrspace(10) @memset_partial_objref(ptr %ptls, ptr addrspace(10) %a) {
  %v = call noalias ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 24, ptr addrspace(10) @tag) #7
  %first = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  %x = load i64, ptr addrspace(11) %first, align 8
  %unused = getelementptr inbounds i8, ptr addrspace(11) %first, i64 8
  %ref = getelementptr inbounds i8, ptr addrspace(11) %first, i64 16
  store ptr addrspace(10) %a, ptr addrspace(11) %ref, align 8
  call void @llvm.memset.p11.i64(ptr addrspace(11) align 8 %unused, i8 0, i64 12, i1 false)
  %y = load ptr addrspace(10), ptr addrspace(11) %ref, align 8
  ret ptr addrspace(10) %y
}
; CHECK-LABEL: }{{$}}

; An object whose fields are all references, read at an unknown offset, is moved to the
; stack whole. Its slots are cleared where it was allocated, every time, since the fields
; it leaves undefined are otherwise only cleared when the GC lowers the allocation.
; CHECK-LABEL: @refs_unknown_offset
; CHECK: %v = alloca ptr addrspace(10), i64 2, align 16
; CHECK: loop:
; CHECK: call void @llvm.lifetime.start.p0({{.*}}ptr %v)
; CHECK-NEXT: call void @llvm.memset.p0.i64(ptr align 16 %v, i8 0, i64 16, i1 false)
; CHECK: load atomic ptr addrspace(10), ptr %fld unordered, align 8
; CHECK-LABEL: }{{$}}
define void @refs_unknown_offset(i64 %i) {
top:
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  br label %loop
loop:
  %k = phi i64 [ 0, %top ], [ %k1, %loop ]
  %v = call noalias nonnull align 8 dereferenceable(16) ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 16, ptr addrspace(10) @tag) #4 [ "julia.gc_alloc_ptr_offsets"(i64 0, i64 8) ]
  %v_derived = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  %fld = getelementptr [8 x i8], ptr addrspace(11) %v_derived, i64 %i
  %ref = load atomic ptr addrspace(10), ptr addrspace(11) %fld unordered, align 8
  call void @escape_alloc(ptr addrspace(10) %ref)
  %k1 = add i64 %k, 1
  %done = icmp eq i64 %k1, 2
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; Unless the allocation is marked uninitialized (all fields are stored right after it).
; CHECK-LABEL: @refs_unknown_offset_uninitialized
; CHECK: %v = alloca ptr addrspace(10), i64 2, align 16
; CHECK-NOT: @llvm.memset
; CHECK: load atomic ptr addrspace(10), ptr %fld unordered, align 8
; CHECK-NOT: @llvm.memset
; CHECK-LABEL: }{{$}}
define void @refs_unknown_offset_uninitialized(i64 %i, ptr addrspace(10) %a, ptr addrspace(10) %b) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %v = call noalias nonnull align 8 dereferenceable(16) ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 16, ptr addrspace(10) @tag) #7 [ "julia.gc_alloc_ptr_offsets"(i64 0, i64 8) ]
  %v_derived = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store atomic ptr addrspace(10) %a, ptr addrspace(11) %v_derived release, align 8
  %f1 = getelementptr inbounds i8, ptr addrspace(11) %v_derived, i64 8
  store atomic ptr addrspace(10) %b, ptr addrspace(11) %f1 release, align 8
  %fld = getelementptr [8 x i8], ptr addrspace(11) %v_derived, i64 %i
  %ref = load atomic ptr addrspace(10), ptr addrspace(11) %fld unordered, align 8
  call void @escape_alloc(ptr addrspace(10) %ref)
  ret void
}

; A reference can be stored in an object without being visible as one: with a `memcpy`, or as an
; integer if the store is atomic. Only the object itself roots such a reference, so it stays on
; the heap if that can be needed later. The operand bundle tells where the references are.
; CHECK-LABEL: @refbits_memcpy_preserve
; CHECK: %v = call {{.*}}@julia.gc_alloc_obj
; CHECK: call void @llvm.memcpy
; CHECK: @llvm.julia.gc_preserve_begin(ptr addrspace(10) %v)
; CHECK-LABEL: }{{$}}
define void @refbits_memcpy_preserve(ptr %src) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %v = call noalias nonnull align 8 dereferenceable(16) ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 16, ptr addrspace(10) @tag) #7 [ "julia.gc_alloc_ptr_offsets"(i64 8) ]
  %v_derived = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  call void @llvm.memcpy.p11.p0.i64(ptr addrspace(11) align 8 %v_derived, ptr align 8 %src, i64 16, i1 false)
  %tok = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %v)
  call void @external_function()
  call void @llvm.julia.gc_preserve_end(token %tok)
  ret void
}

; CHECK-LABEL: @refbits_store_preserve
; CHECK: %v = call {{.*}}@julia.gc_alloc_obj
; CHECK: store atomic i64 %bits
; CHECK: @llvm.julia.gc_preserve_begin(ptr addrspace(10) %v)
; CHECK-LABEL: }{{$}}
define void @refbits_store_preserve(i64 %bits) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %v = call noalias nonnull align 8 dereferenceable(8) ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 8, ptr addrspace(10) @tag) #4 [ "julia.gc_alloc_ptr_offsets"(i64 0) ]
  %v_derived = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store atomic i64 %bits, ptr addrspace(11) %v_derived seq_cst, align 8
  %tok = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %v)
  call void @external_function()
  call void @llvm.julia.gc_preserve_end(token %tok)
  ret void
}

; CHECK-LABEL: @refbits_store_load
; CHECK: %v = call {{.*}}@julia.gc_alloc_obj
; CHECK: store atomic i64 %bits
; CHECK: load atomic i64
; CHECK-LABEL: }{{$}}
define i64 @refbits_store_load(i64 %bits) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %v = call noalias nonnull align 8 dereferenceable(8) ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 8, ptr addrspace(10) @tag) #4 [ "julia.gc_alloc_ptr_offsets"(i64 0) ]
  %v_derived = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store atomic i64 %bits, ptr addrspace(11) %v_derived seq_cst, align 8
  call void @external_function()
  %load = load atomic i64, ptr addrspace(11) %v_derived seq_cst, align 8
  ret i64 %load
}

; The reference is stored, but never needed.
; CHECK-LABEL: @refbits_unused
; CHECK-NOT: @julia.gc_alloc_obj
; CHECK: call void @llvm.memcpy
; CHECK-NOT: @julia.gc_alloc_obj
; CHECK-LABEL: }{{$}}
define i64 @refbits_unused(ptr %src) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %v = call noalias nonnull align 8 dereferenceable(16) ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 16, ptr addrspace(10) @tag) #7 [ "julia.gc_alloc_ptr_offsets"(i64 8) ]
  %v_derived = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  call void @llvm.memcpy.p11.p0.i64(ptr addrspace(11) align 8 %v_derived, ptr align 8 %src, i64 16, i1 false)
  call void @external_function()
  %load = load i64, ptr addrspace(11) %v_derived, align 8
  ret i64 %load
}

; This integer is not at the offset of a reference.
; CHECK-LABEL: @bits_store_preserve
; CHECK: [[SLOT:%.*]] = alloca i64
; CHECK-NOT: @julia.gc_alloc_obj
; CHECK: store i64 %bits, ptr [[SLOT]]
; CHECK: call token (...) @llvm.julia.gc_preserve_begin()
; CHECK: load i64, ptr [[SLOT]]
; CHECK-LABEL: }{{$}}
define i64 @bits_store_preserve(i64 %bits) {
  %pgcstack = call ptr @julia.get_pgcstack()
  %ptls = call ptr @julia.ptls_states()
  %v = call noalias nonnull align 8 dereferenceable(16) ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 16, ptr addrspace(10) @tag) #4 [ "julia.gc_alloc_ptr_offsets"(i64 8) ]
  %v_derived = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store i64 %bits, ptr addrspace(11) %v_derived, align 8
  %tok = call token (...) @llvm.julia.gc_preserve_begin(ptr addrspace(10) %v)
  call void @external_function()
  call void @llvm.julia.gc_preserve_end(token %tok)
  %load = load i64, ptr addrspace(11) %v_derived, align 8
  ret i64 %load
}

declare ptr @julia.ptls_states()

declare ptr @julia.pointer_from_objref(ptr addrspace(11))

declare token @llvm.julia.gc_preserve_begin(...)

declare void @llvm.julia.gc_preserve_end(token)

declare ptr @julia.get_pgcstack()

; Function Attrs: mustprogress nounwind willreturn memory(inaccessiblemem: readwrite)
declare nonnull align 8 dereferenceable(8) ptr addrspace(10) @ijl_box_int64(i64 signext) #2

; Function Attrs: memory(argmem: readwrite, inaccessiblemem: readwrite)
declare void @julia.safepoint(ptr) #3

; Function Attrs: mustprogress nounwind willreturn allockind("alloc") allocsize(1) memory(argmem: read, inaccessiblemem: readwrite)
declare noalias nonnull ptr addrspace(10) @julia.gc_alloc_obj(ptr, i64, ptr addrspace(10)) #4

; Function Attrs: nocallback nofree nounwind willreturn memory(argmem: readwrite)
declare void @llvm.memcpy.p11.p0.i64(ptr addrspace(11) noalias nocapture writeonly, ptr noalias nocapture readonly, i64, i1 immarg) #5

; Function Attrs: nocallback nofree nounwind willreturn memory(argmem: readwrite)
declare void @llvm.memcpy.p0.p11.i64(ptr noalias nocapture writeonly, ptr addrspace(11) noalias nocapture readonly, i64, i1 immarg) #5

; Function Attrs: nocallback nofree nounwind willreturn memory(argmem: readwrite)
declare void @llvm.memcpy.p0.p0.i64(ptr noalias nocapture writeonly, ptr noalias nocapture readonly, i64, i1 immarg) #5

declare swiftcc i64 @"jlsys_+_47"(ptr nonnull swiftself, i64 signext, i64 signext) #0

; Function Attrs: nocallback nofree nosync nounwind willreturn memory(argmem: readwrite)
declare void @llvm.lifetime.start.p0(i64 immarg, ptr nocapture) #6

; Function Attrs: nocallback nofree nosync nounwind willreturn memory(argmem: readwrite)
declare void @llvm.lifetime.end.p0(i64 immarg, ptr nocapture) #6

attributes #0 = { "probe-stack"="inline-asm" }
attributes #1 = { nounwind willreturn allockind("alloc,zeroed") allocsize(1) memory(argmem: read, inaccessiblemem: readwrite) }
attributes #2 = { mustprogress nounwind willreturn memory(inaccessiblemem: readwrite) }
attributes #3 = { memory(argmem: readwrite, inaccessiblemem: readwrite) }
attributes #4 = { mustprogress nounwind willreturn allockind("alloc") allocsize(1) memory(argmem: read, inaccessiblemem: readwrite) }
attributes #5 = { nocallback nofree nounwind willreturn memory(argmem: readwrite) }
attributes #6 = { nocallback nofree nosync nounwind willreturn memory(argmem: readwrite) }
attributes #7 = { nounwind willreturn allockind("alloc,uninitialized") allocsize(1) memory(argmem: read, inaccessiblemem: readwrite) }
attributes #8 = { nounwind willreturn memory(inaccessiblemem: readwrite) }

!llvm.module.flags = !{!1, !2, !3}

!0 = !{}
!1 = !{i32 2, !"Dwarf Version", i32 4}
!2 = !{i32 2, !"Debug Info Version", i32 3}
!3 = !{i32 2, !"julia.optlevel", i32 2}
!4 = !{!5, !5, i64 0}
!5 = !{!"jtbaa_gcframe", !6, i64 0}
!6 = !{!"jtbaa", !7, i64 0}
!7 = !{!"jtbaa"}
!8 = !{!9, !9, i64 0, i64 1}
!9 = !{!"jtbaa_const", !6, i64 0}
!10 = !{!11}
!11 = !{!"jnoalias_const", !12}
!12 = !{!"jnoalias"}
!13 = !{!14, !15, !16, !17}
!14 = !{!"jnoalias_gcframe", !12}
!15 = !{!"jnoalias_stack", !12}
!16 = !{!"jnoalias_data", !12}
!17 = !{!"jnoalias_typemd", !12}
!18 = !{i64 56}
!19 = !{i64 16}
!20 = !{!21, !21, i64 0}
!21 = !{!"jtbaa_value", !22, i64 0}
!22 = !{!"jtbaa_data", !6, i64 0}
!23 = !{!16}
!24 = !{!14, !15, !17, !11}
!25 = !{!26, !26, i64 0}
!26 = !{!"jtbaa_mutab", !21, i64 0}


; Eliminating a child allocation must preserve the barrier for other written fields.
declare void @julia.field_write_barrier.p11(ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...)
declare void @julia.object_write_barrier(ptr addrspace(10), ...)

; CHECK-LABEL: @field_barrier_elided_child(
; CHECK-NOT: call {{.*}}@julia.gc_alloc_obj
; CHECK: call void {{.*}}@julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) null, ptr addrspace(11) %slot2, ptr addrspace(10) %child)
; CHECK-NEXT: store ptr addrspace(10) %child, ptr addrspace(11) %slot2
; CHECK-NEXT: ret void
define void @field_barrier_elided_child(ptr %ptls, ptr addrspace(10) %parent, ptr addrspace(10) %child) {
  %tmp = call ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 8, ptr addrspace(10) @tag)
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  %slot2 = getelementptr i8, ptr addrspace(11) %slot, i64 8
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %tmp, ptr addrspace(11) %slot2, ptr addrspace(10) %child)
  store ptr addrspace(10) %child, ptr addrspace(11) %slot2
  ret void
}

; CHECK-LABEL: @object_barrier_elided_child(
; CHECK-NOT: call {{.*}}@julia.gc_alloc_obj
; CHECK: call void {{.*}}@julia.object_write_barrier(ptr addrspace(10) %parent, ptr addrspace(10) null, ptr addrspace(10) %child)
; CHECK-NEXT: store ptr addrspace(10) %child, ptr addrspace(10) %parent
; CHECK-NEXT: ret void
define void @object_barrier_elided_child(ptr %ptls, ptr addrspace(10) %parent, ptr addrspace(10) %child) {
  %tmp = call ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 8, ptr addrspace(10) @tag)
  call void (ptr addrspace(10), ...) @julia.object_write_barrier(ptr addrspace(10) %parent, ptr addrspace(10) %tmp, ptr addrspace(10) %child)
  store ptr addrspace(10) %child, ptr addrspace(10) %parent
  ret void
}

; CHECK-LABEL: @field_barrier_elided_parent(
; CHECK-NEXT: ret void
define void @field_barrier_elided_parent(ptr %ptls, ptr addrspace(10) %child) {
  %parent = call ptr addrspace(10) @julia.gc_alloc_obj(ptr %ptls, i64 8, ptr addrspace(10) @tag)
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  store ptr addrspace(10) %child, ptr addrspace(11) %slot
  ret void
}

; CHECK: attributes [[NODUP]] = { noduplicate }
