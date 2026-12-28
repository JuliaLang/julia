; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(LateLowerGCFrame)' -S %s | FileCheck %s
; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(LateLowerGCFrame,FinalLowerGC),verify' -S %s | FileCheck %s --check-prefix=FINAL
; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(LateLowerGCFrame,FinalLowerGC,dse),verify' -S %s | FileCheck %s --check-prefix=FINAL-DSE

@tag = external addrspace(10) global {}, align 16

declare void @boxed_simple({} addrspace(10)*, {} addrspace(10)*)
declare {} addrspace(10)* @jl_box_int64(i64)
declare {}*** @julia.get_pgcstack()
declare void @jl_safepoint()
declare {} addrspace(10)* @jl_apply_generic({} addrspace(10)*, {} addrspace(10)**, i32)
declare noalias nonnull {} addrspace(10)* @julia.gc_alloc_obj({}**, i64, {} addrspace(10)*)
declare i32 @rooting_callee({} addrspace(12)*, {} addrspace(12)*)

define void @gc_frame_lowering(i64 %a, i64 %b) {
top:
; CHECK-LABEL: @gc_frame_lowering

; CHECK: %gcframe = call ptr @julia.new_gc_frame(i32 2)
; CHECK:  %pgcstack = call ptr @julia.get_pgcstack()
    %pgcstack = call {}*** @julia.get_pgcstack()

; CHECK-NEXT: call void @julia.push_gc_frame(ptr %gcframe, i32 2)
; CHECK-NEXT: call ptr addrspace(10) @jl_box_int64
    %aboxed = call {} addrspace(10)* @jl_box_int64(i64 signext %a)

; CHECK: [[GEP0:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 [[GEPSLOT0:[0-9]+]])
; CHECK-NEXT: store ptr addrspace(10) %aboxed, ptr [[GEP0]]
    %bboxed = call {} addrspace(10)* @jl_box_int64(i64 signext %b)
; CHECK-NEXT: %bboxed =
; Make sure the same gc slot isn't re-used

; CHECK-NOT: call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 [[GEPSLOT0]])
; CHECK: [[GEP1:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 [[GEPSLOT1:[0-9]+]])
; CHECK-NEXT: store ptr addrspace(10) %bboxed, ptr [[GEP1]]

; CHECK-NEXT: call void @boxed_simple
    call void @boxed_simple({} addrspace(10)* %aboxed,
                            {} addrspace(10)* %bboxed)
; CHECK-NEXT: call void @julia.pop_gc_frame(ptr %gcframe)
    ret void
}

define {} addrspace(10)* @gc_alloc_lowering() {
top:
; CHECK-LABEL: @gc_alloc_lowering
    %pgcstack = call {}*** @julia.get_pgcstack()
    %0 = bitcast {}*** %pgcstack to {}**
    %current_task = getelementptr inbounds {}*, {}** %0, i64 -12

; CHECK: %current_task = getelementptr inbounds ptr, ptr %0, i64 -12
; CHECK-NEXT: [[ptls_field:%.*]] = getelementptr inbounds i8, ptr %current_task,
; CHECK-NEXT: [[ptls_load:%.*]] = load ptr, ptr [[ptls_field]], align 8, !tbaa !0
; CHECK-NEXT: %v = call noalias noundef nonnull ptr addrspace(10) @julia.gc_alloc_bytes(ptr [[ptls_load]], [[SIZE_T:i.[0-9]+]] 8, i64 {{.*}} @tag {{.*}})
    %v = call noalias {} addrspace(10)* @julia.gc_alloc_obj({}** %current_task, i64 8, {} addrspace(10)* @tag)
; CHECK-NEXT: ret ptr addrspace(10) %v
    ret {} addrspace(10)* %v
}

; This is the allocation-use shape from the original failure: a fresh Core.Const
; used only by a phi and an identity comparison. Those are non-capturing uses, so
; DSE can discard stores into the fresh object even though the allocation remains.
; The tag must therefore reach the allocator as an argument, not through a store.
define i1 @gc_alloc_phi_cmp(i1 %cond, {} addrspace(10)* %other) {
top:
    %pgcstack = call {}*** @julia.get_pgcstack()
    %0 = bitcast {}*** %pgcstack to {}**
    %current_task = getelementptr inbounds {}*, {}** %0, i64 -12
    br i1 %cond, label %alloc, label %noalloc

alloc:
; FINAL-DSE-LABEL: @gc_alloc_phi_cmp(
; FINAL-DSE: alloc:
; FINAL-DSE: [[V:%.*]] = call noalias noundef nonnull {{.*}} @ijl_gc_small_alloc(ptr {{.*}}, i32 {{[0-9]+}}, i32 16, i64 {{.*}} @tag {{.*}})
; FINAL-DSE-NOT: store atomic
; FINAL-DSE: br label %merge
    %v = call noalias {} addrspace(10)* @julia.gc_alloc_obj({}** %current_task, i64 8, {} addrspace(10)* @tag)
    br label %merge

noalloc:
    br label %merge

merge:
; FINAL-DSE: merge:
; FINAL-DSE-NEXT: [[VALUE:%.*]] = phi ptr addrspace(10) [ [[V]], %alloc ], [ %other, %noalloc ]
; FINAL-DSE-NEXT: [[CMP:%.*]] = icmp eq ptr addrspace(10) [[VALUE]], @tag
; FINAL-DSE-NEXT: ret i1 [[CMP]]
    %value = phi {} addrspace(10)* [ %v, %alloc ], [ %other, %noalloc ]
    %cmp = icmp eq {} addrspace(10)* %value, @tag
    ret i1 %cmp
}

; Confirm that loadedval instruction does not contain invariant.load metadata
; after the gc placement pass, but still contains the range metadata.
; Since loadedval is marked invariant, passes are allowed to move the use.
; But after the placement pass, must ensure it won't be relocated after our
; last gc-root use
define void @gc_drop_aliasing() {
top:
; CHECK-LABEL: @gc_drop_aliasing
    %pgcstack = call {}*** @julia.get_pgcstack()
    %0 = bitcast {}*** %pgcstack to {}**
    %current_task = getelementptr inbounds {}*, {}** %0, i64 -12

; CHECK: %current_task = getelementptr inbounds ptr, ptr %0, i64 -12
; CHECK-NEXT: [[ptls_field:%.*]] = getelementptr inbounds i8, ptr %current_task,
; CHECK-NEXT: [[ptls_load:%.*]] = load ptr, ptr [[ptls_field]], align 8, !tbaa !0
; CHECK-NEXT: %v = call noalias noundef nonnull ptr addrspace(10) @julia.gc_alloc_bytes(ptr [[ptls_load]], [[SIZE_T:i.[0-9]+]] 8, i64 {{.*}} @tag {{.*}})
    %v = call noalias {} addrspace(10)* @julia.gc_alloc_obj({}** %current_task, i64 8, {} addrspace(10)* @tag)
; CHECK-NEXT: %v64 = bitcast ptr addrspace(10) %v to ptr addrspace(10)
    %v64 = bitcast {} addrspace(10)* %v to i64 addrspace(10)*
; CHECK-NEXT: %loadedval = load i64, ptr addrspace(10) %v64, align 8, !range !4
    %loadedval = load i64, i64 addrspace(10)* %v64, align 8, !range !0, !invariant.load !1
; CHECK-NEXT: store i64 %loadedval, ptr addrspace(10) %v64, align 8, !noalias !5
    store i64 %loadedval, i64 addrspace(10)* %v64, align 8, !noalias !2
; CHECK-NEXT: %lv2 = load i64, ptr addrspace(10) %v64, align 8, !tbaa !8, !range !4
    %lv2 = load i64, i64 addrspace(10)* %v64, align 8, !range !0, !tbaa !4
; CHECK-NEXT: ret void
    ret void
}

; Confirm that `invariant.load` on other loads survive
define void @gc_keep_invariant(float addrspace(1)* %0) {
top:
; CHECK-LABEL: @gc_keep_invariant
    %pgcstack = call {}*** @julia.get_pgcstack()
    %1 = bitcast {}*** %pgcstack to {}**
    %current_task = getelementptr inbounds {}*, {}** %1, i64 -12

; CHECK: %current_task = getelementptr inbounds ptr, ptr %1, i64 -12
    %2 = load float, ptr addrspace(1) %0, align 4, !invariant.load !1
; CHECK-NEXT: %2 = load float, ptr addrspace(1) %0, align 4, !invariant.load
    ret void
}

define i32 @callee_root({} addrspace(10)* %v0, {} addrspace(10)* %v1) {
top:
; CHECK-LABEL: @callee_root
; CHECK-NOT: @julia.new_gc_frame
  %v2 = call {}*** @julia.get_pgcstack()
  %v3 = bitcast {} addrspace(10)* %v0 to {} addrspace(10)* addrspace(10)*
  %v4 = addrspacecast {} addrspace(10)* addrspace(10)* %v3 to {} addrspace(10)* addrspace(11)*
  %v5 = load atomic {} addrspace(10)*, {} addrspace(10)* addrspace(11)* %v4 unordered, align 8
  %v6 = bitcast {} addrspace(10)* %v1 to {} addrspace(10)* addrspace(10)*
  %v7 = addrspacecast {} addrspace(10)* addrspace(10)* %v6 to {} addrspace(10)* addrspace(11)*
  %v8 = load atomic {} addrspace(10)*, {} addrspace(10)* addrspace(11)* %v7 unordered, align 8
  %v9 = addrspacecast {} addrspace(10)* %v5 to {} addrspace(12)*
  %v10 = addrspacecast {} addrspace(10)* %v8 to {} addrspace(12)*
  %v11 = call i32 @rooting_callee({} addrspace(12)* %v9, {} addrspace(12)* %v10)
  ret i32 %v11
; CHECK: ret i32
}

define i32 @freeze({} addrspace(10)* %v0, {} addrspace(10)* %v1) {
top:
; CHECK-LABEL: @freeze
; CHECK-NOT: @julia.new_gc_frame
  %v2 = call {}*** @julia.get_pgcstack()
  %v3 = bitcast {} addrspace(10)* %v0 to {} addrspace(10)* addrspace(10)*
  %v4 = addrspacecast {} addrspace(10)* addrspace(10)* %v3 to {} addrspace(10)* addrspace(11)*
  %v5 = load atomic {} addrspace(10)*, {} addrspace(10)* addrspace(11)* %v4 unordered, align 8
  %v6 = bitcast {} addrspace(10)* %v1 to {} addrspace(10)* addrspace(10)*
  %v7 = addrspacecast {} addrspace(10)* addrspace(10)* %v6 to {} addrspace(10)* addrspace(11)*
  %v8 = load atomic {} addrspace(10)*, {} addrspace(10)* addrspace(11)* %v7 unordered, align 8
  %fv8 = freeze {} addrspace(10)* %v8
  %v9 = addrspacecast {} addrspace(10)* %v5 to {} addrspace(12)*
  %v10 = addrspacecast {} addrspace(10)* %fv8 to {} addrspace(12)*
  %v11 = call i32 @rooting_callee({} addrspace(12)* %v9, {} addrspace(12)* %v10)
  ret i32 %v11
; CHECK: ret i32
}

; COM: the bugs here may be caught by death-by-verify-assertion
define {} addrspace(10)* @gclift_switch({} addrspace(13)* addrspace(10)* %input, i1 %unpredictable) {
  top:
  %0 = call {}*** @julia.get_pgcstack()
  br i1 %unpredictable, label %mid1, label %mid2
  mid1:
  br label %mid2
  mid2:
  %root = phi {} addrspace(13)* addrspace(10)* [ %input, %top ], [ %input, %mid1 ]
  %unrelated = phi i1 [ %unpredictable, %top ], [ %unpredictable, %mid1 ]
  %1 = addrspacecast {} addrspace(13)* addrspace(10)* %root to {} addrspace(13)* addrspace(11)*
  %2 = bitcast {} addrspace(13)* addrspace(11)* %1 to {} addrspace(11)*
  switch i1 %unpredictable, label %end [
    i1 1, label %end
    i1 0, label %end
  ]
  end:
  %phi = phi {} addrspace(11)* [ %2, %mid2 ], [ %2, %mid2 ], [ %2, %mid2 ]
  %ret = bitcast {} addrspace(13)* addrspace(10)* %input to {} addrspace(10)*
  ; CHECK: %gclift
  ret {} addrspace(10)* %ret
}

; Shouldn't hang
define void @vector_insert(<4 x {} addrspace(10)* > %0, <2 x {} addrspace(10)* > %1) {
top:
  %pgcstack = call {}*** @julia.get_pgcstack()
  %2 = call <4 x {} addrspace(10)*> @llvm.vector.insert.v4p10.v2p10(<4 x {} addrspace(10)*> %0, <2 x {} addrspace(10)*> %1, i64 2)
  ret void
}

define void @vector_extract(<4 x {} addrspace(10)* > %0, <2 x {} addrspace(10)* > %1) {
top:
  %pgcstack = call {}*** @julia.get_pgcstack()
  %2 = call <2 x {} addrspace(10)*> @llvm.vector.extract.v2p10.v4p10(<4 x {} addrspace(10)* > %0, i64 2)
  ret void
}

define void @decayar([2 x {} addrspace(10)* addrspace(11)*] %ar) {
  %v2 = call {}*** @julia.get_pgcstack()
  %e0 = extractvalue [2 x {} addrspace(10)* addrspace(11)*] %ar, 0
  %l0 = load {} addrspace(10)*, {} addrspace(10)* addrspace(11)* %e0
  %e1 = extractvalue [2 x {} addrspace(10)* addrspace(11)*] %ar, 1
  %l1 = load {} addrspace(10)*, {} addrspace(10)* addrspace(11)* %e1
  %r = call i32 @callee_root({} addrspace(10)* %l0, {} addrspace(10)* %l1)
  ret void
}

; CHECK-LABEL: @decayar

; CHECK:  %gcframe = call ptr @julia.new_gc_frame(i32 2)
; CHECK: [[gc_slot_addr_:%.*]]1 = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 1)
; CHECK:  store ptr addrspace(10) %l0, ptr [[gc_slot_addr_:%.*]], align 8
; CHECK:  [[gc_slot_addr_:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 0)
; CHECK: store ptr addrspace(10) %l1, ptr [[gc_slot_addr_:%.*]], align 8
; CHECK: %r = call i32 @callee_root(ptr addrspace(10) %l0, ptr addrspace(10) %l1)
; CHECK: call void @julia.pop_gc_frame(ptr %gcframe)

define swiftcc ptr addrspace(10) @insert_element(ptr swiftself "gcstack" %0) {
; CHECK-LABEL: @insert_element
  %2 = alloca [10 x i64], i32 1, align 8
; CHECK: %gcframe = call ptr @julia.new_gc_frame(i32 10)
; CHECK: [[gc_slot_addr_:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 0)
; CHECK: call void @julia.push_gc_frame(ptr %gcframe, i32 10)
  call void null(ptr sret([2 x [5 x ptr addrspace(10)]]) "julia.return_roots"="10" %2, ptr null, ptr addrspace(11) null, ptr null)
  %4 = insertelement <4 x ptr> zeroinitializer, ptr %2, i32 0
; CHECK: [[gc_slot_addr_:%.*]] = insertelement <4 x ptr> {{zeroinitializer|splat \(ptr null\)}}, ptr [[gc_slot_addr_:%.*]], i32 0
; CHECK: call void @julia.pop_gc_frame(ptr %gcframe)
  ret ptr addrspace(10) null
}

; Vectorization may give tracked-pointer allocas a larger alignment than the
; usual 16-byte GC frame alignment. Preserve it through both lowering passes.
define void @overaligned_gc_alloca(<8 x ptr addrspace(10)> %values) {
; CHECK-LABEL: @overaligned_gc_alloca
; CHECK: %gcframe = call align 64 ptr @julia.new_gc_frame(i32 15)
; CHECK: %roots = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 6)
; FINAL-LABEL: @overaligned_gc_alloca
; FINAL: %gcframe = alloca ptr addrspace(10), i32 17, align 64
; FINAL: %roots = getelementptr inbounds nuw i8, ptr %gcframe, i64 64
  %pgcstack = call {}*** @julia.get_pgcstack()
  %roots = alloca <8 x ptr addrspace(10)>, align 64
; CHECK: store <8 x ptr addrspace(10)> %values, ptr %roots, align 64
; FINAL: store <8 x ptr addrspace(10)> %values, ptr %roots, align 64
  store <8 x ptr addrspace(10)> %values, ptr %roots, align 64
  %root4addr = getelementptr ptr addrspace(10), ptr %roots, i64 4
; CHECK: %root4 = load ptr addrspace(10), ptr %root4addr, align 32
; FINAL: %root4 = load ptr addrspace(10), ptr %root4addr, align 32
  %root4 = load ptr addrspace(10), ptr %root4addr, align 32
  call void @boxed_simple(ptr addrspace(10) %root4, ptr addrspace(10) %root4)
  ret void
}


; A callee's alignment requirement must remain true after moving the alloca.
define void @overaligned_gc_call(<8 x ptr addrspace(10)> %values) {
; CHECK-LABEL: @overaligned_gc_call
; CHECK: %gcframe = call align 64 ptr @julia.new_gc_frame(i32 14)
; CHECK: %roots = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 6)
; CHECK: call void @aligned_root_array(ptr align 64 %roots)
; FINAL-LABEL: @overaligned_gc_call
; FINAL: %gcframe = alloca ptr addrspace(10), i32 16, align 64
; FINAL: %roots = getelementptr inbounds nuw i8, ptr %gcframe, i64 64
; FINAL: call void @aligned_root_array(ptr align 64 %roots)
  %pgcstack = call {}*** @julia.get_pgcstack()
  %roots = alloca <8 x ptr addrspace(10)>, align 64
  store <8 x ptr addrspace(10)> %values, ptr %roots, align 64
  call void @aligned_root_array(ptr align 64 %roots)
  ret void
}

define void @aligned_root_array(ptr align 64 %roots) {
  %values = load volatile <8 x ptr addrspace(10)>, ptr %roots, align 64
  ret void
}


; Padding between moved allocas must be included in the frame's root count.
define void @overaligned_gc_padding(<4 x ptr addrspace(10)> %values) {
; CHECK-LABEL: @overaligned_gc_padding
; CHECK: %gcframe = call align 64 ptr @julia.new_gc_frame(i32 18)
; CHECK-DAG: call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 6)
; CHECK-DAG: call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 14)
; FINAL-LABEL: @overaligned_gc_padding
; FINAL: %gcframe = alloca ptr addrspace(10), i32 20, align 64
; FINAL-DAG: getelementptr inbounds nuw i8, ptr %gcframe, i64 64
; FINAL-DAG: getelementptr inbounds nuw i8, ptr %gcframe, i64 128
; FINAL: store <4 x ptr addrspace(10)> %values, ptr %a, align 64
; FINAL: store <4 x ptr addrspace(10)> %values, ptr %b, align 64
  %pgcstack = call {}*** @julia.get_pgcstack()
  %a = alloca <4 x ptr addrspace(10)>, align 64
  %b = alloca <4 x ptr addrspace(10)>, align 64
  store <4 x ptr addrspace(10)> %values, ptr %a, align 64
  store <4 x ptr addrspace(10)> %values, ptr %b, align 64
  call void @aligned_short_root_array(ptr align 64 %a)
  call void @aligned_short_root_array(ptr align 64 %b)
  ret void
}


declare void @aligned_short_root_array(ptr align 64)

; Calls tagged "julia.safepoint" by codegen carry memory effects derived from
; Julia's inferred effects (add_fn_attrs_for_effects). They can still reach a
; GC safepoint, so a tracked value live across such a call needs a root
; whatever the effects claim (JuliaLang/julia#62613), and the effects must be
; stripped so post-lowering passes see the frame stores as observable.

declare i64 @safepoint_callee(i64)
declare i64 @safepoint_gcstack_callee({}*** "gcstack", i64)
declare i64 @readonly_helper(i64) #12

; memory(argmem: read) on the call site.
define {} addrspace(10)* @root_across_safepoint_argmem(i64 %a) {
top:
; CHECK-LABEL: @root_across_safepoint_argmem
; CHECK: %gcframe = call ptr @julia.new_gc_frame(i32 1)
  %pgcstack = call {}*** @julia.get_pgcstack()
; CHECK: call void @julia.push_gc_frame(ptr %gcframe, i32 1)
  %v = call {} addrspace(10)* @jl_box_int64(i64 signext %a)
; CHECK: [[SLOT1:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 0)
; CHECK-NEXT: store ptr addrspace(10) %v, ptr [[SLOT1]]
; CHECK-NEXT: call i64 @safepoint_callee(i64 %a) [[ATTRS_STRIPPED:#[0-9]+]]
  %r = call i64 @safepoint_callee(i64 %a) #10
; CHECK: call void @julia.pop_gc_frame(ptr %gcframe)
  ret {} addrspace(10)* %v
}

; memory(read) on the call site.
define {} addrspace(10)* @root_across_safepoint_readonly(i64 %a) {
top:
; CHECK-LABEL: @root_across_safepoint_readonly
; CHECK: %gcframe = call ptr @julia.new_gc_frame(i32 1)
  %pgcstack = call {}*** @julia.get_pgcstack()
; CHECK: call void @julia.push_gc_frame(ptr %gcframe, i32 1)
  %v = call {} addrspace(10)* @jl_box_int64(i64 signext %a)
; CHECK: [[SLOT2:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 0)
; CHECK-NEXT: store ptr addrspace(10) %v, ptr [[SLOT2]]
; CHECK-NEXT: call i64 @safepoint_callee(i64 %a) [[ATTRS_STRIPPED]]
  %r = call i64 @safepoint_callee(i64 %a) #11
; CHECK: call void @julia.pop_gc_frame(ptr %gcframe)
  ret {} addrspace(10)* %v
}

; Indirect call carrying the attributes on the call site.
define {} addrspace(10)* @root_across_safepoint_indirect(i64 %a, ptr %fp) {
top:
; CHECK-LABEL: @root_across_safepoint_indirect
; CHECK: %gcframe = call ptr @julia.new_gc_frame(i32 1)
  %pgcstack = call {}*** @julia.get_pgcstack()
; CHECK: call void @julia.push_gc_frame(ptr %gcframe, i32 1)
  %v = call {} addrspace(10)* @jl_box_int64(i64 signext %a)
; CHECK: [[SLOT3:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 0)
; CHECK-NEXT: store ptr addrspace(10) %v, ptr [[SLOT3]]
; CHECK-NEXT: call i64 %fp(i64 %a) [[ATTRS_STRIPPED]]
  %r = call i64 %fp(i64 %a) #10
; CHECK: call void @julia.pop_gc_frame(ptr %gcframe)
  ret {} addrspace(10)* %v
}

; The readnone on the gcstack argument must be stripped as well: after this
; pass the frame link store through pgcstack has to stay visible to the call.
define {} addrspace(10)* @root_across_safepoint_gcstack(i64 %a) {
top:
; CHECK-LABEL: @root_across_safepoint_gcstack
; CHECK: %gcframe = call ptr @julia.new_gc_frame(i32 1)
  %pgcstack = call {}*** @julia.get_pgcstack()
; CHECK: call void @julia.push_gc_frame(ptr %gcframe, i32 1)
  %v = call {} addrspace(10)* @jl_box_int64(i64 signext %a)
; CHECK: [[SLOT4:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 0)
; CHECK-NEXT: store ptr addrspace(10) %v, ptr [[SLOT4]]
; CHECK-NEXT: call i64 @safepoint_gcstack_callee(ptr "gcstack" %pgcstack, i64 %a) [[ATTRS_STRIPPED]]
  %r = call i64 @safepoint_gcstack_callee({}*** readnone "gcstack" %pgcstack, i64 %a) #10
; CHECK: call void @julia.pop_gc_frame(ptr %gcframe)
  ret {} addrspace(10)* %v
}

; Negative control: a genuinely readonly helper without "julia.safepoint" is
; not a safepoint and must not force a frame.
define {} addrspace(10)* @no_root_across_readonly_helper(i64 %a) {
top:
; CHECK-LABEL: @no_root_across_readonly_helper
; CHECK-NOT: @julia.new_gc_frame
  %pgcstack = call {}*** @julia.get_pgcstack()
  %v = call {} addrspace(10)* @jl_box_int64(i64 signext %a)
  %r = call i64 @readonly_helper(i64 %a)
; CHECK: ret ptr addrspace(10) %v
  ret {} addrspace(10)* %v
}

; A vector of untracked pointers can be addrspacecast to tracked:
; the loop vectorizer can form this from the scalar case.
define void @vector_literal_cast(ptr %p, ptr %q, i64 %x) {
top:
; CHECK-LABEL: @vector_literal_cast
; CHECK: %gcframe = call ptr @julia.new_gc_frame(i32 3)
  %pgcstack = call {}*** @julia.get_pgcstack()
  %a = load ptr, ptr %p
  %b = load ptr, ptr %q
  %va = insertelement <2 x ptr> poison, ptr %a, i64 0
  %vb = insertelement <2 x ptr> %va, ptr %b, i64 1
; CHECK: %v = addrspacecast <2 x ptr> %vb to <2 x ptr addrspace(10)>
  %v = addrspacecast <2 x ptr> %vb to <2 x ptr addrspace(10)>
; CHECK: extractelement <2 x ptr addrspace(10)> %v, i32 0
; CHECK-NEXT: store ptr addrspace(10)
; CHECK: extractelement <2 x ptr addrspace(10)> %v, i32 1
; CHECK-NEXT: store ptr addrspace(10)
  %boxed = call {} addrspace(10)* @jl_box_int64(i64 signext %x)
; CHECK: call void @jl_safepoint()
  call void @jl_safepoint()
  %e0 = extractelement <2 x ptr addrspace(10)> %v, i32 0
  %e1 = extractelement <2 x ptr addrspace(10)> %v, i32 1
  call void @boxed_simple({} addrspace(10)* %e0, {} addrspace(10)* %e1)
  call void @boxed_simple({} addrspace(10)* %boxed, {} addrspace(10)* %e1)
  ret void
}

define void @coalesce_dead_slot_runs(i64 %a, i1 %cond) {
top:
; CHECK-LABEL: @coalesce_dead_slot_runs
; CHECK: %gcframe = call ptr @julia.new_gc_frame(i32 6)
  %pgcstack = call ptr @julia.get_pgcstack()
  %v0 = call ptr addrspace(10) @jl_box_int64(i64 %a)
  %v1 = call ptr addrspace(10) @jl_box_int64(i64 %a)
  %v2 = call ptr addrspace(10) @jl_box_int64(i64 %a)
  %v3 = call ptr addrspace(10) @jl_box_int64(i64 %a)
  %v4 = call ptr addrspace(10) @jl_box_int64(i64 %a)
  %v5 = call ptr addrspace(10) @jl_box_int64(i64 %a)
  call void @jl_safepoint()
  br i1 %cond, label %use_all, label %keep_one

use_all:
  call void @boxed_simple(ptr addrspace(10) %v0, ptr addrspace(10) %v1)
  call void @boxed_simple(ptr addrspace(10) %v2, ptr addrspace(10) %v3)
  call void @boxed_simple(ptr addrspace(10) %v4, ptr addrspace(10) %v5)
  ret void

keep_one:
; CHECK: keep_one:
; CHECK-NEXT: [[RUN_SLOT:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 0)
; CHECK-NEXT: call void @llvm.memset.p0.i{{32|64}}(ptr align {{4|8}} [[RUN_SLOT]], i8 0, i{{32|64}} {{16|32}}, i1 false)
; CHECK-NEXT: [[SINGLE_SLOT:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 5)
; CHECK-NEXT: store ptr addrspace(10) null, ptr [[SINGLE_SLOT]]
; CHECK-NEXT: call void @jl_safepoint()
  call void @jl_safepoint()
  call void @boxed_simple(ptr addrspace(10) %v4, ptr addrspace(10) %v4)
  ret void
}

define void @recompute_alloca_per_use_block(i1 %c1, i1 %c2, ptr addrspace(10) %val) {
top:
; CHECK-LABEL: @recompute_alloca_per_use_block
; CHECK: %gcframe = call ptr @julia.new_gc_frame(i32 2)
; CHECK-NOT: @julia.get_gc_frame_slot
; FINAL-LABEL: @recompute_alloca_per_use_block
; FINAL: %gcframe = alloca ptr addrspace(10), i32 4, align 16
  %pgcstack = call ptr @julia.get_pgcstack()
  %local = alloca ptr addrspace(10), align 8
; CHECK: br i1 %c1, label %dom, label %exit
; FINAL: br i1 %c1, label %dom, label %exit
  br i1 %c1, label %dom, label %exit

dom:
; CHECK: dom:
; CHECK-NEXT: br i1 %c2, label %left, label %right
; FINAL: dom:
; FINAL-NEXT: br i1 %c2, label %left, label %right
  br i1 %c2, label %left, label %right

left:
; CHECK: left:
; CHECK-NEXT: [[LOCAL_L:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 0)
; CHECK-NEXT: store ptr addrspace(10) %val, ptr [[LOCAL_L]], align 8
; FINAL: left:
; FINAL-NEXT: [[FINAL_L:%.*]] = getelementptr inbounds nuw i8, ptr %gcframe, i64 16
; FINAL-NEXT: store ptr addrspace(10) %val, ptr [[FINAL_L]], align 8
  store ptr addrspace(10) %val, ptr %local, align 8
  call void @jl_safepoint()
  %lval = load ptr addrspace(10), ptr %local, align 8
  call void @boxed_simple(ptr addrspace(10) %lval, ptr addrspace(10) %lval)
  br label %exit

right:
; CHECK: right:
; CHECK-NEXT: [[LOCAL_R:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 0)
; CHECK-NEXT: store ptr addrspace(10) %val, ptr [[LOCAL_R]], align 8
; FINAL: right:
; FINAL-NEXT: [[FINAL_R:%.*]] = getelementptr inbounds nuw i8, ptr %gcframe, i64 16
; FINAL-NEXT: store ptr addrspace(10) %val, ptr [[FINAL_R]], align 8
  store ptr addrspace(10) %val, ptr %local, align 8
  call void @jl_safepoint()
  %rval = load ptr addrspace(10), ptr %local, align 8
  call void @boxed_simple(ptr addrspace(10) %rval, ptr addrspace(10) %rval)
  br label %exit

exit:
; CHECK: exit:
; CHECK-NEXT: call void @julia.pop_gc_frame(ptr %gcframe)
  ret void
}

define void @tracked_store_slot_placement(i1 %cond, ptr addrspace(10) %val) {
top:
; CHECK-LABEL: @tracked_store_slot_placement
; CHECK: %gcframe = call ptr @julia.new_gc_frame(i32 1)
; CHECK-NOT: @julia.get_gc_frame_slot
  %pgcstack = call ptr @julia.get_pgcstack()
  %buf = alloca [2 x i64], align 8
; CHECK: br i1 %cond, label %store_bb, label %exit
  br i1 %cond, label %store_bb, label %exit

store_bb:
; CHECK: store_bb:
; CHECK-NEXT: [[TS_SLOT:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 0)
; CHECK-NEXT: store ptr addrspace(10) %val, ptr [[TS_SLOT]]
; CHECK-NEXT: store ptr addrspace(10) %val, ptr %buf, align 8
  store ptr addrspace(10) %val, ptr %buf, align 8
  call void @jl_safepoint()
  br label %exit

exit:
; CHECK: exit:
; CHECK-NEXT: call void @julia.pop_gc_frame(ptr %gcframe)
  ret void
}

declare ptr addrspace(10) @julia.pointer_to_objref(ptr)

; The object is rooted through the result of julia.pointer_to_objref from the call on
define ptr addrspace(10) @pointer_to_objref_root(ptr %p, i1 %cond) {
top:
; CHECK-LABEL: @pointer_to_objref_root
; CHECK: %gcframe = call ptr @julia.new_gc_frame(i32 1)
; FINAL-LABEL: @pointer_to_objref_root
; FINAL-NOT: @julia.pointer_to_objref
  %pgcstack = call ptr @julia.get_pgcstack()
; CHECK: %obj = addrspacecast ptr %p to ptr addrspace(10)
; CHECK-NEXT: [[OBJ_SLOT:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 0)
; CHECK-NEXT: store ptr addrspace(10) %obj, ptr [[OBJ_SLOT]]
; CHECK-NEXT: call void @jl_safepoint()
  %obj = call ptr addrspace(10) @julia.pointer_to_objref(ptr %p)
  call void @jl_safepoint()
  br i1 %cond, label %use, label %exit

use:
  ret ptr addrspace(10) %obj

exit:
  ret ptr addrspace(10) null
}

; The call is not a safepoint itself
define ptr addrspace(10) @pointer_to_objref_no_safepoint(ptr %p, i64 %a) {
top:
; CHECK-LABEL: @pointer_to_objref_no_safepoint
; CHECK-NOT: @julia.new_gc_frame
; CHECK: %obj = addrspacecast ptr %p to ptr addrspace(10)
; CHECK-NOT: @julia.new_gc_frame
; CHECK: ret ptr addrspace(10) %aboxed
  %pgcstack = call ptr @julia.get_pgcstack()
  %aboxed = call ptr addrspace(10) @jl_box_int64(i64 signext %a)
  %obj = call ptr addrspace(10) @julia.pointer_to_objref(ptr %p)
  store ptr addrspace(10) %obj, ptr %p
  ret ptr addrspace(10) %aboxed
}

; `julia.objref_slot` is replaced by its argument before the roots are placed. So the object is
; known to be in use as long as something is loaded from the result.
define void @objref_slot(i64 %a) {
top:
; CHECK-LABEL: @objref_slot
; CHECK: call ptr @julia.new_gc_frame(i32 1)
; CHECK: load ptr addrspace(10), ptr addrspace(11) %data
  %pgcstack = call ptr @julia.get_pgcstack()
  %aboxed = call ptr addrspace(10) @jl_box_int64(i64 signext %a)
  %data = addrspacecast ptr addrspace(10) %aboxed to ptr addrspace(11)
  %slot = call ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %data)
  call void @jl_safepoint()
  %x = load ptr addrspace(10), ptr addrspace(11) %slot, align 8
  call void @boxed_simple(ptr addrspace(10) %x, ptr addrspace(10) %x)
  ret void
}

define ptr addrspace(10) @objref_slot_no_pgcstack(ptr addrspace(11) %data) {
; CHECK-LABEL: @objref_slot_no_pgcstack
; CHECK-NEXT: load ptr addrspace(10), ptr addrspace(11) %data
  %slot = call ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %data)
  %x = load ptr addrspace(10), ptr addrspace(11) %slot, align 8
  ret ptr addrspace(10) %x
}

declare ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11))

; An object used only by an identity comparison must stay rooted across the
; safepoint, or its address can be reused by the next allocation (#65412).
define i1 @root_icmp_use(i64 %a) {
top:
; CHECK-LABEL: @root_icmp_use
; CHECK: %gcframe = call ptr @julia.new_gc_frame(i32 1)
  %pgcstack = call ptr @julia.get_pgcstack()
  %x = call ptr addrspace(10) @jl_box_int64(i64 signext %a)
; CHECK: [[SLOT:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 0)
; CHECK-NEXT: store ptr addrspace(10) %x, ptr [[SLOT]]
; CHECK-NEXT: %y = call ptr addrspace(10) @jl_box_int64
  %y = call ptr addrspace(10) @jl_box_int64(i64 signext %a)
; CHECK: %cmp = icmp eq ptr addrspace(10) %x, %y
  %cmp = icmp eq ptr addrspace(10) %x, %y
  ret i1 %cmp
}

; The same for the expected object of a compare-and-swap. The new objects of a
; compare-and-swap and of a swap have to stay alive to be stored.
define i1 @root_cmpxchg_use(ptr addrspace(11) %field, i64 %a) {
top:
; CHECK-LABEL: @root_cmpxchg_use
; CHECK: %gcframe = call ptr @julia.new_gc_frame(i32 2)
  %pgcstack = call ptr @julia.get_pgcstack()
; CHECK: %expected = call ptr addrspace(10) @jl_box_int64
  %expected = call ptr addrspace(10) @jl_box_int64(i64 signext %a)
; CHECK-NEXT: [[SLOT:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 {{[01]}})
; CHECK-NEXT: store ptr addrspace(10) %expected, ptr [[SLOT]]
; CHECK-NEXT: %new = call ptr addrspace(10) @jl_box_int64
  %new = call ptr addrspace(10) @jl_box_int64(i64 signext %a)
; CHECK-NEXT: [[SLOT:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 {{[01]}})
; CHECK-NEXT: store ptr addrspace(10) %new, ptr [[SLOT]]
; CHECK-NEXT: call void @jl_safepoint()
  call void @jl_safepoint()
; CHECK-NEXT: cmpxchg ptr addrspace(11) %field, ptr addrspace(10) %expected, ptr addrspace(10) %new
  %pair = cmpxchg ptr addrspace(11) %field, ptr addrspace(10) %expected, ptr addrspace(10) %new seq_cst seq_cst
  %success = extractvalue { ptr addrspace(10), i1 } %pair, 1
  ret i1 %success
}

define void @root_atomicrmw_use(ptr addrspace(11) %field, i64 %a) {
top:
; CHECK-LABEL: @root_atomicrmw_use
; CHECK: %gcframe = call ptr @julia.new_gc_frame(i32 1)
  %pgcstack = call ptr @julia.get_pgcstack()
; CHECK: %new = call ptr addrspace(10) @jl_box_int64
  %new = call ptr addrspace(10) @jl_box_int64(i64 signext %a)
; CHECK-NEXT: [[SLOT:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 0)
; CHECK-NEXT: store ptr addrspace(10) %new, ptr [[SLOT]]
; CHECK-NEXT: call void @jl_safepoint()
  call void @jl_safepoint()
; CHECK-NEXT: atomicrmw xchg ptr addrspace(11) %field, ptr addrspace(10) %new
  %old = atomicrmw xchg ptr addrspace(11) %field, ptr addrspace(10) %new seq_cst
  ret void
}

@const.a = private unnamed_addr constant i64 1
@const.b = private unnamed_addr constant i64 2
@switch.table = private unnamed_addr constant [2 x ptr addrspace(11)] [ptr addrspace(11) addrspacecast (ptr @const.a to ptr addrspace(11)), ptr addrspace(11) addrspacecast (ptr @const.b to ptr addrspace(11))]
declare void @derived_user(ptr addrspace(11))

; SimplifyCFG can turn a switch over derived constants into a table lookup.
; The loaded pointer is not GC rooted, so it needs no gc frame slot.
define void @load_derived_from_constant_table(i64 %i, i1 %c) {
top:
; CHECK-LABEL: @load_derived_from_constant_table
; CHECK-NOT: %gcframe
  %pgcstack = call {}*** @julia.get_pgcstack()
  br i1 %c, label %lookup, label %join

lookup:
  %gep = getelementptr inbounds [2 x ptr addrspace(11)], ptr @switch.table, i64 0, i64 %i
  %p = load ptr addrspace(11), ptr %gep, align 8
  br label %join

join:
  %sink = phi ptr addrspace(11) [ %p, %lookup ], [ addrspacecast (ptr @const.a to ptr addrspace(11)), %top ]
; CHECK: call void @jl_safepoint()
  call void @jl_safepoint()
; CHECK: call void @derived_user(ptr addrspace(11) %sink)
  call void @derived_user(ptr addrspace(11) %sink)
  ret void
}

; The same holds for a derived pointer loaded from `jtbaa_const` memory.
define void @load_derived_from_const_memory(ptr %table, i1 %c) {
top:
; CHECK-LABEL: @load_derived_from_const_memory
; CHECK-NOT: %gcframe
  %pgcstack = call {}*** @julia.get_pgcstack()
  br i1 %c, label %lookup, label %join

lookup:
  %p = load ptr addrspace(11), ptr %table, align 8, !tbaa !3
  br label %join

join:
  %sink = phi ptr addrspace(11) [ %p, %lookup ], [ addrspacecast (ptr @const.a to ptr addrspace(11)), %top ]
; CHECK: call void @jl_safepoint()
  call void @jl_safepoint()
; CHECK: call void @derived_user(ptr addrspace(11) %sink)
  call void @derived_user(ptr addrspace(11) %sink)
  ret void
}

; `%header` and `%latch` have no safepoint, and form a loop with two entries. `%a` is in the GC
; frame on every path through them and isn't stored again. `%b` is only stored in `%left`, so
; `%exit` has to store it for the path from `%top` through `%latch`.
define void @blocks_without_safepoint(i1 %c1, i1 %c2) {
top:
; CHECK-LABEL: @blocks_without_safepoint
; CHECK: %gcframe = call ptr @julia.new_gc_frame(i32 2)
  %pgcstack = call ptr @julia.get_pgcstack()
  %a = call ptr addrspace(10) @jl_box_int64(i64 signext 1)
; CHECK: [[GEPA:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 [[SLOTA:[0-9]+]])
; CHECK-NEXT: store ptr addrspace(10) %a, ptr [[GEPA]]
; CHECK-NEXT: %b = call ptr addrspace(10) @jl_box_int64
  %b = call ptr addrspace(10) @jl_box_int64(i64 signext 2)
  br i1 %c1, label %left, label %latch

left:
; CHECK: left:
; CHECK-NEXT: [[GEPB1:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 [[SLOTB:[0-9]+]])
; CHECK-NEXT: store ptr addrspace(10) %b, ptr [[GEPB1]]
; CHECK-NEXT: call void @jl_safepoint()
  call void @jl_safepoint()
  br label %header

header:
  br i1 %c2, label %latch, label %exit

latch:
  br label %header

exit:
; CHECK: exit:
; CHECK-NEXT: [[GEPB2:%.*]] = call ptr @julia.get_gc_frame_slot(ptr %gcframe, i32 [[SLOTB]])
; CHECK-NEXT: store ptr addrspace(10) %b, ptr [[GEPB2]]
; CHECK-NEXT: call void @boxed_simple(ptr addrspace(10) %a, ptr addrspace(10) %b)
  call void @boxed_simple(ptr addrspace(10) %a, ptr addrspace(10) %b)
  ret void
}

attributes #10 = { nounwind willreturn memory(argmem: read) "julia.safepoint" }
attributes #11 = { nounwind willreturn memory(read) "julia.safepoint" }
attributes #12 = { nounwind willreturn memory(argmem: read) }

; The allocators return pointers that start after the hidden header, which
; generated code reads through them, so they must not carry allocsize. The
; physical allocator sizes also include that header.
; FINAL: declare noalias noundef nonnull ptr addrspace(10) @ijl_gc_small_alloc(ptr, i32, i32, i64) #[[ALLOC_ATTRS:[0-9]+]]
; FINAL: declare noalias noundef nonnull ptr addrspace(10) @ijl_gc_big_alloc(ptr, i64, i64) #[[ALLOC_ATTRS]]
; FINAL: declare noalias noundef nonnull ptr addrspace(10) @ijl_gc_alloc_typed(ptr, i64, i64) #[[ALLOC_ATTRS]]
; FINAL: declare noalias noundef nonnull ptr addrspace(10) @ijl_gc_alloc_typed_reset_safe(ptr, i64, i64) #[[RESET_SAFE_ALLOC_ATTRS:[0-9]+]]
; FINAL: declare noalias noundef nonnull ptr addrspace(10) @julia.gc_alloc_bytes(ptr, i64, i64) #[[ALLOC_ATTRS]]
; FINAL: attributes #[[ALLOC_ATTRS]] = { nounwind willreturn allockind("alloc") memory(argmem: read, inaccessiblemem: readwrite) }
; FINAL: attributes #[[RESET_SAFE_ALLOC_ATTRS]] = { nounwind willreturn allockind("alloc") }

; CHECK: attributes [[ATTRS_STRIPPED]] = { nounwind willreturn "julia.safepoint" }

!0 = !{i64 0, i64 23}
!1 = !{!1}
!2 = !{!7} ; scope list
!3 = !{!4, !4, i64 0, i64 1}
!4 = !{!"jtbaa_const", !5}
!5 = !{!"jtbaa"}
!6 = distinct !{!6} ; alias domain
!7 = distinct !{!7, !6} ; alias scope


; CHECK:      !0 = !{!1, !1, i64 0}
; CHECK-NEXT: !1 = !{!"jtbaa_gcframe", !2, i64 0}
; CHECK-NEXT: !2 = !{!"jtbaa", !3, i64 0}
; CHECK-NEXT: !3 = !{!"jtbaa"}
; CHECK-NEXT: !4 = !{i64 0, i64 23}
; CHECK-NEXT: !5 = !{!6}
; CHECK-NEXT: !6 = distinct !{!6, !7}
; CHECK-NEXT: !7 = distinct !{!7}
; CHECK-NEXT: !8 = !{!9, !9, i64 0}
; CHECK-NEXT: !9 = !{!"jtbaa_const", !3}
; CHECK-NEXT: !10 = distinct !{!10}

