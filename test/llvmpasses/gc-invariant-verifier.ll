; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(GCInvariantVerifier)' -S %s | FileCheck %s

; CHECK-LABEL: @vectorized_addrspacecast
define ptr addrspace(10) @vectorized_addrspacecast() {
top:
  ret ptr addrspace(10) null

vector.ph:
  %0 = addrspacecast <4 x ptr addrspace(10)> zeroinitializer to <4 x ptr addrspace(11)>
  unreachable
}

declare void @julia.field_write_barrier.p11(ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...)

; CHECK-LABEL: @field_write_barrier_ok
define void @field_write_barrier_ok(ptr addrspace(10) %parent, ptr addrspace(10) %child) {
top:
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  ret void
}

declare void @julia.field_write_barrier.p13(ptr addrspace(10), ptr addrspace(13), ptr addrspace(10), ...)

; CHECK-LABEL: @field_write_barrier_loaded_ok
define void @field_write_barrier_loaded_ok(ptr addrspace(10) %parent, ptr addrspace(13) %slot, ptr addrspace(10) %child) {
  call void (ptr addrspace(10), ptr addrspace(13), ptr addrspace(10), ...) @julia.field_write_barrier.p13(ptr addrspace(10) %parent, ptr addrspace(13) %slot, ptr addrspace(10) %child, ptr addrspace(13) %slot, ptr addrspace(10) null)
  ret void
}

@const.a = private unnamed_addr constant i64 1
@const.b = private unnamed_addr constant i64 2
@switch.table = private unnamed_addr constant [2 x ptr addrspace(11)] [ptr addrspace(11) addrspacecast (ptr @const.a to ptr addrspace(11)), ptr addrspace(11) addrspacecast (ptr @const.b to ptr addrspace(11))]

; A switch lookup table of casts from the untracked address space may be loaded
; CHECK-LABEL: @load_derived_from_constant_table
define i64 @load_derived_from_constant_table(i64 %i) {
top:
  %gep = getelementptr inbounds [2 x ptr addrspace(11)], ptr @switch.table, i64 0, i64 %i
  %p = load ptr addrspace(11), ptr %gep, align 8
  %v = load i64, ptr addrspace(11) %p, align 8
  ret i64 %v
}

; So may a derived pointer in `jtbaa_const` memory
; CHECK-LABEL: @load_derived_from_const_memory
define i64 @load_derived_from_const_memory(ptr %table) {
top:
  %p = load ptr addrspace(11), ptr %table, align 8, !tbaa !0
  %v = load i64, ptr addrspace(11) %p, align 8
  ret i64 %v
}

!0 = !{!1, !1, i64 0, i64 1}
!1 = !{!"jtbaa_const", !2}
!2 = !{!"jtbaa"}
