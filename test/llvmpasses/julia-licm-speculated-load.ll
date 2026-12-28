; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='loop-mssa(licm,JuliaLICM)' -S %s | FileCheck %s

; LICM moves both loads in front of the loop. It must drop the `noundef` of the one that may not
; run, as this is how JuliaLICM knows that the write barrier can't move there.

declare void @julia.field_write_barrier.p11(ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...)

; CHECK-LABEL: @load_may_not_run
; CHECK: top:
; CHECK: %child = load
; CHECK-NOT: !noundef
; CHECK-NOT: write_barrier
; CHECK: loop:
; CHECK: store:
; CHECK-NEXT: call void {{.*}}@julia.field_write_barrier.p11
define void @load_may_not_run(ptr addrspace(10) noundef nonnull %parent, ptr addrspace(10) noundef nonnull align 8 dereferenceable(8) %object, i1 %hasfield, i1 %done) {
top:
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  %field = addrspacecast ptr addrspace(10) %object to ptr addrspace(11)
  br label %loop
loop:
  br i1 %hasfield, label %store, label %latch
store:
  %child = load atomic ptr addrspace(10), ptr addrspace(11) %field unordered, align 8, !nonnull !0, !noundef !0, !invariant.load !0
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  store atomic ptr addrspace(10) %child, ptr addrspace(11) %slot release, align 8
  br label %latch
latch:
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

; CHECK-LABEL: @load_is_sure_to_run
; CHECK: top:
; CHECK: %child = load {{.*}}!noundef
; CHECK-NEXT: call void {{.*}}@julia.field_write_barrier.p11
; CHECK: loop:
; CHECK-NOT: write_barrier
; CHECK: ret void
define void @load_is_sure_to_run(ptr addrspace(10) noundef nonnull %parent, ptr addrspace(10) noundef nonnull align 8 dereferenceable(8) %object, i1 %cond, i1 %done) {
top:
  %slot = addrspacecast ptr addrspace(10) %parent to ptr addrspace(11)
  %field = addrspacecast ptr addrspace(10) %object to ptr addrspace(11)
  br label %loop
loop:
  %child = load atomic ptr addrspace(10), ptr addrspace(11) %field unordered, align 8, !nonnull !0, !noundef !0, !invariant.load !0
  br i1 %cond, label %store, label %latch
store:
  call void (ptr addrspace(10), ptr addrspace(11), ptr addrspace(10), ...) @julia.field_write_barrier.p11(ptr addrspace(10) %parent, ptr addrspace(11) %slot, ptr addrspace(10) %child)
  store atomic ptr addrspace(10) %child, ptr addrspace(11) %slot release, align 8
  br label %latch
latch:
  br i1 %done, label %exit, label %loop
exit:
  ret void
}

!0 = !{}
