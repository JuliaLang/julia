; This file is a part of Julia. License is MIT: https://julialang.org/license

; How LLVM treats `julia.objref_slot`, and why it isn't an `addrspacecast`.
; RUN: opt -passes='function(instcombine)' -S %s | FileCheck %s --check-prefix=LOAD
; RUN: opt -passes='function(simplifycfg<hoist-common-insts>,loop-mssa(licm))' -S %s | FileCheck %s --check-prefix=MOVE

target triple = "x86_64-unknown-linux-gnu"
target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-f80:128-n8:16:32:64-S128-ni:10:11:12:13"

declare ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11)) memory(none) nounwind speculatable willreturn norecurse nosync
declare i1 @check()
declare void @use(ptr addrspace(10))

; %other is an object with a reference, %obj has one only if %check is true. LLVM doesn't know that the result of
; the call can be read, so it only loads from the object that is selected.
; LOAD-LABEL: @call(
; LOAD: %selected = select i1 %check, ptr addrspace(11) %slot, ptr addrspace(11) %other
; LOAD-NEXT: load atomic ptr addrspace(10), ptr addrspace(11) %selected
define ptr addrspace(10) @call(ptr addrspace(11) dereferenceable(8) align 8 %obj, ptr addrspace(11) dereferenceable(8) align 8 %other, i1 %check) {
  %slot = call ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %obj)
  %selected = select i1 %check, ptr addrspace(11) %slot, ptr addrspace(11) %other
  %ref = load atomic ptr addrspace(10), ptr addrspace(11) %selected unordered, align 8
  ret ptr addrspace(10) %ref
}

; LLVM loads through the cast without the check, because it can read %obj.
; If this fails after an upgrade of LLVM, that is good news and no bug: LLVM may not assume anymore that memory
; behind an `addrspacecast` can be read (see llvm/llvm-project#217345). Then codegen may be able to use a cast
; to an address space of its own instead of `julia.objref_slot`, and LLVM would still know that both are the
; same address. To pass this test, turn the check into the one of @call. To try the cast in codegen, see
; `objref_slot_p11_func` and the tests that are named there.
; LOAD-LABEL: @cast(
; LOAD: load atomic ptr addrspace(10), ptr addrspace(14)
; LOAD: load atomic ptr addrspace(10), ptr addrspace(14)
; LOAD: select i1 %check
define ptr addrspace(10) @cast(ptr addrspace(11) dereferenceable(8) align 8 %obj, ptr addrspace(11) dereferenceable(8) align 8 %other, i1 %check) {
  %slot = addrspacecast ptr addrspace(11) %obj to ptr addrspace(14)
  %other14 = addrspacecast ptr addrspace(11) %other to ptr addrspace(14)
  %selected = select i1 %check, ptr addrspace(14) %slot, ptr addrspace(14) %other14
  %ref = load atomic ptr addrspace(10), ptr addrspace(14) %selected unordered, align 8
  ret ptr addrspace(10) %ref
}

; The attribute only holds where codegen put it, so LLVM must drop it if it moves the call.
; MOVE-LABEL: @hoist(
; MOVE: call {{(align 8 )?}}ptr addrspace(11) @julia.objref_slot.p11(
; MOVE-NOT: @julia.objref_slot
define ptr addrspace(10) @hoist(ptr addrspace(11) %obj, i1 %check) {
  br i1 %check, label %known, label %unknown
known:
  %a = call align 8 dereferenceable(8) ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %obj)
  %x = load ptr addrspace(10), ptr addrspace(11) %a, align 8
  br label %exit
unknown:
  %b = call ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %obj)
  br label %exit
exit:
  %y = phi ptr addrspace(10) [ %x, %known ], [ null, %unknown ]
  %c = phi ptr addrspace(11) [ %a, %known ], [ %b, %unknown ]
  %same = icmp eq ptr addrspace(11) %c, %obj
  %z = select i1 %same, ptr addrspace(10) %y, ptr addrspace(10) null
  ret ptr addrspace(10) %z
}

; MOVE-LABEL: @loop(
; MOVE-NEXT: call {{(align 8 )?}}ptr addrspace(11) @julia.objref_slot.p11(
; MOVE: known:
; MOVE-NEXT: load
define void @loop(ptr addrspace(11) %obj) {
  br label %header
header:
  %check = call i1 @check()
  br i1 %check, label %known, label %header
known:
  %slot = call align 8 dereferenceable(8) ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %obj)
  %x = load ptr addrspace(10), ptr addrspace(11) %slot, align 8
  call void @use(ptr addrspace(10) %x)
  br label %header
}
