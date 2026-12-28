; This file is a part of Julia. License is MIT: https://julialang.org/license

; Codegen may only use the result of `julia.objref_slot` as the address of a load of a reference.
; RUN: split-file %s %t
; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(GCInvariantVerifier<strong>)' -S %t/reference.ll | FileCheck %s --check-prefix=REFERENCE
; RUN: not --crash opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(GCInvariantVerifier<strong>)' -S %t/number.ll 2>&1 | FileCheck %s --check-prefix=ERROR
; RUN: not --crash opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(GCInvariantVerifier<strong>)' -S %t/offset.ll 2>&1 | FileCheck %s --check-prefix=ERROR

; ERROR: The result of julia.objref_slot may only be the address of a load of a reference

;--- reference.ll
declare ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11))

; REFERENCE-LABEL: @reference
define ptr addrspace(10) @reference(ptr addrspace(11) %field) {
  %slot = call ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %field)
  %ref = load ptr addrspace(10), ptr addrspace(11) %slot, align 8
  ret ptr addrspace(10) %ref
}

;--- number.ll
declare ptr addrspace(13) @julia.objref_slot.p13(ptr addrspace(13))

define i64 @number(ptr addrspace(13) %element) {
  %slot = call ptr addrspace(13) @julia.objref_slot.p13(ptr addrspace(13) %element)
  %n = load i64, ptr addrspace(13) %slot, align 8
  ret i64 %n
}

;--- offset.ll
declare ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11))

define ptr addrspace(10) @offset(ptr addrspace(11) %data) {
  %slot = call ptr addrspace(11) @julia.objref_slot.p11(ptr addrspace(11) %data)
  %field = getelementptr inbounds i8, ptr addrspace(11) %slot, i64 8
  %ref = load ptr addrspace(10), ptr addrspace(11) %field, align 8
  ret ptr addrspace(10) %ref
}
