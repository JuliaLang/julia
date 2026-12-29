; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='PropagateJuliaAddrspaces,dce' -S %s | FileCheck %s

define i64 @simple() {
; CHECK-LABEL: @simple
; CHECK-NOT: addrspace(11)
    %stack = alloca i64
    %casted = addrspacecast i64 *%stack to i64 addrspace(11)*
    %loaded = load i64, i64 addrspace(11)* %casted
    ret i64 %loaded
}

define i64 @twogeps() {
; CHECK-LABEL: @twogeps
; CHECK-NOT: addrspace(11)
    %stack = alloca i64
    %casted = addrspacecast i64 *%stack to i64 addrspace(11)*
    %gep1 = getelementptr i64, i64 addrspace(11)* %casted, i64 1
    %gep2 = getelementptr i64, i64 addrspace(11)* %gep1, i64 1
    %loaded = load i64, i64 addrspace(11)* %gep2
    ret i64 %loaded
}

define i64 @phi(i1 %cond) {
; CHECK-LABEL: @phi
; CHECK-NOT: addrspace(11)
top:
    %stack1 = alloca i64
    %stack2 = alloca i64
    %stack1_casted = addrspacecast i64 *%stack1 to i64 addrspace(11)*
    %stack2_casted = addrspacecast i64 *%stack2 to i64 addrspace(11)*
    br i1 %cond, label %A, label %B
A:
    br label %B
B:
    %phi = phi i64 addrspace(11)* [ %stack1_casted, %top ], [ %stack2_casted, %A ]
    %load = load i64, i64 addrspace(11)* %phi
    ret i64 %load
}


define i64 @select(i1 %cond) {
; CHECK-LABEL: @select
; CHECK-NOT: addrspace(11)
top:
    %stack1 = alloca i64
    %stack2 = alloca i64
    %stack1_casted = addrspacecast i64 *%stack1 to i64 addrspace(11)*
    %stack2_casted = addrspacecast i64 *%stack2 to i64 addrspace(11)*
    %select = select i1 %cond, i64 addrspace(11)* %stack1_casted, i64 addrspace(11)* %stack2_casted
    %load = load i64, i64 addrspace(11)* %select
    ret i64 %load
}

define i64 @nullptr() {
; CHECK-LABEL: @nullptr
; CHECK-NOT: addrspace(11)
    %casted = addrspacecast i64 *null to i64 addrspace(11)*
    %load = load i64, i64 addrspace(11)* %casted
    ret i64 %load
}

; Leaves that are constant data in a tracked address space can't be lifted, and
; must not have their (nonexistent, since LLVM 21) use lists walked.
define i64 @undef_leaf() {
; CHECK-LABEL: @undef_leaf
; CHECK: %gep = getelementptr i64, ptr addrspace(11) undef, i64 1
; CHECK: load i64, ptr addrspace(11) %gep
    %gep = getelementptr i64, ptr addrspace(11) undef, i64 1
    %load = load i64, ptr addrspace(11) %gep
    ret i64 %load
}

define void @poison_leaf(i64 %v) {
; CHECK-LABEL: @poison_leaf
; CHECK: atomicrmw add ptr addrspace(11) poison, i64 %v seq_cst
    %rmw = atomicrmw add ptr addrspace(11) poison, i64 %v seq_cst
    ret void
}

; The lifted memset is declared with the overload of its length operand (#63925).
define void @memset_lift() {
; CHECK-LABEL: @memset_lift
; CHECK: call void @llvm.memset.p0.i64(ptr %a, i8 0, i64 16, i1 false)
; CHECK: call void @llvm.memset.inline.p0.i64(ptr %a, i8 0, i64 16, i1 false)
    %a = alloca [16 x i8], align 8
    %p = addrspacecast ptr %a to ptr addrspace(11)
    call void @llvm.memset.p11.i64(ptr addrspace(11) %p, i8 0, i64 16, i1 false)
    call void @llvm.memset.inline.p11.i64(ptr addrspace(11) %p, i8 0, i64 16, i1 false)
    ret void
}

declare void @llvm.memset.p11.i64(ptr addrspace(11), i8, i64, i1)
declare void @llvm.memset.inline.p11.i64(ptr addrspace(11), i8, i64, i1)
