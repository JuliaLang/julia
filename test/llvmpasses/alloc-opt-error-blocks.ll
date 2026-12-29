; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(AllocOpt)' -S %s | FileCheck %s

@tag = external addrspace(10) global {}

declare ptr @julia.get_pgcstack()
declare noalias ptr addrspace(10) @julia.gc_alloc_obj(ptr, i64, ptr addrspace(10))
declare ptr @julia.pointer_from_objref(ptr addrspace(11))
declare void @throw(ptr addrspace(10))
declare void @throw_derived(ptr addrspace(11))
declare void @use_ptr(ptr)
declare i32 @setjmp() returns_twice

; The heap allocation is only made on the path that throws.
; CHECK-LABEL: @sink_bits
; CHECK-NOT: gc_alloc_obj
; CHECK: err:
; CHECK: [[COPY:%.*]] = call {{.*}}@julia.gc_alloc_obj
; CHECK: store i64
; CHECK: store i64 7
; CHECK: call void @throw(ptr addrspace(10) [[COPY]])
; CHECK: ok:
; CHECK-NOT: gc_alloc_obj
; CHECK: ret i64
define i64 @sink_bits(i64 %a, i1 %c) {
top:
  %pgcstack = call ptr @julia.get_pgcstack()
  %v = call noalias align 8 ptr addrspace(10) @julia.gc_alloc_obj(ptr %pgcstack, i64 16, ptr addrspace(10) @tag)
  %d = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store i64 %a, ptr addrspace(11) %d, align 8
  %f = getelementptr inbounds i8, ptr addrspace(11) %d, i64 8
  store i64 %a, ptr addrspace(11) %f, align 8
  br i1 %c, label %err, label %ok

err:
  store i64 7, ptr addrspace(11) %f, align 8
  call void @throw(ptr addrspace(10) %v)
  unreachable

ok:
  %r = load i64, ptr addrspace(11) %f, align 8
  ret i64 %r
}

; Each error block gets its own copy, and references are copied too.
; CHECK-LABEL: @sink_refs
; CHECK-NOT: gc_alloc_obj
; CHECK: err1:
; CHECK: call {{.*}}@julia.gc_alloc_obj
; CHECK: store ptr addrspace(10)
; CHECK: call void @throw(
; CHECK: err2:
; CHECK: call {{.*}}@julia.gc_alloc_obj
; CHECK: store ptr addrspace(10)
; CHECK: call void @throw_derived(
; CHECK: ok:
; CHECK-NOT: gc_alloc_obj
define ptr addrspace(10) @sink_refs(ptr addrspace(10) %x, i1 %c1, i1 %c2) {
top:
  %pgcstack = call ptr @julia.get_pgcstack()
  %v = call noalias align 8 ptr addrspace(10) @julia.gc_alloc_obj(ptr %pgcstack, i64 8, ptr addrspace(10) @tag)
  %d = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store ptr addrspace(10) %x, ptr addrspace(11) %d, align 8
  br i1 %c1, label %err1, label %next

err1:
  call void @throw(ptr addrspace(10) %v)
  unreachable

next:
  br i1 %c2, label %err2, label %ok

err2:
  call void @throw_derived(ptr addrspace(11) %d)
  unreachable

ok:
  %r = load ptr addrspace(10), ptr addrspace(11) %d, align 8
  ret ptr addrspace(10) %r
}

; A handler in the same function can see the object after the throw.
; CHECK-LABEL: @no_sink_handler
; CHECK: gc_alloc_obj
; CHECK: err:
; CHECK-NOT: gc_alloc_obj
; CHECK: ret i64
define i64 @no_sink_handler(i64 %a, i1 %c) {
top:
  %pgcstack = call ptr @julia.get_pgcstack()
  %v = call noalias align 8 ptr addrspace(10) @julia.gc_alloc_obj(ptr %pgcstack, i64 8, ptr addrspace(10) @tag)
  %d = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store i64 %a, ptr addrspace(11) %d, align 8
  %j = call i32 @setjmp() returns_twice
  %jz = icmp eq i32 %j, 0
  br i1 %jz, label %try, label %ok

try:
  br i1 %c, label %err, label %ok

err:
  call void @throw(ptr addrspace(10) %v)
  unreachable

ok:
  %r = load i64, ptr addrspace(11) %d, align 8
  ret i64 %r
}

; Code with a raw pointer could write to the original instead of the copy.
; CHECK-LABEL: @no_sink_pointer
; CHECK: gc_alloc_obj
; CHECK: err:
; CHECK-NOT: gc_alloc_obj
; CHECK: ret void
define void @no_sink_pointer(i64 %a, i1 %c) {
top:
  %pgcstack = call ptr @julia.get_pgcstack()
  %v = call noalias align 8 ptr addrspace(10) @julia.gc_alloc_obj(ptr %pgcstack, i64 8, ptr addrspace(10) @tag)
  %d = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store i64 %a, ptr addrspace(11) %d, align 8
  %p = call ptr @julia.pointer_from_objref(ptr addrspace(11) %d)
  call void @use_ptr(ptr %p)
  br i1 %c, label %err, label %ok

err:
  call void @throw(ptr addrspace(10) %v)
  unreachable

ok:
  ret void
}

; The object is stored in another object that is thrown, and a field is accessed as two types.
; CHECK-LABEL: @sink_stored
; CHECK-NOT: gc_alloc_obj
; CHECK: err:
; CHECK: [[COPY:%.*]] = call {{.*}}@julia.gc_alloc_obj(ptr %pgcstack, i64 8
; CHECK: store i64
; CHECK: [[EXC:%.*]] = call {{.*}}@julia.gc_alloc_obj(ptr %pgcstack, i64 16
; CHECK: store ptr addrspace(10) [[COPY]]
; CHECK: call void @throw(ptr addrspace(10) [[EXC]])
; CHECK: ok:
; CHECK-NOT: gc_alloc_obj
; CHECK: ret double
define double @sink_stored(double %a, i1 %c) {
top:
  %pgcstack = call ptr @julia.get_pgcstack()
  %v = call noalias align 8 ptr addrspace(10) @julia.gc_alloc_obj(ptr %pgcstack, i64 8, ptr addrspace(10) @tag)
  %d = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store i64 0, ptr addrspace(11) %d, align 8
  store double %a, ptr addrspace(11) %d, align 8
  br i1 %c, label %err, label %ok

err:
  %exc = call noalias align 8 ptr addrspace(10) @julia.gc_alloc_obj(ptr %pgcstack, i64 16, ptr addrspace(10) @tag)
  %excd = addrspacecast ptr addrspace(10) %exc to ptr addrspace(11)
  store ptr addrspace(10) %v, ptr addrspace(11) %excd, align 8
  call void @throw(ptr addrspace(10) %exc)
  unreachable

ok:
  %r = load double, ptr addrspace(11) %d, align 8
  ret double %r
}

; The exception is copied too. The object must be the older of the two copies, since the store
; has no write barrier.
; CHECK-LABEL: @sink_both
; CHECK-NOT: gc_alloc_obj
; CHECK: err:
; CHECK: [[OBJ:%.*]] = call {{.*}}@julia.gc_alloc_obj(ptr %pgcstack, i64 8
; CHECK: [[EXC:%.*]] = call {{.*}}@julia.gc_alloc_obj(ptr %pgcstack, i64 16
; CHECK: store ptr addrspace(10) [[OBJ]]
; CHECK: call void @throw(ptr addrspace(10) [[EXC]])
; CHECK: ok:
define i64 @sink_both(i64 %a, i1 %c, i1 %c2) {
top:
  %pgcstack = call ptr @julia.get_pgcstack()
  %v = call noalias align 8 ptr addrspace(10) @julia.gc_alloc_obj(ptr %pgcstack, i64 8, ptr addrspace(10) @tag)
  %d = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store i64 %a, ptr addrspace(11) %d, align 8
  br i1 %c, label %new, label %ok

new:
  %exc = call noalias align 8 ptr addrspace(10) @julia.gc_alloc_obj(ptr %pgcstack, i64 16, ptr addrspace(10) @tag)
  %excd = addrspacecast ptr addrspace(10) %exc to ptr addrspace(11)
  br i1 %c2, label %err, label %typeerr

typeerr:
  call void @throw(ptr addrspace(10) null)
  unreachable

err:
  store ptr addrspace(10) %v, ptr addrspace(11) %excd, align 8
  call void @throw(ptr addrspace(10) %exc)
  unreachable

ok:
  %r = load i64, ptr addrspace(11) %d, align 8
  ret i64 %r
}

; The exception stays allocated before the error block, so a copy of the object would be newer
; than it, and the store has no write barrier.
; CHECK-LABEL: @no_sink_older_parent
; CHECK: gc_alloc_obj(ptr %pgcstack, i64 8
; CHECK: gc_alloc_obj(ptr %pgcstack, i64 16
; CHECK: err:
; CHECK-NOT: gc_alloc_obj
; CHECK: ret i64
define i64 @no_sink_older_parent(i64 %a, i1 %c, i1 %c2) {
top:
  %pgcstack = call ptr @julia.get_pgcstack()
  %v = call noalias align 8 ptr addrspace(10) @julia.gc_alloc_obj(ptr %pgcstack, i64 8, ptr addrspace(10) @tag)
  %d = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store i64 %a, ptr addrspace(11) %d, align 8
  br i1 %c, label %new, label %ok

new:
  %exc = call noalias align 8 ptr addrspace(10) @julia.gc_alloc_obj(ptr %pgcstack, i64 16, ptr addrspace(10) @tag)
  %excd = addrspacecast ptr addrspace(10) %exc to ptr addrspace(11)
  call void @throw(ptr addrspace(10) %exc)
  br i1 %c2, label %err, label %typeerr

typeerr:
  call void @throw(ptr addrspace(10) null)
  unreachable

err:
  store ptr addrspace(10) %v, ptr addrspace(11) %excd, align 8
  call void @throw(ptr addrspace(10) %exc)
  unreachable

ok:
  %r = load i64, ptr addrspace(11) %d, align 8
  ret i64 %r
}

; CHECK-LABEL: @no_sink_out_of_bounds
; CHECK: gc_alloc_obj
; CHECK: err:
; CHECK-NOT: i32 4096
; CHECK: ret i64
define i64 @no_sink_out_of_bounds(i64 %a, i1 %c, i1 %never) {
top:
  %pgcstack = call ptr @julia.get_pgcstack()
  %v = call noalias align 8 ptr addrspace(10) @julia.gc_alloc_obj(ptr %pgcstack, i64 8, ptr addrspace(10) @tag)
  %d = addrspacecast ptr addrspace(10) %v to ptr addrspace(11)
  store i64 %a, ptr addrspace(11) %d, align 8
  br i1 %c, label %err, label %next

err:
  call void @throw(ptr addrspace(10) %v)
  unreachable

next:
  br i1 %never, label %oob, label %ok

oob:
  %f = getelementptr inbounds i8, ptr addrspace(11) %d, i64 4096
  %x = load i64, ptr addrspace(11) %f, align 8
  ret i64 %x

ok:
  %r = load i64, ptr addrspace(11) %d, align 8
  ret i64 %r
}
