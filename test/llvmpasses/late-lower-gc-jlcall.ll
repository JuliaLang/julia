; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(LateLowerGCFrame),verify' -S %s | FileCheck %s

; Lowering the jlcall trampolines passes the pgcstack of the calling function first, whether it
; is an argument or has to be looked up.

declare ptr @julia.get_pgcstack()
declare ptr addrspace(10) @julia.call(ptr, ptr addrspace(10), ...)
declare ptr addrspace(10) @julia.call2(ptr, ptr addrspace(10), ptr addrspace(10), ...)
declare ptr addrspace(10) @julia.call3(ptr, ptr addrspace(11), ...)
declare ptr addrspace(10) @jl_apply_generic_pgcstack(ptr nonnull "gcstack", ptr addrspace(10), ptr, i32)
declare ptr addrspace(10) @jl_invoke_pgcstack(ptr nonnull "gcstack", ptr addrspace(10), ptr, i32, ptr addrspace(10))
declare ptr addrspace(10) @jl_f_intrinsic_call(ptr nonnull "gcstack", ptr addrspace(11), ptr, i32)

define ptr addrspace(10) @call_from_jlcall(ptr nonnull "gcstack" %pgcstack_arg, ptr addrspace(10) %f, ptr %args, i32 %nargs) {
; CHECK-LABEL: @call_from_jlcall
; CHECK-NOT: julia.get_pgcstack
; CHECK: %r = call ptr addrspace(10) @jl_apply_generic_pgcstack(ptr %pgcstack_arg, ptr addrspace(10) %f, ptr %{{.*}}, i32 1)
  %r = call ptr addrspace(10) (ptr, ptr addrspace(10), ...) @julia.call(ptr @jl_apply_generic_pgcstack, ptr addrspace(10) %f, ptr addrspace(10) %f)
  ret ptr addrspace(10) %r
}

define ptr addrspace(10) @call_from_getter(ptr addrspace(10) %f) {
; CHECK-LABEL: @call_from_getter
; CHECK: %pgcstack = call ptr @julia.get_pgcstack()
; CHECK: %r = call ptr addrspace(10) @jl_apply_generic_pgcstack(ptr %pgcstack, ptr addrspace(10) %f, ptr null, i32 0)
  %pgcstack = call ptr @julia.get_pgcstack()
  %r = call ptr addrspace(10) (ptr, ptr addrspace(10), ...) @julia.call(ptr @jl_apply_generic_pgcstack, ptr addrspace(10) %f)
  ret ptr addrspace(10) %r
}

; The first tracked argument of julia.call2 moves to the end.
define ptr addrspace(10) @call2(ptr nonnull "gcstack" %pgcstack_arg, ptr addrspace(10) %mi, ptr addrspace(10) %f, ptr addrspace(10) %x) {
; CHECK-LABEL: @call2
; CHECK: %r = call ptr addrspace(10) @jl_invoke_pgcstack(ptr %pgcstack_arg, ptr addrspace(10) %f, ptr %{{.*}}, i32 1, ptr addrspace(10) %mi)
  %r = call ptr addrspace(10) (ptr, ptr addrspace(10), ptr addrspace(10), ...) @julia.call2(ptr @jl_invoke_pgcstack, ptr addrspace(10) %mi, ptr addrspace(10) %f, ptr addrspace(10) %x)
  ret ptr addrspace(10) %r
}

define ptr addrspace(10) @call3(ptr nonnull "gcstack" %pgcstack_arg, ptr addrspace(11) %f, ptr addrspace(10) %x) {
; CHECK-LABEL: @call3
; CHECK: %r = call ptr addrspace(10) @jl_f_intrinsic_call(ptr %pgcstack_arg, ptr addrspace(11) %f, ptr %{{.*}}, i32 1)
  %r = call ptr addrspace(10) (ptr, ptr addrspace(11), ...) @julia.call3(ptr @jl_f_intrinsic_call, ptr addrspace(11) %f, ptr addrspace(10) %x)
  ret ptr addrspace(10) %r
}

; GPUCompiler removes the lookup of the pgcstack for targets that don't have one.
define ptr addrspace(10) @call_without_pgcstack(ptr addrspace(10) %f) {
; CHECK-LABEL: @call_without_pgcstack
; CHECK: %r = call ptr addrspace(10) @jl_apply_generic_pgcstack(ptr null, ptr addrspace(10) %f, ptr null, i32 0)
  %r = call ptr addrspace(10) (ptr, ptr addrspace(10), ...) @julia.call(ptr @jl_apply_generic_pgcstack, ptr addrspace(10) %f)
  ret ptr addrspace(10) %r
}

; The argument is used even if there is a lookup too, such as one that was inlined from an llvmcall,
; which comes too late for the first call.
define ptr addrspace(10) @call_with_late_getter(ptr nonnull "gcstack" %pgcstack_arg, ptr addrspace(10) %f) {
; CHECK-LABEL: @call_with_late_getter
; CHECK: call void @julia.push_gc_frame
; CHECK: %r = call ptr addrspace(10) @jl_apply_generic_pgcstack(ptr %pgcstack_arg, ptr addrspace(10) %f, ptr %{{.*}}, i32 1)
; CHECK: %pgcstack = call ptr @julia.get_pgcstack()
; CHECK: %s = call ptr addrspace(10) @jl_apply_generic_pgcstack(ptr %pgcstack_arg, ptr addrspace(10) %f, ptr %{{.*}}, i32 1)
  %r = call ptr addrspace(10) (ptr, ptr addrspace(10), ...) @julia.call(ptr @jl_apply_generic_pgcstack, ptr addrspace(10) %f, ptr addrspace(10) %f)
  %pgcstack = call ptr @julia.get_pgcstack()
  %s = call ptr addrspace(10) (ptr, ptr addrspace(10), ...) @julia.call(ptr @jl_apply_generic_pgcstack, ptr addrspace(10) %f, ptr addrspace(10) %r)
  store volatile i64 0, ptr %pgcstack
  ret ptr addrspace(10) %s
}
