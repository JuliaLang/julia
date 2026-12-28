; This file is a part of Julia. License is MIT: https://julialang.org/license

; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(LateLowerGCFrame)' -S %s | FileCheck %s
; RUN: opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(LateLowerGCFrame,FinalLowerGC,instcombine),verify' -S %s | FileCheck %s --check-prefix=OPT

; Test that no undefined pointer is stored into the GC frame

declare ptr @julia.get_pgcstack()
declare ptr addrspace(10) @alloc()
declare void @safepoint() "julia.safepoint"
declare void @use(ptr addrspace(10))

; Without the freeze, InstCombine would turn %obj into a phi node with poison for %top
define void @select_poison(i8 %type) {
; CHECK-LABEL: @select_poison
; CHECK: %x = phi ptr addrspace(10) [ null, %top ], [ %a, %A ], [ null, %B ]
; CHECK: [[COND:%.*]] = freeze i1 %is_a
; CHECK-NEXT: %obj = select i1 [[COND]], ptr addrspace(10) %x, ptr addrspace(10) %y
; CHECK: store ptr addrspace(10) %obj, ptr %gc_slot
; OPT-LABEL: @select_poison
; OPT-NOT: phi ptr {{.*}}poison
; OPT: ret void
top:
  %pgcstack = call ptr @julia.get_pgcstack()
  switch i8 %type, label %join [ i8 1, label %A
                                 i8 2, label %B ]

A:
  %a = call ptr addrspace(10) @alloc()
  br label %join

B:
  %b = call ptr addrspace(10) @alloc()
  br label %join

join:
  %is_a = phi i1 [ poison, %top ], [ true, %A ], [ false, %B ]
  %x = phi ptr addrspace(10) [ poison, %top ], [ %a, %A ], [ null, %B ]
  %y = phi ptr addrspace(10) [ null, %top ], [ null, %A ], [ %b, %B ]
  %obj = select i1 %is_a, ptr addrspace(10) %x, ptr addrspace(10) %y
  call void @safepoint()
  call void @use(ptr addrspace(10) %obj)
  ret void
}

; Pointers that are merged before they are cast to GC pointers. Constants are loaded as
; pointers in address space 0, and InstCombine moves the casts behind the select.
define void @cast(i1 %defined, i1 %c, ptr %a, ptr %b) {
; CHECK-LABEL: @cast
; CHECK: %x = phi ptr [ %a, %def ], [ null, %top ]
; CHECK: [[COND:%.*]] = freeze i1 %is_a
; CHECK-NEXT: %raw = select i1 [[COND]], ptr %x, ptr %b
top:
  %pgcstack = call ptr @julia.get_pgcstack()
  br i1 %defined, label %def, label %join

def:
  br label %join

join:
  %is_a = phi i1 [ %c, %def ], [ poison, %top ]
  %x = phi ptr [ %a, %def ], [ poison, %top ]
  %raw = select i1 %is_a, ptr %x, ptr %b
  %obj = addrspacecast ptr %raw to ptr addrspace(10)
  call void @safepoint()
  call void @use(ptr addrspace(10) %obj)
  ret void
}

; An aggregate that is undefined in part
define {ptr addrspace(10), i8} @aggregate() {
; CHECK-LABEL: @aggregate
; CHECK: ret { ptr addrspace(10), i8 } { ptr addrspace(10) null, i8 1 }
top:
  %pgcstack = call ptr @julia.get_pgcstack()
  ret {ptr addrspace(10), i8} {ptr addrspace(10) poison, i8 1}
}

define <2 x ptr addrspace(10)> @shuffle(<2 x ptr addrspace(10)> %x) {
; CHECK-LABEL: @shuffle
; CHECK: %y = shufflevector {{.*}} <2 x i32> <i32 1, i32 poison>
; CHECK-NEXT: [[Y:%.*]] = shufflevector <2 x ptr addrspace(10)> %y, <2 x ptr addrspace(10)> splat (ptr addrspace(10) null), <2 x i32> <i32 0, i32 3>
; CHECK: ret <2 x ptr addrspace(10)> [[Y]]
top:
  %pgcstack = call ptr @julia.get_pgcstack()
  %y = shufflevector <2 x ptr addrspace(10)> %x, <2 x ptr addrspace(10)> poison, <2 x i32> <i32 1, i32 poison>
  ret <2 x ptr addrspace(10)> %y
}
