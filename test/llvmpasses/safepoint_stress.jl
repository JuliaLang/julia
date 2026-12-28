# This file is a part of Julia. License is MIT: https://julialang.org/license

# RUN: julia --startup-file=no %s | opt --load-pass-plugin=libjulia-codegen%{shlibext} -passes='function(LateLowerGCFrame,FinalLowerGC)' -S - | FileCheck %s


println("""
declare {} addrspace(10)* @alloc()
declare void @one_arg_boxed({} addrspace(10)*)
declare {}*** @julia.ptls_states()
declare {}*** @julia.get_pgcstack()

define void @stress(i64 %a, i64 %b) {
    %pgcstack = call {}*** @julia.get_pgcstack()
    %ptls = call {}*** @julia.ptls_states()
""")

# CHECK: %gcframe = alloca ptr addrspace(10), i32 10002
for i = 1:10000
    println("\t%arg$i = call {} addrspace(10)* @alloc()")
end

for i = 1:10000
    println("\tcall void @one_arg_boxed({} addrspace(10)* %arg$i)")
end

println("""
    ret void
}
""")

# `%arg` stays in the GC frame, so the error branches don't store it again. The checks have no
# safepoint: this takes many minutes if the pass goes back through them for each error branch.
println("""
define void @stress_blocks(ptr %cond) {
    %pgcstack = call ptr @julia.get_pgcstack()
    %arg = call ptr addrspace(10) @alloc()
    call void @one_arg_boxed(ptr addrspace(10) %arg)
    br label %check1
""")

# CHECK-LABEL: @stress_blocks
# CHECK: store ptr addrspace(10) %arg,
# CHECK: err50000:
# CHECK-NEXT: call void @one_arg_boxed(ptr addrspace(10) %arg)
for i = 1:50000
    println("""
    check$i:
        %cond$i = load volatile i1, ptr %cond
        br i1 %cond$i, label %err$i, label %check$(i+1)
    err$i:
        call void @one_arg_boxed(ptr addrspace(10) %arg)
        unreachable
    """)
end

println("""
check50001:
    ret void
}
""")
