# This file is a part of Julia. License is MIT: https://julialang.org/license

using Base: llvmcall
using InteractiveUtils: code_llvm
using Libdl

#function add1234(x::Tuple{Int32,Int32,Int32,Int32})
#    llvmcall("""%3 = add <4 x i32> %1, %0
#                ret <4 x i32> %3""",
#        Tuple{Int32,Int32,Int32,Int32},
#        Tuple{Tuple{Int32,Int32,Int32,Int32},
#        Tuple{Int32,Int32,Int32,Int32}},
#        (Int32(1),Int32(2),Int32(3),Int32(4)),
#        x)
#end
#
#function add1234(x::NTuple{4,Int64})
#    llvmcall("""%3 = add <4 x i64> %1, %0
#      ret <4 x i64> %3""",NTuple{4,Int64},
#      Tuple{NTuple{4,Int64},NTuple{4,Int64}},
#        (Int64(1),Int64(2),Int64(3),Int64(4)),
#      x)
#end
#
function add1234(x::Tuple{Int32,Int32,Int32,Int32})
    llvmcall("""%3 = extractvalue [4 x i32] %0, 0
      %4 = extractvalue [4 x i32] %0, 1
      %5 = extractvalue [4 x i32] %0, 2
      %6 = extractvalue [4 x i32] %0, 3
      %7 = extractvalue [4 x i32] %1, 0
      %8 = extractvalue [4 x i32] %1, 1
      %9 = extractvalue [4 x i32] %1, 2
      %10 = extractvalue [4 x i32] %1, 3
      %11 = add i32 %3, %7
      %12 = add i32 %4, %8
      %13 = add i32 %5, %9
      %14 = add i32 %6, %10
      %15 = insertvalue [4 x i32] undef, i32 %11, 0
      %16 = insertvalue [4 x i32] %15, i32 %12, 1
      %17 = insertvalue [4 x i32] %16, i32 %13, 2
      %18 = insertvalue [4 x i32] %17, i32 %14, 3
      ret [4 x i32] %18""",Tuple{Int32,Int32,Int32,Int32},
      Tuple{Tuple{Int32,Int32,Int32,Int32},Tuple{Int32,Int32,Int32,Int32}},
        (Int32(1),Int32(2),Int32(3),Int32(4)),
        x)
end

@test add1234(map(Int32,(2,3,4,5))) === map(Int32,(3,5,7,9))
#@test add1234(map(Int64,(2,3,4,5))) === map(Int64,(3,5,7,9))

# Test whether llvmcall escapes the function name correctly
baremodule PlusTest
    using Base: llvmcall
    using Test
    using Base

    function +(x::Int32, y::Int32)
        llvmcall("""%3 = add i32 %1, %0
                    ret i32 %3""",
            Int32,
            Tuple{Int32, Int32},
            x,
            y)
    end
    @test Int32(1) + Int32(2) == Int32(3)
end

# issue #11800
@test_throws ErrorException eval(Expr(:call,Core.Intrinsics.llvmcall,
    """%3 = add i32 %1, %0
       ret i32 %3""", Int32, Tuple{Int32, Int32},
        Int32(1), Int32(2))) # llvmcall must be compiled to be called

#Since LLVM 18, LLVM makes a best effort to automatically include the intrinsics
function undeclared_ceil(x::Float64)
    llvmcall("""%2 = call double @llvm.ceil.f64(double %0)
        ret double %2""", Float64, Tuple{Float64}, x)
end
@test undeclared_ceil(4.2) == 5.0
@test undeclared_ceil(4.2) == 5.0

function declared_floor(x::Float64)
    llvmcall(
        ("""declare double @llvm.floor.f64(double)
            define double @entry(double) #0 {
            1:
                %2 = call double @llvm.floor.f64(double %0)
                ret double %2
            }
            attributes #0 = { alwaysinline }
         """, "entry"), Float64, Tuple{Float64}, x)
end
@test declared_floor(4.2) ≈ 4.
ir = sprint(code_llvm, declared_floor, Tuple{Float64})
@test occursin("call double @llvm.floor.f64", ir) # should be inlined

function doubly_declared_floor(x::Float64)
    llvmcall(
        ("""declare double @llvm.floor.f64(double)
            define double @entry(double) #0 {
            1:
                %2 = call double @llvm.floor.f64(double %0)
                ret double %2
            }
            attributes #0 = { alwaysinline }
         """, "entry"), Float64, Tuple{Float64}, x+1)-1
end
@test doubly_declared_floor(4.2) ≈ 4.

function doubly_declared2_trunc(x::Float64)
    a = llvmcall(
        ("""declare double @llvm.trunc.f64(double)
            define double @entry(double) #0 {
            1:
                %2 = call double @llvm.trunc.f64(double %0)
                ret double %2
            }
            attributes #0 = { alwaysinline }
         """, "entry"), Float64, Tuple{Float64}, x)
    b = llvmcall(
        ("""declare double @llvm.trunc.f64(double)
            define double @entry(double) #0 {
            1:
                %2 = call double @llvm.trunc.f64(double %0)
                ret double %2
            }
            attributes #0 = { alwaysinline }
         """, "entry"), Float64, Tuple{Float64}, x+1)-1
    a + b
end
@test doubly_declared2_trunc(4.2) ≈ 8.

# Test for proper mangling of external (C) functions
function call_jl_errno()
    llvmcall(
        ("""declare i32 @jl_errno()
            define i32 @entry() #0 {
            0:
                %r = call i32 @jl_errno()
                ret i32 %r
            }
            attributes #0 = { alwaysinline }
         """, "entry"),Int32,Tuple{})
end
call_jl_errno()

# Test for proper parenting
local foo
function foo()
    # this IR snippet triggers an optimization relying
    # on the llvmcall function having a parent module
    Base.llvmcall(
     """%1 = getelementptr i64, i64* null, i64 1
        ret void""",
    Cvoid, Tuple{})
end
code_llvm(devnull, foo, ())

# Issue #48093 - test that non-external globals are not deduplicated
function kernel()
    Base.llvmcall(("""
        @shmem = internal global i8 0, align 8
        define void @entry() {
            store i8 1, i8* @shmem
            ret void
        }""", "entry"), Cvoid, Tuple{})
    Base.llvmcall(("""
        @shmem = internal global i8 0, align 8
        define i8 @entry() {
            %1 = load i8, i8* @shmem
            ret i8 %1
        }""", "entry"), UInt8, Tuple{})
end
@test kernel() == 0x00

# Local definitions in the IR module may be unnamed, or dropped when linking because
# nothing references them
function llvmcall_unreferenced_local(x::Int32)
    Base.llvmcall(("""
        define internal i32 @unused() {
            ret i32 1
        }
        define i32 @entry(i32 %x) {
            ret i32 %x
        }""", "entry"), Int32, Tuple{Int32}, x)
end
@test llvmcall_unreferenced_local(Int32(7)) === Int32(7)
function llvmcall_unnamed_local(x::Int32)
    Base.llvmcall(("""
        define internal i32 @0(i32 %x) {
            ret i32 %x
        }
        define i32 @entry(i32 %x) {
            %r = call i32 @0(i32 %x)
            ret i32 %r
        }""", "entry"), Int32, Tuple{Int32}, x)
end
@test llvmcall_unnamed_local(Int32(7)) === Int32(7)

# If this test breaks, you've probably broken Cxx.jl - please check
module LLVMCallFunctionTest
    using Base: llvmcall
    using Test

    const libllvmcalltest = "libllvmcalltest"
    const the_ir = unsafe_string(ccall((:MakeIdentityFunction, libllvmcalltest), Cstring, (Any,), Any))

    @eval really_complicated_identity(x) = llvmcall(($(the_ir), "identity"), Any, Tuple{Any}, x)

    mutable struct boxed_struct
    end
    let x = boxed_struct()
        @test really_complicated_identity(x) === x
    end

    # Define two functions that each compute the address of a dedicated internal global variable.
    # The names of these globals are the same, so if their linkages are overwritten, then the
    # linker will merge the globals. Consequently, we can test that linkage is preserved by testing
    # that the addresses of the globals differ. The next few lines of code do just that.
    const the_other_ir1 = unsafe_string(ccall((:MakeLoadGlobalFunction, libllvmcalltest), Cstring, ()))
    const the_other_ir2 = unsafe_string(ccall((:MakeLoadGlobalFunction, libllvmcalltest), Cstring, ()))

    @eval global_value_address1() = llvmcall(($(the_other_ir1), "load_global_var"), Int64, Tuple{})
    @eval global_value_address2() = llvmcall(($(the_other_ir2), "load_global_var"), Int64, Tuple{})

    @test global_value_address1() != global_value_address2()

    # definitions that other modules could link to are rejected
    for linkage in ("", "weak", "weak_odr", "linkonce", "linkonce_odr", "common")
        ir = """
            @test_shared_global = $linkage global i32 0
            define i32 @entry() {
                %v = load i32, ptr @test_shared_global
                ret i32 %v
            }"""
        f = @eval () -> llvmcall(($ir, "entry"), Int32, Tuple{})
        @test_throws "must have internal or private linkage" Base.invokelatest(f)
    end
    for linkage in ("", "internal")
        ir = """
            @test_alias_storage = internal global i32 7
            @test_shared_alias = $linkage alias i32, ptr @test_alias_storage
            define i32 @entry() {
                %v = load i32, ptr @test_shared_alias
                ret i32 %v
            }"""
        f = @eval () -> llvmcall(($ir, "entry"), Int32, Tuple{})
        if linkage == "internal"
            @test Base.invokelatest(f) == 7
        else
            @test_throws "must have internal or private linkage" Base.invokelatest(f)
        end
    end
end

# issue 34166
f34166(x) = Base.llvmcall("ret i$(Sys.WORD_SIZE) %0", Int, (Int,), x)
@test_throws ErrorException f34166(1)

# Test that codegen can construct constant LLVMPtr #38864
struct MyStruct
    kern::UInt64
    ptr::Core.LLVMPtr{UInt8,1}
end
MyStruct(kern) = MyStruct(kern, reinterpret(Core.LLVMPtr{UInt8,1}, 0))
MyStruct() = MyStruct(0)
s = MyStruct()

# ensure LLVMPtr properly subtypes
@test eltype(supertype(Core.LLVMPtr{UInt8,1})) <: UInt8
@test s.kern == 0
@test reinterpret(Int, s.ptr) == 0

function too_few_args(x::Int32, y::Int32)
    llvmcall("""%3 = add i32 %1, %0
                ret i32 %3""",
        Int32,
        Tuple{Int32, Int32},
        x)
end
@test_throws ErrorException too_few_args(Int32(1), Int32(1))

function too_many_args(x::Int32, y::Int32)
    llvmcall("""%3 = add i32 %1, %0
                ret i32 %3""",
        Int32,
        Tuple{Int32, Int32},
        x,y,x)
end
@test_throws ErrorException too_many_args(Int32(1), Int32(1))

llvmcall_nothing_arg() = Core.Intrinsics.llvmcall("ret i8 0", Int8, Tuple{Nothing}, nothing)
@test_throws ErrorException llvmcall_nothing_arg()

@testset "@llvmcall" begin
    sqrt_f64(x) = @llvmcall llvm.sqrt.f64(x::Float64)::Float64
    @test sqrt_f64(4.0) === 2.0
    # without the overload suffix, the overload follows the argument types
    sqrt_f32(x) = @llvmcall llvm.sqrt(x::Float32)::Float32
    @test sqrt_f32(9f0) === 3f0
    sqrt_v2(x) = @llvmcall llvm.sqrt(x::NTuple{2,VecElement{Float64}})::NTuple{2,VecElement{Float64}}
    @test sqrt_v2((VecElement(4.0), VecElement(9.0))) === (VecElement(2.0), VecElement(3.0))
    # arguments are converted as for `@ccall`
    sqrt_int(x::Int) = @llvmcall llvm.sqrt.f64(x::Float64)::Float64
    @test sqrt_int(4) === 2.0

    ex = @macroexpand @llvmcall llvm.amdgcn.mfma.f32.var"32x32x1f32"(x::Float32)::Float32
    @test ex.args[2] == "llvm.amdgcn.mfma.f32.32x32x1f32"
    @test ex.args[3] == Expr(:cconv, (:llvmcall, UInt16(0), false), 0)

    err = ArgumentError("@llvmcall needs an LLVM intrinsic name, such as `llvm.sqrt`")
    @test_throws err @macroexpand @llvmcall sqrt(x::Float64)::Float64
    @test_throws err @macroexpand @llvmcall libllvm.sqrt(x::Float64)::Float64
    @test_throws err @macroexpand @llvmcall $p(x::Float64)::Float64
    @test_throws ArgumentError("@llvmcall does not take varargs") @macroexpand @llvmcall llvm.f(x::Cint; y::Cint)::Cint
end

# Intrinsics that belong to a different target cannot be selected by the host back-end.
# LLVM reports that as a fatal error (`LLVM ERROR: Cannot select: intrinsic ...`) and
# aborts the process, so such code must be rejected during codegen instead. This matters
# for ahead-of-time compilation (`--output-o`, PackageCompiler.jl, juliac), which compiles
# every concretely-typed method whether or not it is ever called: GPU packages define
# methods whose bodies are only valid on the device (JuliaGPU/GPUCompiler.jl#611).
@testset "intrinsics of another target" begin
    script = """
        f_nvvm() = ccall("llvm.nvvm.membar.cta", llvmcall, Cvoid, ())
        g_nvvm() = Base.llvmcall((\"""
            declare i32 @llvm.nvvm.read.ptx.sreg.tid.x()
            define i32 @entry() {
                %r = call i32 @llvm.nvvm.read.ptx.sreg.tid.x()
                ret i32 %r
            }\""", "entry"), Int32, Tuple{})
        h_amdgcn() = ccall("llvm.amdgcn.s.barrier", llvmcall, Cvoid, ())
        for f in (f_nvvm, g_nvvm, h_amdgcn)
            try
                f()
                exit(1)  # ran to completion
            catch err
                err isa ErrorException || exit(2)
                occursin("not available", err.msg) || exit(3)
            end
        end
        exit(0)
        """
    cmd = `$(Base.julia_cmd()) --startup-file=no -e $script`
    @test success(pipeline(cmd; stderr=devnull))
end

# The opposite direction: intrinsics of the host target must still be accepted, both as
# `ccall(..., llvmcall, ...)` and declared in a `Base.llvmcall` module. Only intrinsics
# that do not require an ISA extension are used, so that this holds on any CPU of the target.
@testset "intrinsics of the host target" begin
    @static if Sys.ARCH === :x86_64 || Sys.ARCH === :i686
        host_ccall() = ccall("llvm.x86.sse2.pause", llvmcall, Cvoid, ())
        host_ir() = Base.llvmcall(("""
            declare void @llvm.x86.sse2.pause()
            define void @entry() {
                call void @llvm.x86.sse2.pause()
                ret void
            }""", "entry"), Cvoid, Tuple{})
    elseif Sys.ARCH === :aarch64
        host_ccall() = ccall("llvm.aarch64.isb", llvmcall, Cvoid, (Int32,), Int32(15))
        host_ir() = Base.llvmcall(("""
            declare void @llvm.aarch64.isb(i32)
            define void @entry() {
                call void @llvm.aarch64.isb(i32 15)
                ret void
            }""", "entry"), Cvoid, Tuple{})
    elseif Sys.ARCH === :armv7l || Sys.ARCH === :armv6l
        host_ccall() = ccall("llvm.arm.hint", llvmcall, Cvoid, (Int32,), Int32(0))
        host_ir() = Base.llvmcall(("""
            declare void @llvm.arm.hint(i32)
            define void @entry() {
                call void @llvm.arm.hint(i32 0)
                ret void
            }""", "entry"), Cvoid, Tuple{})
    elseif Sys.ARCH === :powerpc64le
        host_ccall() = ccall("llvm.ppc.lwsync", llvmcall, Cvoid, ())
        host_ir() = Base.llvmcall(("""
            declare void @llvm.ppc.lwsync()
            define void @entry() {
                call void @llvm.ppc.lwsync()
                ret void
            }""", "entry"), Cvoid, Tuple{})
    else
        # riscv64: every `llvm.riscv.*` intrinsic requires an ISA extension (e.g.
        # `llvm.riscv.pause` needs Zihintpause, which `generic-rv64` lacks).
        host_ccall() = nothing
        host_ir() = nothing
    end
    @test host_ccall() === nothing
    @test host_ir() === nothing
end

# A symbol that does not exist is an error when the code that uses it runs, as for a `ccall`
@testset "missing external symbols" begin
    missing_ir(x) = llvmcall(("""
        declare i64 @llvmcall_missing_ir(i64)
        define i64 @entry(i64 %x) {
            %y = call i64 @llvmcall_missing_ir(i64 %x)
            ret i64 %y
        }""", "entry"), Int64, Tuple{Int64}, x)
    @test_throws "could not load symbol \"llvmcall_missing_ir\"" missing_ir(Int64(1))
    @test_throws "could not load symbol \"llvmcall_missing_ir\"" missing_ir(Int64(1))

    missing_ccall(c, x) = c ? ccall("extern llvmcall_missing_ccall", llvmcall, Any, (Any,), x) : x
    @test_throws "could not load symbol \"llvmcall_missing_ccall\"" missing_ccall(true, 1)
    @test missing_ccall(false, 1) === 1

    missing_var() = llvmcall(("""
        @llvmcall_missing_var = external global [2 x i32]
        define i32 @entry() {
            %x = load i32, ptr getelementptr ([2 x i32], ptr @llvmcall_missing_var, i64 0, i64 1)
            ret i32 %x
        }""", "entry"), Int32, Tuple{})
    @test_throws "could not load symbol \"llvmcall_missing_var\"" missing_var()
    guarded_var(c) = c ? missing_var() : Int32(1)
    @test_throws "could not load symbol \"llvmcall_missing_var\"" guarded_var(true)
    @test guarded_var(false) === Int32(1)

    missing_phi(x) = llvmcall(("""
        declare void @llvmcall_missing_phi()
        define ptr @entry(i64 %x) {
        top:
            switch i64 %x, label %other [ i64 1, label %exit
                                          i64 2, label %exit ]
        other:
            call void asm sideeffect "", ""()
            br label %exit
        exit:
            %p = phi ptr [ @llvmcall_missing_phi, %top ], [ @llvmcall_missing_phi, %top ], [ null, %other ]
            ret ptr %p
        }""", "entry"), Ptr{Cvoid}, Tuple{Int64}, x)
    @test_throws "could not load symbol \"llvmcall_missing_phi\"" missing_phi(Int64(1))

    @static if !Sys.iswindows()
        # The JIT cannot link a missing `extern_weak` symbol on Windows
        missing_weak() = llvmcall(("""
            declare extern_weak void @llvmcall_missing_weak()
            define ptr @entry() {
                ret ptr @llvmcall_missing_weak
            }""", "entry"), Ptr{Cvoid}, Tuple{})
        @test missing_weak() === C_NULL

        # The symbol is found once a library that defines it is loaded. This needs a process in
        # which no other test has loaded that library.
        script = """
            using Libdl
            f() = ccall("extern get_c_int", llvmcall, Cint, ())
            before = try f() catch err; err end
            dlopen($(repr(dlpath("libccalltest"))), RTLD_GLOBAL)
            print(before isa ErrorException, " ", f() isa Cint)
            """
        @test read(`$(Base.julia_cmd()) --startup-file=no -e $script`, String) == "true true"
    end
end

# Windows unwinds a JIT function with a frame only through its function table entry, and entries
# are registered per function symbol. Private functions can lack a symbol, so a fault below one
# (e.g. a lazy `ccall` thunk resolving its symbol) could not be dispatched and killed the process.
# `@0` is unnamed so that llvmcall's own name-based linkage fixup does not reach it, and
# `@__unnamed_1` takes the name LLVM would otherwise give it.
@static if Sys.iswindows() && Sys.ARCH === :x86_64
@testset "private JIT functions have unwind entries" begin
    private_helper(c) = Base.llvmcall(("""
        define private i64 @0(i64 %x) noinline "frame-pointer"="all" {
            %y = add i64 %x, 1
            ret i64 %y
        }

        define internal i64 @__unnamed_1(i64 %x) noinline "frame-pointer"="all" {
            %y = add i64 %x, 2
            ret i64 %y
        }

        define ptr @entry(i8 %c) {
            %b = trunc i8 %c to i1
            %p = select i1 %b, ptr @0, ptr @__unnamed_1
            ret ptr %p
        }""", "entry"), Ptr{Cvoid}, Tuple{Bool}, c)
    fptr = private_helper(true)
    @test fptr != private_helper(false)
    base = Ref{UInt64}(0)
    entry = ccall((:RtlLookupFunctionEntry, "kernel32"), Ptr{UInt32},
                  (Ptr{Cvoid}, Ref{UInt64}, Ptr{Cvoid}), fptr, base, C_NULL)
    @test entry != C_NULL
    if entry != C_NULL
        # RUNTIME_FUNCTION.BeginAddress
        @test base[] + unsafe_load(entry, 1) == UInt64(fptr)
    end
end
end

# Check that the JIT resolves libm calls and preserves their rounding semantics on all
# platforms, including the Windows aliases. `nobuiltin` prevents replacement by instructions.
@testset "JIT libm libcalls" begin
    unary = Dict{String, Function}()
    unary_cases = (("rint", Float64, "double", 2.0), ("rintf", Float32, "float", 2f0),
                   ("trunc", Float64, "double", 2.0), ("truncf", Float32, "float", 2f0),
                   ("floor", Float64, "double", 2.0), ("floorf", Float32, "float", 2f0),
                   ("ceil", Float64, "double", 3.0), ("ceilf", Float32, "float", 3f0))
    for (name, T, llt, _) in unary_cases
        unary[name] = @eval (x::$T) -> Base.llvmcall(($"""
            declare $llt @$name($llt)
            define $llt @entry($llt %x) {
                %y = call $llt @$name($llt %x) nobuiltin
                ret $llt %y
            }""", "entry"), $T, Tuple{$T}, x)
    end
    binary = Dict{String, Function}()
    for (name, llt) in (("fmodf", "float"), ("powf", "float"))
        binary[name] = @eval (x::Float32, y::Float32) -> Base.llvmcall(($"""
            declare $llt @$name($llt, $llt)
            define $llt @entry($llt %x, $llt %y) {
                %r = call $llt @$name($llt %x, $llt %y) nobuiltin
                ret $llt %r
            }""", "entry"), Float32, Tuple{Float32, Float32}, x, y)
    end
    ternary = Dict{String, Function}()
    for (name, T, llt) in (("fma", Float64, "double"), ("fmaf", Float32, "float"))
        ternary[name] = @eval (x::$T, y::$T, z::$T) -> Base.llvmcall(($"""
            declare $llt @$name($llt, $llt, $llt)
            define $llt @entry($llt %x, $llt %y, $llt %z) {
                %r = call $llt @$name($llt %x, $llt %y, $llt %z) nobuiltin
                ret $llt %r
            }""", "entry"), $T, Tuple{$T, $T, $T}, x, y, z)
    end

    function call_libm(f, args, mode)
        if mode === nothing
            return Base.invokelatest(f, args...)
        end
        # Restore the mode before asserting; keep inputs opaque to inference.
        Base.Rounding.setrounding_raw(typeof(first(args)), Base.Rounding.to_fenv(mode)) do
            Base.invokelatest(f, map(Base.inferencebarrier, args)...)
        end
    end

    function test_libcall(func_name, f, args, expected; mode=nothing)
        @test call_libm(f, args, mode) === expected context=(; func_name, args, mode)
    end

    @testset "symbol resolution" begin
        for (name, T, _, expected) in unary_cases
            test_libcall(name, unary[name], (T(2.25),), expected)
        end
        for (name, args, expected) in (("fmodf", (7f0, 3f0), 1f0), ("powf", (7f0, 2f0), 49f0))
            test_libcall(name, binary[name], args, expected)
        end
        for (name, T) in (("fma", Float64), ("fmaf", Float32))
            test_libcall(name, ternary[name], (T(2), T(3), T(1)), T(7))
        end
    end

    @testset "rounding semantics" begin
        modes = (RoundUp, RoundDown, RoundToZero, RoundNearest)
        @testset "rint/rintf" begin
            expectations = ((RoundUp, 3, -2), (RoundDown, 2, -3),
                            (RoundToZero, 2, -2), (RoundNearest, 2, -2))
            # 2.5 also exercises ties-to-even.
            for (name, T) in (("rint", Float64), ("rintf", Float32)),
                (mode, positive, negative) in expectations, x in (T(2.25), T(2.5))
                test_libcall(name, unary[name], (x,), T(positive); mode)
                test_libcall(name, unary[name], (-x,), T(negative); mode)
            end
        end

        @testset "trunc/truncf/floor/floorf/ceil/ceilf" begin
            cases = (("trunc", Float64, -2, 2), ("truncf", Float32, -2, 2),
                     ("floor", Float64, -3, 2), ("floorf", Float32, -3, 2),
                     ("ceil", Float64, -2, 3), ("ceilf", Float32, -2, 3))
            for (name, T, negative, positive) in cases, mode in modes
                test_libcall(name, unary[name], (T(-2.25),), T(negative); mode)
                test_libcall(name, unary[name], (T(2.25),), T(positive); mode)
            end
        end

        @testset "fmodf/powf" begin
            cases = (("fmodf", (-7f0, 3f0), -1f0), ("fmodf", (7f0, 3f0), 1f0),
                     ("powf", (2f0, 10f0), 1024f0))
            for mode in modes, (name, args, expected) in cases
                test_libcall(name, binary[name], args, expected; mode)
            end
        end

        @testset "fma/fmaf" begin
            for (name, T) in (("fma", Float64), ("fmaf", Float32))
                f = ternary[name]
                e = eps(T)
                test_libcall(name, f, (T(1) + e, T(1) - e, T(-1)), -e^2;
                             mode=RoundNearest)
                test_libcall(name, f, (floatmax(T), T(2), -floatmax(T)), floatmax(T);
                             mode=RoundNearest)
                # (1+e)^2 - 1 == 2e + e^2, exactly between 2e and nextfloat(2e)
                two_e = 2 * e
                for (mode, want) in ((RoundUp, nextfloat(two_e)), (RoundDown, two_e),
                                     (RoundToZero, two_e), (RoundNearest, two_e))
                    test_libcall(name, f, (T(1) + e, T(1) + e, T(-1)), want; mode)
                end
                # (1+3e)*(1+e) - 1 == 4e + 3e^2, three quarters of an ulp above 4e
                four_e = 4 * e
                for (mode, want) in ((RoundUp, nextfloat(four_e)), (RoundDown, four_e),
                                     (RoundToZero, four_e), (RoundNearest, nextfloat(four_e)))
                    test_libcall(name, f, (T(1) + 3 * e, T(1) + e, T(-1)), want; mode)
                end
            end
        end
    end
end

# Julia's own libraries must not load openlibm.
@testset "openlibm is not loaded" begin
    script = "using Libdl; print(any(contains(\"openlibm\"), Libdl.dllist()))"
    @test read(`$(Base.julia_cmd()) --startup-file=no -e $script`, String) == "false"
end

# 3-tuple llvmcall((mod, entry, globals), ...) binds external @llvmcall_jl_global_<i>
# declarations in the LLVM module to relocatable Julia object slots.
@testset "3-tuple llvmcall global relocations" begin
    ws = Sys.WORD_SIZE
    al = sizeof(Ptr{Cvoid})

    struct LLVMCallRelocStruct
        x::Int
    end

    const_ref = Ref(42)
    const_bits = (123456, 789)
    const_mi = first(Base.method_instances(+, Tuple{Int, Int}, Base.get_world_counter()))
    const_bnd = convert(Core.Binding, GlobalRef(@__MODULE__, :LLVMCallRelocStruct))

    # Nested Tuple evaluated via static_eval SSA chasing
    f_static_tuple() = llvmcall(("""
        @llvmcall_jl_global_0 = external constant ptr
        define ptr addrspace(10) @entry() {
            %v = load ptr addrspace(10), ptr @llvmcall_jl_global_0
            ret ptr addrspace(10) %v
        }""", "entry", (LLVMCallRelocStruct,)), Any, Tuple{})
    @test f_static_tuple() === LLVMCallRelocStruct

    # Empty Tuple of globals
    f_empty_tuple() = llvmcall(("""
        define i32 @entry() {
            ret i32 7
        }""", "entry", ()), Int32, Tuple{})
    @test f_empty_tuple() === Int32(7)

    # All Julia value categories
    load_ir = """
        @llvmcall_jl_global_0 = external global ptr
        define ptr addrspace(10) @entry() {
            %v = load ptr addrspace(10), ptr @llvmcall_jl_global_0, align $al
            ret ptr addrspace(10) %v
        }"""
    for val in (const_ref, const_bits, 123456789, nothing, true, false, (),
                Int64, Float64, String, LLVMCallRelocStruct, :llvmcall_reloc_sym,
                const_mi, const_bnd)
        ft = @eval () -> llvmcall(($load_ir, "entry", ($(QuoteNode(val)),)), Any, Tuple{})
        @test Base.invokelatest(ft) === val
    end

    # Sparse globals: module only references a subset of the tuple indices, and ignores
    # non-index globals sharing the prefix
    r1, r2, r3 = Ref(10), Ref(20), Ref(30)
    f_sparse = @eval () -> llvmcall(($"""
        @llvmcall_jl_global_1 = external global ptr
        @llvmcall_jl_global_foo = internal global i32 5
        define ptr addrspace(10) @entry() {
            %x = load i32, ptr @llvmcall_jl_global_foo
            %v = load ptr addrspace(10), ptr @llvmcall_jl_global_1, align $al
            ret ptr addrspace(10) %v
        }""", "entry", ($(QuoteNode(r1)), $(QuoteNode(r2)), $(QuoteNode(r3)))), Any, Tuple{})
    @test Base.invokelatest(f_sparse) === r2

    # Multiple globals in one module, duplicate target values, smalltag select,
    # non-inlined internal callee, word-typed slot, and GC safepoint
    f_multi = @eval (c::Bool) -> llvmcall(($"""
        @llvmcall_jl_global_0 = external global ptr
        @llvmcall_jl_global_1 = external global ptr
        @llvmcall_jl_global_2 = external global ptr
        @llvmcall_jl_global_3 = external global ptr
        @llvmcall_jl_global_4 = external global i$ws
        declare void @ijl_gc_collect(i32)
        define internal ptr addrspace(10) @helper(i1 %b) noinline {
            %p = select i1 %b, ptr @llvmcall_jl_global_2, ptr @llvmcall_jl_global_3
            %t = load ptr addrspace(10), ptr %p, align $al
            call void @ijl_gc_collect(i32 0)
            ret ptr addrspace(10) %t
        }
        define ptr addrspace(10) @entry(i8 %c) {
            %b = trunc i8 %c to i1
            %a = load ptr addrspace(10), ptr @llvmcall_jl_global_0, align $al
            %d = load ptr addrspace(10), ptr @llvmcall_jl_global_1, align $al
            %same = icmp eq ptr addrspace(10) %a, %d
            %w = load i$ws, ptr @llvmcall_jl_global_4, align $al
            %w2 = load i$ws, ptr @llvmcall_jl_global_0, align $al
            %wsame = icmp eq i$ws %w, %w2
            %ok = and i1 %same, %wsame
            br i1 %ok, label %good, label %bad
        good:
            %r = call ptr addrspace(10) @helper(i1 %b)
            ret ptr addrspace(10) %r
        bad:
            ret ptr addrspace(10) %a
        }""", "entry", ($(QuoteNode(const_ref)), $(QuoteNode(const_ref)),
                        Int64, LLVMCallRelocStruct, $(QuoteNode(const_ref)))),
        Any, Tuple{Bool}, c)
    @test Base.invokelatest(f_multi, true) === Int64
    @test Base.invokelatest(f_multi, false) === LLVMCallRelocStruct
    @test !isempty(sprint(code_llvm, f_multi, Tuple{Bool}))

    # Two llvmcalls in the same function reusing @llvmcall_jl_global_0 with different
    # values and value types
    load_word_ir = """
        @llvmcall_jl_global_0 = external global i$ws
        define ptr addrspace(10) @entry() {
            %v = load ptr addrspace(10), ptr @llvmcall_jl_global_0, align $al
            ret ptr addrspace(10) %v
        }"""
    f_two_calls = @eval () -> begin
        a = llvmcall(($load_ir, "entry", ($(QuoteNode(r1)),)), Any, Tuple{})
        b = llvmcall(($load_word_ir, "entry", ($(QuoteNode(r2)),)), Any, Tuple{})
        return (a, b)
    end
    @test Base.invokelatest(f_two_calls) === (r1, r2)

    # Unused declared global in IR is accepted and cleanly dropped
    f_unused_gv = @eval () -> llvmcall(("""
        @llvmcall_jl_global_0 = external global ptr
        define i32 @entry() {
            ret i32 11
        }""", "entry", ($(QuoteNode(r1)),)), Int32, Tuple{})
    @test Base.invokelatest(f_unused_gv) === Int32(11)

    # Validation error cases
    bad_cases = Any[
        # wrong tuple length
        @eval(() -> llvmcall(("""define void @entry() { ret void }""",), Cvoid, Tuple{})),
        @eval(() -> llvmcall(("""define void @entry() { ret void }""", "entry", (), ()), Cvoid, Tuple{})),
        # globals not a Tuple
        @eval(() -> llvmcall(($load_ir, "entry", 123), Any, Tuple{})),
        @eval(() -> llvmcall(($load_ir, "entry", $(Any[1])), Any, Tuple{})),
        # index out of range
        @eval(() -> llvmcall(($load_ir, "entry", ()), Any, Tuple{})),
        @eval(() -> llvmcall(($"""
            @llvmcall_jl_global_1 = external global ptr
            define ptr addrspace(10) @entry() {
                %v = load ptr addrspace(10), ptr @llvmcall_jl_global_1, align $al
                ret ptr addrspace(10) %v
            }""", "entry", (1,)), Any, Tuple{})),
        # non-declaration global
        @eval(() -> llvmcall(($"""
            @llvmcall_jl_global_0 = internal global ptr null
            define ptr addrspace(10) @entry() {
                %v = load ptr addrspace(10), ptr @llvmcall_jl_global_0, align $al
                ret ptr addrspace(10) %v
            }""", "entry", (1,)), Any, Tuple{})),
        # thread-local global
        @eval(() -> llvmcall(($"""
            @llvmcall_jl_global_0 = external thread_local global ptr
            define ptr addrspace(10) @entry() {
                %v = load ptr addrspace(10), ptr @llvmcall_jl_global_0, align $al
                ret ptr addrspace(10) %v
            }""", "entry", (1,)), Any, Tuple{})),
        # non-zero address space
        @eval(() -> llvmcall(($"""
            @llvmcall_jl_global_0 = external addrspace(1) global ptr
            define ptr addrspace(10) @entry() {
                %v = load ptr addrspace(10), ptr addrspace(1) @llvmcall_jl_global_0, align $al
                ret ptr addrspace(10) %v
            }""", "entry", (1,)), Any, Tuple{})),
        # non-pointer / non-word type
        @eval(() -> llvmcall(("""
            @llvmcall_jl_global_0 = external global {}
            define void @entry() { ret void }""", "entry", (1,)), Cvoid, Tuple{})),
        @eval(() -> llvmcall(("""
            @llvmcall_jl_global_0 = external global i8
            define void @entry() { ret void }""", "entry", (1,)), Cvoid, Tuple{})),
    ]
    for f in bad_cases
        @test_throws ErrorException Base.invokelatest(f)
    end
end
