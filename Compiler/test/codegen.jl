# This file is a part of Julia. License is MIT: https://julialang.org/license

# tests for codegen and optimizations

using Random
using InteractiveUtils
using InteractiveUtils: code_llvm, code_native
using Libdl
using Test

include("setup_Compiler.jl")

const opt_level = Base.JLOptions().opt_level
const coverage = (Base.JLOptions().code_coverage > 0) || (Base.JLOptions().malloc_log > 0)
const Iptr = sizeof(Int) == 8 ? "i64" : "i32"

const is_debug_build = Base.isdebugbuild()
function libjulia_codegen_name()
    is_debug_build ? "libjulia-codegen-debug" : "libjulia-codegen"
end

# The tests below assume a certain format and safepoint_on_entry=true breaks that.
function get_llvm(@nospecialize(f), @nospecialize(t), raw=true, dump_module=false, optimize=true)
    params = Base.CodegenParams(safepoint_on_entry=false, gcstack_arg = false, debug_info_level=Cint(2))
    d = InteractiveUtils._dump_function(InteractiveUtils.ArgInfo(f, t), false, false, raw, dump_module, :att, optimize, :none, false, "", params)
    sprint(print, d)
end

# Some tests assume calls should be stripped out,
# so strip out the calls to debug intrinsics that
# are not actually materialized as call instructions.
strip_debug_calls(ir) = replace(ir, r"call void @llvm\.dbg\.declare.*\n" => "", r"call void @llvm\.dbg\.value.*\n" => "")

# Inline debug scopes follow CodegenParams, whose default retains them even
# when Julia's internal codegen parameters disable them for image generation.
@inline inner_scope(x) = x + 1
outer_scope(x) = inner_scope(x)
@inline inner_error_scope(x) = x == 0 ? error("stop") : x
outer_error_scope(x) = inner_error_scope(x)
@testset "Inline debug scopes" begin
    @test Base.CodegenParams().debug_info_inline_scopes == 1
    for scopes in (false, true)
        params = Base.CodegenParams(debug_info_level=Cint(1), debug_info_inline_scopes=scopes)
        ir = sprint(io -> code_llvm(io, outer_scope, (Int,); raw=true,
                                   dump_module=true, optimize=false, params))
        @test occursin("inlinedAt:", ir) == scopes
        ir = sprint(io -> code_llvm(io, outer_error_scope, (Int,); debuginfo=:source, params))
        @test occursin("within `outer_error_scope`", ir)
        @test !occursin("within ``", ir)
    end

    # the JIT's own code keeps them only in assert builds or for a debugger
    let cmd = `$(Base.julia_cmd()) --startup-file=no -e 'print(unsafe_load(
                  cglobal(:jl_default_cgparams, Base.CodegenParams)).debug_info_inline_scopes)'`
        asserts = ccall(:jl_is_assertsbuild, Int8, ()) != 0
        no_listener = ("ENABLE_GDBLISTENER" => "0", "ENABLE_JITPROFILING" => "0")
        @test readchomp(addenv(cmd, no_listener...)) == string(Int(asserts))
        @test readchomp(addenv(cmd, "ENABLE_GDBLISTENER" => "1")) == "1"
    end

    # IR consumers retain inline scopes during precompilation, independently of
    # Julia's internal parameters for generating the package image.
    mktempdir() do dir
        write(joinpath(dir, "InlineScopesDefault.jl"), """
            module InlineScopesDefault
            using InteractiveUtils
            const scopes = Base.CodegenParams().debug_info_inline_scopes
            const internal_scopes = unsafe_load(
                cglobal(:jl_default_cgparams, Base.CodegenParams)).debug_info_inline_scopes
            @inline inner_scope(x) = x + 1
            outer_scope(x) = inner_scope(x)
            const has_inline_scopes = occursin("inlinedAt:", sprint(io ->
                code_llvm(io, outer_scope, (Int,); raw=true, dump_module=true, optimize=false,
                          params=Base.CodegenParams(debug_info_level=Cint(1)))))
            end
            """)
        cmd = `$(Base.julia_cmd()) --startup-file=no --compiled-modules=yes --pkgimages=yes
               -e 'using InlineScopesDefault; print((InlineScopesDefault.scopes,
                   InlineScopesDefault.internal_scopes, InlineScopesDefault.has_inline_scopes))'`
        sep = Sys.iswindows() ? ";" : ":"
        env = ("JULIA_DEPOT_PATH" => dir * sep, "JULIA_LOAD_PATH" => dir * sep * "@stdlib")
        asserts = ccall(:jl_is_assertsbuild, Int8, ()) != 0
        @test readchomp(addenv(cmd, env...)) == string((1, Int(asserts), true))
    end
end

# Regression tests for #51658 and #48801.
@testset "ReinterpretArray vectorization" begin
    zigzag_bytes(n) = (n >> one(n)) ⊻ -(n & one(n))
    function zigzag_reinterpret!(a)
        @simd for i in eachindex(a)
            a[i] = zigzag_bytes(a[i])
        end
        nothing
    end
    increment_reinterpret!(a) = (a .+= Int32(1); nothing)
    if !is_debug_build && opt_level >= 2 && !coverage && Sys.ARCH in (:x86_64, :i686, :aarch64)
        for (f, T) in ((zigzag_reinterpret!, Int16), (increment_reinterpret!, Int32))
            ir = get_llvm(f, Tuple{typeof(reinterpret(T, UInt8[]))})
            @test occursin(r"load <[0-9]+ x i(16|32)>", ir)
            @test occursin(r"store <[0-9]+ x i(16|32)>", ir)
        end
        @test occursin(r"store <[0-9]+ x i16>", get_llvm(Base._fill!, Tuple{typeof(reinterpret(Int16, UInt8[])), Int16}))
        @test occursin(r"store <[0-9]+ x i16>", get_llvm(Base._fill!, Tuple{typeof(reinterpret(UInt8, UInt16[])), UInt8}))
    end
end

# LLVM replaces this loop by a scalable vector loop, with a pass that AArch64 adds to the
# pipeline and that does not preserve MemorySSA. The host may lack SVE, and the JIT and the
# first target of an image are limited to its features, so compile a package for a second target.
@testset "vectorized byte comparison with SVE" begin
    if Sys.islinux() && Sys.ARCH === :aarch64 && !coverage && Base.JLOptions().use_pkgimages == 1
        mktempdir() do dir
            write(joinpath(dir, "SVEMismatch.jl"), """
                module SVEMismatch
                function mismatch(a::Ptr{UInt8}, b::Ptr{UInt8}, i::UInt32, n::UInt32)
                    while true
                        i += UInt32(1)
                        i == n && break
                        unsafe_load(a + i) == unsafe_load(b + i) || break
                    end
                    return i
                end
                precompile(mismatch, (Ptr{UInt8}, Ptr{UInt8}, UInt32, UInt32))
                end
                """)
            script = """Base.compilecache(Base.PkgId("SVEMismatch"))"""
            cmd = addenv(`$(Base.julia_cmd()) -O2 --startup-file=no -e $script`,
                         "JULIA_LOAD_PATH" => dir, "JULIA_DEPOT_PATH" => joinpath(dir, "depot"),
                         "JULIA_CPU_TARGET" => "native;native,+sve,clone_all",
                         "JULIA_LLVM_ARGS" => "--print-after=loop-idiom-vectorize --print-module-scope",
                         "JULIA_OBJCACHE" => "0")
            err = IOBuffer()
            @test success(pipeline(cmd; stderr=err))
            @test occursin("<vscale x 16 x i8>", String(take!(err)))
        end
    end
end

# A struct that is passed by reference to a function that throws should only be stored on the
# path that calls it.
@testset "by-reference arguments of throwing calls" begin
    @noinline throw_by_ref(x) = throw(ArgumentError("bad: $x"))
    function check_bits(a::Int, b::Int)
        x = (a, b)
        a < b || throw_by_ref(x)
        return x[2] - x[1]
    end
    function check_with_ptr(a::Int, b::Int, s::String)
        x = (s, a, b)
        a < b || throw_by_ref(x)
        return x[3] - x[2]
    end
    first_of_view(v, i) = first(reinterpret(Int64, @view v[i:i+7]))
    @test check_bits(1, 3) == check_with_ptr(1, 3, "s") == 2
    @test_throws ArgumentError("bad: (3, 1)") check_bits(3, 1)
    @test_throws ArgumentError("bad: (\"s\", 3, 1)") check_with_ptr(3, 1, "s")
    if !is_debug_build && opt_level > 0 && Base.JLOptions().can_inline != 0
        for (f, t) in ((check_bits, Tuple{Int, Int}),
                       (check_with_ptr, Tuple{Int, Int, String}),
                       (first_of_view, Tuple{Vector{UInt8}, Int}))
            blocks = split(get_llvm(f, t), "\n\n")
            hot = filter(!contains("unreachable"), blocks)
            @test 0 < length(hot) < length(blocks)
            @test !any(contains("store $Iptr %\""), hot)
            @test !any(contains("llvm.memcpy"), hot)
        end
    end
end

if !is_debug_build && opt_level > 0
    # Make sure getptls call is removed at IR level with optimization on
    @test !occursin(" call ", strip_debug_calls(get_llvm(identity, Tuple{String})))
end

# LLVM passes wide vectors in different registers depending on the features of the CPU, so on
# x86, where only those of up to 16 bytes are always passed in the same way, use references
if Sys.ARCH in (:x86_64, :i686)
    for (N, T, llvmT) in ((2, Float64, "double"), (4, Float32, "float"), (16, Int8, "i8"),
                          (3, Float64, "double"), (8, Float32, "float"), (32, Int8, "i8"))
        def = only(eachmatch(r"^define .*"m, get_llvm(identity, Tuple{NTuple{N, VecElement{T}}}))).match
        vec = "<$N x $llvmT>"
        if N * sizeof(T) <= 16
            @test occursin(Regex("define .*$vec @julia_identity_\\d+\\($vec "), def)
        else
            @test occursin("sret($vec)", def)
            @test count(vec, def) == 1
        end
    end
end

jl_string_ptr(s::String) = ccall(:jl_string_ptr, Ptr{UInt8}, (Any,), s)
core_sizeof(o) = Core.sizeof(o)
function test_loads_no_call(ir, load_types)
    in_function = false
    load_idx = 1
    for line in eachline(IOBuffer(ir))
        if !in_function
            if startswith(line, "define ")
                in_function = true
            end
            continue
        end
        @test !occursin(" call ", line)
        load_split = split(line, " load ", limit=2)
        if !coverage && length(load_split) >= 2
            @test load_idx <= length(load_types)
            if load_idx <= length(load_types)
                @test startswith(load_split[2], "$(load_types[load_idx]),")
            end
            load_idx += 1
        end
        if startswith(line, "}")
            break
        end
    end
    if !coverage
        @test load_idx == length(load_types) + 1
    end
end

# This function tests if functions are output when compiled if jl_dump_compiles is enabled.
# Have to go through pains with recursive function (eval probably not required) to make sure
# that inlining won't happen. (Tests SnoopCompile.jl's @snoopc.)
function test_jl_dump_compiles()
    mktemp() do tfile, io
        @eval(test_jl_dump_compiles_internal(x) = x)
        ccall(:jl_dump_compiles, Cvoid, (Ptr{Cvoid},), io.handle)
        @eval test_jl_dump_compiles_internal(1)
        ccall(:jl_dump_compiles, Cvoid, (Ptr{Cvoid},), C_NULL)
        close(io)
        tstats = stat(tfile)
        tempty = tstats.size == 0
        @test tempty == false
    end
end

# This function tests if a toplevel thunk is output if jl_dump_compiles is enabled.
# The eval statement creates the toplevel thunk. (Tests SnoopCompile.jl's @snoopc.)
function test_jl_dump_compiles_toplevel_thunks()
    mktemp() do tfile, io
        # Make sure to cause compilation of the eval function
        # before calling it below.
        Core.eval(Main, Any[:(nothing)][1])
        GC.enable(false)  # avoid finalizers to be compiled
        topthunk = Meta.lower(Main, :(for i in 1:10; end))
        ccall(:jl_dump_compiles, Cvoid, (Ptr{Cvoid},), io.handle)
        Core.eval(Main, topthunk)
        ccall(:jl_dump_compiles, Cvoid, (Ptr{Cvoid},), C_NULL)
        close(io)
        GC.enable(true)
        tstats = stat(tfile)
        tempty = tstats.size == 0
        @test tempty == true
    end
end

# This function tests if LLVM optimization info is dumped when enabled (Tests
# SnoopCompile.jl's @snoopl.)
function test_jl_dump_llvm_opt()
    mktemp() do func_file, func_io
        mktemp() do llvm_file, llvm_io
            @eval(test_jl_dump_compiles_internal(x) = x)
            ccall(:jl_dump_emitted_mi_name, Cvoid, (Ptr{Cvoid},), func_io.handle)
            ccall(:jl_dump_llvm_opt, Cvoid, (Ptr{Cvoid},), llvm_io.handle)
            @eval test_jl_dump_compiles_internal(1)
            ccall(:jl_dump_emitted_mi_name, Cvoid, (Ptr{Cvoid},), C_NULL)
            ccall(:jl_dump_llvm_opt, Cvoid, (Ptr{Cvoid},), C_NULL)
            close(func_io)
            close(llvm_io)
            @test stat(func_file).size !== 0
            @test stat(llvm_file).size !== 0
        end
    end
end

if !is_debug_build && opt_level > 0
    # Make sure `jl_string_ptr` is inlined
    @test !occursin(" call ", strip_debug_calls(get_llvm(jl_string_ptr, Tuple{String})))
    # Make sure `Core.sizeof` call is inlined
    s = "aaa"
    @test jl_string_ptr(s) == pointer_from_objref(s) + sizeof(Int)
    # String
    test_loads_no_call(strip_debug_calls(get_llvm(core_sizeof, Tuple{String})), [Iptr])
    # String
    test_loads_no_call(strip_debug_calls(get_llvm(core_sizeof, Tuple{Core.SimpleVector})), [Iptr])
    # Array
    test_loads_no_call(strip_debug_calls(get_llvm(sizeof, Tuple{Vector{Int}})), [Iptr])
    # As long as the eltype is known we don't need to load the elsize, but do need to check isvector
    @test_skip test_loads_no_call(strip_debug_calls(get_llvm(sizeof, Tuple{Array{Any}})), ["atomic volatile $Iptr", "ptr", "ptr", Iptr, Iptr, "ptr",  Iptr])
    # Memory
    test_loads_no_call(strip_debug_calls(get_llvm(core_sizeof, Tuple{Memory{Int}})), [Iptr])
    # As long as the eltype is known we don't need to load the elsize
    test_loads_no_call(strip_debug_calls(get_llvm(core_sizeof, Tuple{Memory{Any}})), [Iptr])
    # Check that we load the elsize and isunion from the typeof layout
    test_loads_no_call(strip_debug_calls(get_llvm(core_sizeof, Tuple{Memory})), [Iptr, "atomic volatile $Iptr", "ptr", "i32", "i16"])
    test_loads_no_call(strip_debug_calls(get_llvm(core_sizeof, Tuple{Memory})), [Iptr, "atomic volatile $Iptr", "ptr", "i32", "i16"])
    # Primitive Type size should be folded to a constant
    test_loads_no_call(strip_debug_calls(get_llvm(core_sizeof, Tuple{Ptr})), String[])

    test_jl_dump_compiles()
    test_jl_dump_compiles_toplevel_thunks()
    test_jl_dump_llvm_opt()
end

# Make sure we will not elide the allocation
@noinline create_ref1() = Ref(1)
function pointer_not_safepoint()
    a = create_ref1()
    unsafe_store!(Ptr{Int}(pointer_from_objref(a)), 3)
    return a[]
end
@test pointer_not_safepoint() == 3

# The current memcmp threshold is 512bytes, make sure this struct has the same size on
# 32bits and 64bits
struct LargeStruct
    x::NTuple{1024,Int8}
    LargeStruct() = new()
end

const large_struct = LargeStruct()
@noinline create_ref_struct() = Ref(large_struct)
function compare_large_struct(a)
    b = create_ref_struct()
    if a[] === b[]
        b[].x[1]
    else
        a[].x[2]
    end
end

mutable struct MutableStruct
    a::Int
    MutableStruct() = new()
end

breakpoint_mutable(a::MutableStruct) = ccall(:jl_breakpoint, Cvoid, (Ref{MutableStruct},), a)

# Allocation with uninitialized field as gcroot
mutable struct BadRefMutableStruct
    x::MutableStruct
    y::MutableStruct
    BadRefMutableStruct(x) = new(x)
end
Base.cconvert(::Type{Ptr{BadRefMutableStruct}}, a::MutableStruct) = BadRefMutableStruct(a)
Base.unsafe_convert(::Type{Ptr{BadRefMutableStruct}}, ar::BadRefMutableStruct) = Ptr{BadRefMutableStruct}(pointer_from_objref(ar.x))

breakpoint_badref(a::MutableStruct) = ccall(:jl_breakpoint, Cvoid, (Ptr{BadRefMutableStruct},), a)

struct PtrStruct
    a::Ptr{Cvoid}
    b::Int
end

mutable struct RealStruct
    a::Float64
    b::Int
end

function Base.cconvert(::Type{Ref{PtrStruct}}, a::RealStruct)
    (a, Ref(PtrStruct(pointer_from_objref(a), a.b)))
end
Base.unsafe_convert(::Type{Ref{PtrStruct}}, at::Tuple) =
    Base.unsafe_convert(Ref{PtrStruct}, at[2])

breakpoint_ptrstruct(a::RealStruct) =
    ccall(:jl_breakpoint, Cvoid, (Ref{PtrStruct},), a)

@noinline r_typeassert(c) = c ? (1,1) : nothing
function f_typeassert(c)
    r_typeassert(c)::Tuple
end
@test !occursin("jl_subtype", get_llvm(f_typeassert, Tuple{Bool}))

if opt_level > 0
    @test !occursin("%gcframe", get_llvm(pointer_not_safepoint, Tuple{}))
    compare_large_struct_ir = get_llvm(compare_large_struct, Tuple{typeof(create_ref_struct())})
    @test occursin("call i32 @memcmp(", compare_large_struct_ir) || occursin("call i32 @bcmp(", compare_large_struct_ir)
    @test !occursin("%gcframe", compare_large_struct_ir)

    @test occursin("jl_gc_small_alloc", get_llvm(MutableStruct, Tuple{}))
    breakpoint_mutable_ir = get_llvm(breakpoint_mutable, Tuple{MutableStruct})
    @test !occursin("%gcframe", breakpoint_mutable_ir)
    @test !occursin("jl_gc_small_alloc", breakpoint_mutable_ir)

    breakpoint_badref_ir = get_llvm(breakpoint_badref, Tuple{MutableStruct})
    @test !occursin("%gcframe", breakpoint_badref_ir)
    @test !occursin("jl_gc_small_alloc", breakpoint_badref_ir)

    breakpoint_ptrstruct_ir = get_llvm(breakpoint_ptrstruct, Tuple{RealStruct})
    @test !occursin("%gcframe", breakpoint_ptrstruct_ir)
    @test !occursin("jl_gc_small_alloc", breakpoint_ptrstruct_ir)
end

function two_breakpoint(a::Float64)
    ccall(:jl_breakpoint, Cvoid, (Ref{Float64},), a)
    ccall(:jl_breakpoint, Cvoid, (Ref{Float64},), a)
end

function load_dummy_ref(x::Int)
    r = Ref{Int}(x)
    GC.@preserve r begin
        unsafe_load(Ptr{Int}(pointer_from_objref(r)))
    end
end

if opt_level > 0
    breakpoint_f64_ir = get_llvm((a)->ccall(:jl_breakpoint, Cvoid, (Ref{Float64},), a),
                                 Tuple{Float64})
    @test !occursin("jl_gc_small_alloc", breakpoint_f64_ir)
    breakpoint_any_ir = get_llvm((a)->ccall(:jl_breakpoint, Cvoid, (Ref{Any},), a),
                                 Tuple{Float64})
    @test occursin("jl_gc_small_alloc", breakpoint_any_ir)
    two_breakpoint_ir = get_llvm(two_breakpoint, Tuple{Float64})
    @test !occursin("jl_gc_small_alloc", two_breakpoint_ir)
    @test occursin("llvm.lifetime.end", two_breakpoint_ir)

    @test load_dummy_ref(1234) === 1234
    load_dummy_ref_ir = get_llvm(load_dummy_ref, Tuple{Int})
    @test !occursin("jl_gc_small_alloc", load_dummy_ref_ir)
    # Hopefully this is reliable enough. LLVM should be able to optimize this to a direct return.
    @test occursin("ret $Iptr %\"x::$(Int)\"", load_dummy_ref_ir)
end

# Issue JuliaLang/julia#22770
let was_gced = false
    @noinline make_tuple(x) = tuple(x)
    @noinline use(x) = ccall(:jl_breakpoint, Cvoid, ())
    @noinline assert_not_gced() = @test !was_gced

    function foo22770()
        b = Ref(2)
        finalizer(x -> was_gced = true, b)
        y = make_tuple(b)
        x = y[1]
        a = Ref(1)
        use(x); use(a); use(y)
        c = Ref(3)
        GC.gc()
        assert_not_gced()
        use(x)
        use(c)
    end
    foo22770()
    GC.gc()
    @test was_gced
end

function egal_svecs()
    a = Core.svec(:a, :b)
    b = Core.svec(:a, :b)
    a === b
end
@test egal_svecs()
@test Core.svec(:a, :b) === Core.svec(:a, :b)

# Broadcasting uses a φ-node for an array that is copied if it can be an alias of the destination. If all values of
# a φ-node have a type that is known without a check, loads from it don't need `julia.objref_slot`. With that, LLVM
# would not see that both arrays are the same in `a .+= 1`, and the loop would not be vectorized.
add_one!(a) = (a .+= 1; nothing)
add_one_reinterpret!(a) = (r = reinterpret(Int32, a); r .+= Int32(1); nothing)
fill_either!(c, a, b) = (v = c ? (a, 1) : (b, 2); for i in eachindex(v[1]); v[1][i] = v[2]; end)
function swap_loop!(a, b, k)
    for i in 1:k
        a[i] = b[i]
        a, b = b, a
    end
end
for (f, T) in ((add_one!, Tuple{Vector{Float64}}), (add_one!, Tuple{Matrix{Int}}), (add_one_reinterpret!, Tuple{Vector{UInt8}}),
               (fill_either!, Tuple{Bool,Vector{Int},Vector{Int}}), (swap_loop!, Tuple{Vector{Int},Vector{Int},Int}))
    @test !occursin("julia.objref_slot", get_llvm(f, T, true, false, false))
end
# The same for a reference in a new struct
either_element!(a, b, c) = (t = (a, b); v = t[c ? 1 : 2]; for i in eachindex(v); v[i] += 1; end)
@test !occursin("julia.objref_slot", get_llvm(either_element!, Tuple{Vector{Int},Vector{Int},Bool}, true, false, false))
# But they need it if the type of one value comes from a check, also if the value comes from an earlier iteration of a
# loop, or is in a struct
function last_checked(r, x)
    for i in 1:3
        y = r[]
        y isa typeof(x) && (x = y)
    end
    return x.x
end
@test occursin("julia.objref_slot", get_llvm(last_checked, Tuple{Base.RefValue{Any},Base.RefValue{String}}, true, false, false))
checked_element(r, x, c) = (y = r[]; t = (y isa typeof(x) ? y : x, x); t[c ? 1 : 2].x)
@test occursin("julia.objref_slot", get_llvm(checked_element, Tuple{Base.RefValue{Any},Base.RefValue{String},Bool}, true, false, false))
# Otherwise, LLVM can load a reference before the check, where the object has a number.
# In a subprocess, because the GC would crash.
let str = """
    mutable struct Num; n::Int; end
    mutable struct Obj; o::Num; end
    function load(f::F, r, x, z, b) where F
        r[] = x # LLVM knows the size of this object
        y = f(r, z)
        GC.gc()
        return b ? y : 1
    end
    r, z = Ref{Any}(), Obj(Num(1))
    phi_pinode(r, z) = (y = r[]; w = y isa Obj ? y : z; w.o)
    @assert load(phi_pinode, r, Num(4096), z, true) === z.o
    phi_struct(r, z) = (y = r[]; t = y isa Obj ? (y, 1) : (z, 2); t[1].o)
    @assert load(phi_struct, r, Num(4096), z, true) === z.o
    phi_nested(r, z) = (y = r[]; t = y isa Obj ? ((y, 1), 1) : ((z, 2), 2); t[2] > 2 && (t = ((z, 3), 3)); t[1][1].o)
    @assert load(phi_nested, r, Num(4096), z, true) === z.o
    new_struct(r, z) = (y = r[]; t = (y isa Obj ? y : z, z); t[z.o.n > 1 ? 1 : 2].o)
    @assert load(new_struct, r, Num(4096), z, true) === z.o
    new_nested(r, z) = (y = r[]; y isa Obj || (y = z); t = ((y, 1), (z, 2)); t[z.o.n > 1 ? 1 : 2][1].o)
    @assert load(new_nested, r, Num(4096), z, true) === z.o
    """
    @test success(`$(Base.julia_cmd()) -O2 --startup-file=no -e $str`)
end

# A φ-node can have a value from a block that is never reached, and that value need not exist
let ci = copy(code_typed(identity, (Vector{Int},))[1][1]), T = Vector{Int}
    ci.code = Any[Core.GotoNode(3), Core.GotoNode(3), Core.PhiNode(Int32[1, 2], Any[Core.Argument(2), Core.SSAValue(10)]), Core.ReturnNode(Core.SSAValue(3))]
    ci.ssavaluetypes, ci.ssaflags, ci.slottypes = Any[Any, Any, T, Any], zeros(UInt32, 4), Any[Tuple{}, T]
    ci.debuginfo, ci.parent = Core.DebugInfo(:none), nothing
    @test Core.OpaqueClosure(ci; rettype=T, sig=Tuple{T}, nargs=1)([1]) == [1]
end

# issue #22582
function issue22582!(a::AbstractArray, b)
    len = length(a)
    if b
        ccall(:jl_array_grow_end, Cvoid, (Any, Csize_t), a, 1)
    end
    return len
end
let c = [1,2,3]
    len1 = length(c)
    len2 = issue22582!(c, true)
    @test len1 == len2
end

# PR #23595
@generated f23595(g, args...) = Expr(:call, :g, Expr(:(...), :args))
x23595 = rand(1).ref
@test f23595(Core.memoryrefget, x23595, :not_atomic, true) == x23595[]

# Issue #22421
@noinline f22421_1(x) = x[] + 1
@noinline f22421_2(x) = x[] + 2
@noinline f22421_3(x, y, z, v) = x[] + y[] + z[] + v
function g22421_1(x, y, b)
    # Most likely generates a branch with phi node
    if b
        z = x
        v = f22421_1(y)
    else
        z = y
        v = f22421_2(x)
    end
    return f22421_3(x, y, z, v)
end
function g22421_2(x, y, b)
    # Most likely generates a select
    return f22421_3(x, y, b ? x : y, 1)
end

struct A24108
    x::Vector{Int}
end
struct B24108
    x::A24108
end
@noinline f24108(x) = length(x)
# Test no gcframe is allocated for `x.x.x` even though `x.x` isn't live at the call site
g24108(x::B24108) = f24108(x.x.x)

@test g22421_1(Ref(1), Ref(2), true) === 7
@test g22421_1(Ref(3), Ref(4), false) === 16
@test g22421_2(Ref(5), Ref(6), true) === 17
@test g22421_2(Ref(7), Ref(8), false) === 24

if opt_level > 0
    @test !occursin("%gcframe",
                    get_llvm(g22421_1, Tuple{Base.RefValue{Int},Base.RefValue{Int},Bool}))
    @test !occursin("%gcframe",
                    get_llvm(g22421_2, Tuple{Base.RefValue{Int},Base.RefValue{Int},Bool}))
    @test !occursin("%gcframe", get_llvm(g24108, Tuple{B24108}))
end

str_22330 = """
Base.convert(::Type{Array{T,n}}, a::Array) where {T<:Number,n} =
             copyto!(Array{T,n}(undef, size(a)), a)

empty(Dict(),  Pair{Union{},Union{}})
"""
mktemp() do f_22330, _
    write(f_22330, str_22330)
    @test success(`$(Base.julia_cmd()) --startup-file=no $f_22330`)
end

# Alias scope
function foo31018!(a, b)
    @Base.Experimental.aliasscope for i in eachindex(a, b)
        a[i] = Base.Experimental.Const(b)[i]
    end
end
io = IOBuffer()
code_llvm(io, foo31018!, Tuple{Vector{Int}, Vector{Int}}, optimize=false, raw=true, dump_module=true)
str = String(take!(io))
@test occursin("alias.scope", str)
@test occursin("aliasscope", str)
@test occursin("noalias", str)

# Issue #63129: inside `@aliasscope`, only loads of `Const` arrays may be assumed not to
# alias the stores in the scope. A recurrence carried through a plain array must be exact.
function fwd63129!(B, a, n)
    for l in axes(B, 1)
        @Base.Experimental.aliasscope begin
            @inbounds for i in 2:n
                B[l, i] -= a[i] * B[l, i-1]
            end
        end
    end
    return B
end
function acc63129!(output, input, n)
    for I in CartesianIndices(output)
        i, j = I.I
        @Base.Experimental.aliasscope begin
            for k in j:n
                output[I] += input[i, k]
            end
        end
    end
    return output
end
let n = 16, B = rand(4, n), a = rand(n)
    Bref = copy(B)
    for l in axes(Bref, 1), i in 2:n
        Bref[l, i] -= a[i] * Bref[l, i-1]
    end
    @test fwd63129!(copy(B), a, n) == Bref
    input = rand(n, n)
    ref = [sum(@view input[i, j:n]) for i in 1:n, j in 1:n]
    @test acc63129!(zeros(n, n), input, n) ≈ ref
end

# Issue #10208 - Unnecessary boxing for calling objectid
struct FooDictHash{T}
    x::T
end

function f_dict_hash_alloc()
    d = Dict{FooDictHash{Int},Int}()
    for i in 1:10000
        d[FooDictHash(i)] = i+1
    end
    d
end

function g_dict_hash_alloc()
    d = Dict{Int,Int}()
    for i in 1:10000
        d[i] = i+1
    end
    d
end
# Warm up
f_dict_hash_alloc(); g_dict_hash_alloc();
# Take the minimum of several runs so that a one-time allocation inside the
# measured call (e.g. lazy compilation of a call target) does not skew the ratio
min_dict_hash_alloc(f) = minimum(@allocated(f()) for _ in 1:3)
@test abs(min_dict_hash_alloc(f_dict_hash_alloc) / min_dict_hash_alloc(g_dict_hash_alloc) - 1) < 0.3

# returning an argument shouldn't alloc a new box
@noinline f33829(x) = (global called33829 = true; x)
g33829() = @allocated Base.inferencebarrier(f33829)(1.1,)
g33829() # warm up
@test (@allocated g33829()) == 0
@test called33829 # make sure there was a global side effect so it's hard for this call to simply be removed
let src = get_llvm(f33829, Tuple{Float64}, true, true)
    @test occursin(r"call [^(]*double @", src)
    @test !occursin(r"call [^(]*\{}", src)
end

# Base.vect prior to PR 41696
function oldvect(X...)
    T = Base.promote_typeof(X...)
    return copyto!(Vector{T}(undef, length(X)), X)
end

let io = IOBuffer()
    # Test for the f(args...) = g(args...) generic codegen optimization
    code_llvm(io, oldvect, Tuple{Vararg{Union{Float64, Int64}}})
    @test !occursin("__apply", String(take!(io)))
end

function f1_30093(r)
    while r[]>0
        try
        finally
        end
    end
end

@test f1_30093(Ref(0)) === nothing

# issue 33590
function f33590(b, x)
    y = b ? nothing : (x[1] + 1,)
    return something(ifelse(b, x, y))
end
@test f33590(true, (3,)) == (3,)
@test f33590(false, (3,)) == (4,)

# ifelse on two values of the same union with references, of which only one is boxed
@noinline ifelse_load(r) = r[]
function ifelse_split_box(c, r, s)
    x = ifelse(c, ifelse_load(r), s[])
    return x isa Tuple{Symbol,Int} && x[1] === (c ? :a : :b)
end
function ifelse_box_split(c, r, s)
    x = ifelse(c, r[], ifelse_load(s))
    return x isa Tuple{Symbol,Int} && x[1] === (c ? :a : :b)
end
let T = Union{Tuple{Symbol,Int},Missing,Nothing}, r = Ref{T}((:a, 1)), s = Ref{T}((:b, 2))
    for c in (true, false)
        @test ifelse_split_box(c, r, s)
        @test ifelse_box_split(c, r, s)
    end
end

# ifelse on a condition that only codegen knows, so that the type index of the result can be a constant
function ifelse_known_cond(x, r)
    y = Ref{Union{Int,String}}(x)[] # a union for inference, but codegen sees that it is `x`
    z = ifelse(y isa Int, 0, r[])
    return z isa Tuple{Symbol,Int} && z[1] === :a
end
@test ifelse_known_cond("", Ref{Union{Tuple{Symbol,Int},Missing,Nothing}}((:a, 1)))

# ifelse on two values of the same isbits union, with a wider result type.
# Assigning y in a closure keeps its inferred type wider than its value's.
function ifelse_union_narrow(c, v)
    y::Union{Int,Float64,Nothing} = nothing
    (() -> y = v[1])()
    return Core.ifelse(c, v[2], y)
end
function ifelse_union_any(c, v)
    y = nothing
    (() -> y = v[1])()
    return Core.ifelse(c, v[2], y)
end
function ifelse_union_large(c, v)
    y::Union{eltype(v),Nothing} = nothing
    (() -> y = v[1])()
    return ifelse(c, v[2], y)
end
let v = Union{Int,Float64}[1, 2.5]
    @test ifelse_union_narrow(true, v) === 2.5
    @test ifelse_union_narrow(false, v) === 1
    @test ifelse_union_any(true, v) === 2.5
    @test ifelse_union_any(false, v) === 1
end
let v = Union{Int8,Int16,Int32,Int64,Float64}[Int8(1), 2.5]
    @test ifelse_union_large(true, v) === 2.5
    @test ifelse_union_large(false, v) === Int8(1)
end

# ifelse on two values whose union types are equal, but not the same object, doesn't box them
ifelse_equal_unions(c, x) = something(Core.ifelse(c, x < 0 ? nothing : 2x, x > 9 ? nothing : 3x), 0.0)
@test !occursin("jl_gc_small_alloc", get_llvm(ifelse_equal_unions, Tuple{Bool,Float64}))
# also if they are only equal after the conversion to the type of the result
ifelse_converted_unions(c, s, t, x) = Core.ifelse(c, x < 0 ? nothing : x > 5 ? s : x > 4 ? 1 : 2x, x > 9 ? nothing : x > 7 ? t : x > 6 ? 2 : 3x) === 6.0
@test !occursin("jl_gc_small_alloc", get_llvm(ifelse_converted_unions, Tuple{Bool,String,AbstractString,Float64}))

# ifelse of two constants of different types that contain references
ifelse_constants(c) = ifelse(c, (:a, 1), (2.0, :b))
@test ifelse_constants(true) === (:a, 1)
@test ifelse_constants(false) === (2.0, :b)

# ifelse with a condition that excludes the type of one of the values from the result type
function ifelse_excluded(x)
    y = Ref{Any}(x)[]
    return ifelse(y isa Float64, y, 0.5), ifelse(!(y isa Float64), 0.5, y),
           ifelse(y isa Float64, y, nothing), ifelse(!(y isa Float64), nothing, y)
end
@test ifelse_excluded(1) === (0.5, 0.5, nothing, nothing)
function ifelse_excluded_string(x) # `y` never is a `String`, but its type includes it
    y = Core.ifelse(x > 0, Ref{Union{Nothing,String}}(nothing)[], x)
    return Core.ifelse(y isa String, y, "default")
end
@test ifelse_excluded_string(1) === "default"

# ifelse with a value that isn't selected and has another type: a split union without data, and a box
function ifelse_no_data(c, r, s)
    x = Core.ifelse(c, r[], s[])
    return Core.ifelse(x isa Int, x, 2)
end
@test ifelse_no_data(true, Ref{Union{Nothing,typeof(sin)}}(nothing), Ref{Union{Int,Function}}(1)) === 2
function ifelse_other_box(r, z)
    x = r[]
    w = ifelse(x isa Tuple{String,Int}, x, z)
    GC.gc()
    return w
end
@test ifelse_other_box(Ref{Any}(4096), ("b", 2)) === ("b", 2)

# issue 29864
const c29864 = VecElement{Union{Int,Nothing}}(2)
@noinline f29864() = c29864
@noinline g29864() = VecElement{Union{Int,Nothing}}(3)
@test f29864().value === 2
@test g29864().value === 3

# LLVM must not load a reference before the check that shows that the object has one there. Each program is
# for another way to get this wrong, see `objref_slot_p11_func` in src/codegen.cpp.
# In a subprocess, because the GC crashed.
let str = """
    mutable struct Num; n::Int; end
    mutable struct Obj; o::Num; end
    mutable struct Two; n::Int; o::Num; end
    mutable struct HasNum; x::Num; end
    mutable struct HasTwo; x::Two; end
    mutable struct HasObj; x::Obj; end
    mutable struct HasVecElement; x::VecElement{Num}; end
    mutable struct Cell; @atomic x::Obj; end
    struct NumObj; n::Int; o::Num; end
    struct ObjNum; o::Num; n::Int; end
    mutable struct Inline{T}; const x::T; end
    function load(f::F, r, x, z, b) where F
        r[] = x # LLVM knows the size of this object
        y = f(r, z)
        GC.gc()
        return b ? y : 1
    end
    r, z, o = Ref{Any}(), Obj(Num(1)), Num(2)
    # two types for one object
    two_types(r, z) = (n = (r[]::Two).n; y = r[]; (y isa Obj ? y.o : z.o, n))
    @assert load(two_types, r, Two(4096, o), z, true) === (z.o, 4096)
    # two types that both have a reference, but in different places
    two_references(r, z) = (x = r[]::Two; t = (x.n, x.o); y = r[]; (y isa Obj ? y.o : z.o, t))
    @assert load(two_references, r, Two(4096, o), z, true) === (z.o, (4096, o))
    # the same for what is loaded from the object
    two_references_inside(r, z) = (x = (r[]::HasTwo).x; t = (x.n, x.o); y = r[]; (y isa HasObj ? y.x.o : z.o, t))
    @assert load(two_references_inside, r, HasTwo(Two(4096, o)), z, true) === (z.o, (4096, o))
    # the same for an array, which starts with a pointer to the data
    two_references_array(r, z) = (t = (r[]::Vector{Num})[1]; y = r[]; (y isa Obj ? y.o : z.o, t))
    @assert load(two_references_array, r, [o], z, true) === (z.o, o)
    # two types for one object in a struct that is stored inline
    inline_struct(r, z) = (n = (r[]::Inline{NumObj}).x.n; y = r[]; (y isa Inline{ObjNum} ? y.x.o : z.x.o, n))
    @assert load(inline_struct, r, Inline(NumObj(4096, o)), Inline(ObjNum(o, 1)), true) === (o, 4096)
    # the reference in `x` is loaded for both types
    second_level(r, z) = (n = (r[]::HasNum).x.n; y = r[]; (y isa HasObj ? y.x.o : z.o, n))
    @assert load(second_level, r, HasNum(Num(4096)), z, true) === (z.o, 4096)
    # LLVM replaces the load of `c.x` by the value that was stored
    function stored_value(r, z)
        n = (r[]::Num).n
        y = r[]
        c = Cell(z)
        y isa Obj && @atomic :monotonic c.x = y
        return (@atomic :monotonic c.x).o, n
    end
    @assert load(stored_value, r, Num(4096), z, true) === (z.o, 4096)
    # a type that only holds after the check, here without a layout
    no_layout(r, z) = (y = r[]; y isa Tuple{Vararg{Num}} ? (@inbounds y[1]) : nothing)
    @assert load(no_layout, r, 4096, z, true) === nothing
    # a `VecElement`, which is only the reference in LLVM
    vec_element(r, z) = (y = r[]; y isa HasVecElement ? y.x : nothing)
    @assert load(vec_element, r, 4096, z, true) === nothing
    # a φ-node
    phi_node(r, z) = (y = r[]; y isa Obj || (y = z); y.o)
    @assert load(phi_node, r, Num(4096), z, true) === z.o
    # `ifelse` with an object of another type that isn't selected
    not_selected(r, z) = (y = r[]; ifelse(y isa Tuple{Num}, y, z))
    @assert load(not_selected, r, 4096, (o,), true) === (o,)
    # the owner of a `Memory` that has none
    function memory_owner(r, z)
        r[] = m = Memory{Int}(undef, 1)
        m[1] = 4096
        GC.gc()
        o = @ccall jl_genericmemory_owner(m::Any)::Any
        GC.gc()
        return z[1] ? (o, 1) : 1
    end
    @assert load(memory_owner, r, 0, (true,), true) === (r[], 1)
    # the conversion of a box to a split union
    to_split_union(r, z) = (u = r[]::Float64; y = r[]; w = y isa Union{Float64,Tuple{Num}} ? y : z; w isa Tuple{Num} ? w[1] : u)
    @assert load(to_split_union, r, 2.0e-320, (o,), true) === 2.0e-320
    """
    # `--check-bounds=yes` would ignore the `@inbounds`, and then LLVM leaves the load where it is
    @test success(`$(Base.julia_cmd()) -O2 --check-bounds=auto --startup-file=no -e $str`)
end

# an element that is loaded in an alias scope
const_element(r) = (v = r[]; v isa Vector{Tuple{String}} ? (Base.Experimental.@aliasscope Base.Experimental.Const(v)[1]) : nothing)
@test occursin("julia.objref_slot.p13", get_llvm(const_element, Tuple{Base.RefValue{Any}}, true, false, false))

# a value with a reference that is in a register, and not in memory
mutable struct AtomicPair; @atomic t::Tuple{String,Int}; end
swap_pair!(a, b) = @atomicswap a.t = @atomic b.t
@test swap_pair!(AtomicPair(("a", 1)), AtomicPair(("b", 2))) === ("a", 1)

# An object whose type is known without a check doesn't need `julia.objref_slot`. With it, LLVM would load
# `c.s` again after each store to `c.n`, and the loop would remain.
mutable struct UnitCounter; s::String; n::Int; end
count_units(c, k) = (for _ in 1:k; c.n += ncodeunits(c.s); end)
if !is_debug_build && opt_level >= 2 && !coverage
    @test !occursin("phi", get_llvm(count_units, Tuple{UnitCounter,Int}, false))
end

# LLVM knows that a store to a field leaves the other fields of the object alone. Otherwise, the loop would remain.
mutable struct UnitCounter2; s::String; n::Int; last::Tuple{String,Int}; end
count_units2(cs, s, k) = (c = cs[1]; for i in 1:k; c.n += ncodeunits(c.s); c.last = (s, i); end)
# The write barrier of another GC can keep the loop
if !is_debug_build && opt_level >= 2 && !coverage && Base.USING_STOCK_GC
    @test !occursin("phi", get_llvm(count_units2, Tuple{Vector{UnitCounter2},String,Int}, false))
end

# Values that go from a field of one object to a field of another one, over a copy on the stack
mutable struct FieldsA; x::NTuple{4,Int}; y::Tuple{String,Int}; z::Tuple{Int,String,Int,Int}; end
mutable struct FieldsB; k::Int; x::NTuple{4,Int}; y::Tuple{String,Int}; z::Tuple{Int,String,Int,Int}; end
function swap_fields!(a, b)
    x, y, z = b.x, b.y, b.z
    b.x, b.y, b.z = a.x, a.y, a.z
    a.x, a.y, a.z = x, y, z
    return a.x, a.y, a.z, b.x, b.y, b.z
end
let v = ((1, 2, 3, 4), ("a", 5), (6, "b", 7, 8)), w = ((9, 10, 11, 12), ("c", 13), (14, "d", 15, 16))
    @test swap_fields!(FieldsA(v...), FieldsB(0, w...)) === (w..., v...)
end

# a union with a larger alignment than any integer in LLVM
struct ConstUnionVec
    a::Int8
    b::Union{Int8,NTuple{8,VecElement{Float32}}}
end
const const_union_vec = ConstUnionVec(1, ntuple(i -> VecElement(Float32(i)), 8))
is_const_union_vec(x) = const_union_vec === x
@test is_const_union_vec(const_union_vec)
@test !is_const_union_vec(ConstUnionVec(1, Int8(2)))

# test sret pointing into a struct containing a tracked pointer
# reduced from TerminalLoggers/ProgressLogging
const _PROGRESS_LOGGING_UUID_NS_test = Base.UUID("1e962757-ea70-431a-b9f6-aadf988dcb7f")
_asuuid_test(id) = Base.uuid5(_PROGRESS_LOGGING_UUID_NS_test, repr(id))
@noinline _handle_progress_test(progress) = progress
function _handle_message_test()
    progress = (_asuuid_test(:id), "name")
    return _handle_progress_test(progress)
end
@test _handle_message_test() isa Tuple{Base.UUID, String}

@testset "#30739" begin
    ifelsetuple(n::Integer, k::Integer, f, g) = ntuple(i -> (i <= k ? f : g), n)
    f(x) = x^2; g(x) = x^3;
    a = [1]; b = [2]
    @test ifelsetuple(5, 3, a, b) == ([1], [1], [1], [2], [2])
end

@testset "#36422" begin
    str_36422 = "using InteractiveUtils; code_llvm(Base.ht_keyindex, (Dict{NTuple{65,Int64},Nothing}, NTuple{65,Int64}))"
    @test success(`$(Base.julia_cmd()) --startup-file=no -e $str_36422`)
end

# the type of a union that has members that are always boxed, but whose value never is,
# in a subprocess because the compiler crashed
let str = """
    mutable struct Fields
        a::Union{Nothing,Missing,String}
        b::Union{Nothing,Missing,Int}
    end
    either(c, x) = Core.ifelse(c, Ref{Union{Nothing,AbstractString}}(nothing)[], x)
    either_typeof(c, x) = typeof(Core.ifelse(c, Ref{Union{Nothing,String}}(nothing)[], x))
    either_fields(c, x) = (s = Fields(nothing, x); typeof(ifelse(c, s.a, s.b)))
    either_isa(c, x) = Core.ifelse(c, Ref{Union{Nothing,AbstractString}}(nothing)[], x) isa AbstractString
    either_egal(c, x) = either(c, x) === either(!c, x)
    either_nfields(c, x) = nfields(either(c, x))
    @assert either_typeof(true, 1) === Nothing && either_typeof(false, 1) === Int
    @assert either_fields(true, 1) === Nothing && either_fields(false, 1) === Int
    @assert !either_isa(true, 1) && !either_isa(false, 1)
    @assert !either_egal(true, 1) && either_egal(true, nothing)
    @assert either_nfields(true, 1 => 2) === 0 && either_nfields(false, 1 => 2) === 2
    """
    @test success(`$(Base.julia_cmd()) --startup-file=no -e $str`)
end

# `===` doesn't need to box such values
either_without_box(c, x) = Core.ifelse(c, Ref{Union{Nothing,String}}(nothing)[], x)
egal_without_box(c, d, x, y) = either_without_box(c, x) === either_without_box(d, y)
@test !occursin("box_int64", get_llvm(egal_without_box, Tuple{Bool,Bool,Int64,Int64}))
@test egal_without_box(false, false, Int64(1), Int64(1)) && egal_without_box(true, true, Int64(1), Int64(2))
@test !egal_without_box(false, false, Int64(1), Int64(2)) && !egal_without_box(true, false, Int64(1), Int64(1))

@noinline g37262(x) = (x ? error("intentional") : (0x1, "v", "1", ".", "2"))
function f37262(x)
    try
        GC.safepoint()
    catch
        GC.safepoint()
    end
    local a
    try
        GC.gc()
        a = g37262(x)
        Base.inferencebarrier(false) && error()
        return a
    catch ex
        GC.gc()
    finally
        @isdefined(a) && Base.donotdelete(a)
        GC.gc()
    end
end
@testset "#37262" begin
    str_opaque = "getelementptr inbounds i8, ptr %.roots.phic, i32 8\n  store volatile ptr null"
    llvmstr = get_llvm(f37262, (Bool,), false, false, false)
    @test contains(llvmstr, str_opaque)
    @test f37262(Base.inferencebarrier(true)) === nothing
end

# issue #37671
let d = Dict((:a,) => 1, (:a, :b) => 2)
    @test d[(:a,)] == 1
    @test d[(:a, :b)] == 2
end

# issue #37880
primitive type Has256Bits 256 end
let x = reinterpret(Has256Bits, [0xfcdac822cac89d82de4f9b3326da8294, 0x6ebac4d5982880ca703c57e37657f1ee])[]
    shifted = [0xeefcdac822cac89d82de4f9b3326da82, 0x006ebac4d5982880ca703c57e37657f1]
    f(x) = Base.lshr_int(x, 0x8)
    @test reinterpret(UInt128, [f(x)]) == shifted
    @test reinterpret(UInt128, [Base.lshr_int(x, 0x8)]) == shifted
    g(x) = Base.ashr_int(x, 0x8)
    @test reinterpret(UInt128, [g(x)]) == shifted
    @test reinterpret(UInt128, [Base.ashr_int(x, 0x8)]) == shifted
    lshifted = [0xdac822cac89d82de4f9b3326da829400, 0xbac4d5982880ca703c57e37657f1eefc]
    h(x) = Base.shl_int(x, 0x8)
    @test reinterpret(UInt128, [h(x)]) == lshifted
    @test reinterpret(UInt128, [Base.shl_int(x, 0x8)]) == lshifted
end

# issue #37872
let f(@nospecialize(x)) = x===Base.ImmutableDict(Int128=>:big)
    @test !f(Dict(Int=>Int))
end

# issue #37974
primitive type UInt24 24 end
let a = Core.Intrinsics.trunc_int(UInt24, 3),
    f(t) = t[2]
    @test f((a, true)) === true
    @test f((a, false)) === false
    @test sizeof(Tuple{UInt24,Bool}) == 8
    @test sizeof(UInt24) == 4 # 3 value bytes rounded up to the 4-byte alignment
    @test sizeof(Union{UInt8,UInt24}) == 4
    @test sizeof(Base.RefValue{Union{UInt8,UInt24}}) == 8
end

# issue #39232
function f39232(a)
    z = Any[]
    for (i, ai) in enumerate(a)
        push!(z, ai)
    end
    return z
end
@test f39232((+, -)) == Any[+, -]

@testset "GC.@preserve" begin
    # main use case
    function f1(cond)
        val = [1]
        GC.@preserve val begin end
        return cond
    end
    @test occursin("llvm.julia.gc_preserve_begin", get_llvm(f1, Tuple{Bool}, true, false, false))

    # stack allocated objects (JuliaLang/julia#34241)
    function f3(cond)
        val = ([1],)
        GC.@preserve val begin end
        return cond
    end
    @test occursin("llvm.julia.gc_preserve_begin", get_llvm(f3, Tuple{Bool}, true, false, false))

    # PhiNode of unions of immutables (JuliaLang/julia#39501)
    function f2(cond)
        val = cond ? 1 : ""
        GC.@preserve val begin end
        return cond
    end
    @test occursin("llvm.julia.gc_preserve_begin", get_llvm(f2, Tuple{Bool}, true, false, false))
    # make sure the fix for the above doesn't regress #34241
    function f4(cond)
        val = cond ? ([1],) : ([1f0],)
        GC.@preserve val begin end
        return cond
    end
    @test occursin("llvm.julia.gc_preserve_begin", get_llvm(f4, Tuple{Bool}, true, false, false))

    # unions of ghosts have nothing to preserve, from a PhiNode or a return value (#63482)
    function f5(cond)
        val = cond ? nothing : missing
        GC.@preserve val begin end
        return cond
    end
    @test f5(true)
    @test !occursin("llvm.julia.gc_preserve_begin", get_llvm(f5, Tuple{Bool}, true, false, false))
    @noinline f6_ghosts(cond) = cond ? nothing : missing
    function f6(cond)
        val = f6_ghosts(cond)
        GC.@preserve val begin end
        return cond
    end
    @test f6(true)
    @test !occursin("llvm.julia.gc_preserve_begin", get_llvm(f6, Tuple{Bool}, true, false, false))

    # nor do pointer-free values, whether in a stack slot or passed by reference
    function f7(r)
        val = r[]
        GC.@preserve val begin end
        return val
    end
    @test f7(Ref(1+2im)) == 1+2im
    @test !occursin("llvm.julia.gc_preserve_begin", get_llvm(f7, Tuple{Base.RefValue{Complex{Int}}}, true, false, false))
    function f8(val)
        GC.@preserve val begin end
        return val
    end
    @test !occursin("llvm.julia.gc_preserve_begin", get_llvm(f8, Tuple{Some{Int}}, true, false, false))
    # nor the stack slot of a split union whose unboxed members are pointer-free: only its box
    function f9(i, s)
        val = i == 0 ? s : i
        GC.@preserve val begin end
        return i
    end
    @test f9(1, "s") == 1
    @test occursin(r"gc_preserve_begin\(ptr addrspace\(10\) %[^,()]+\)", get_llvm(f9, Tuple{Int, String}, true, false, false))
end

# GC.@preserve of a split union roots the references of its unboxed form,
# whose box pointer is NULL at runtime
mutable struct PreservedObj
    x::Int
end
struct PreservedFields
    o::PreservedObj
    k::Int
end
const preserved_weakref = Ref{WeakRef}()
@noinline function preserved_obj(i)
    o = PreservedObj(i)
    preserved_weakref[] = WeakRef(o)
    return o
end
@noinline function preserve_union_phi(i, s)
    u = i == 0 ? s : PreservedFields(preserved_obj(i), i) # ::Union{String, PreservedFields}
    GC.@preserve u begin
        GC.gc()
        freed = preserved_weakref[].value === nothing
    end
    return freed
end
@test !preserve_union_phi(Base.inferencebarrier(1)::Int, "s")

# On a path that leaves a region without completing its body, LLVM can merge the calls of two
# regions, or duplicate the start of the region without the calls
@noinline function preserved_freed(p::Ptr{Cvoid})
    GC.gc()
    return preserved_weakref[].value === nothing
end
@noinline preserved_throw(p) = throw(preserved_freed(p))
@noinline preserved_throw(p, x) = throw(preserved_freed(p))
@noinline preserved_maybe_throw(p) = (Base.inferencebarrier(true) && preserved_throw(p); nothing)
@noinline preserved_other(x) = Base.donotdelete(x)
@noinline preserved_new(i) = PreservedObj(i)
@testset "leaving a GC.@preserve region early" begin
    # two regions that end with the same call
    @noinline function merged(c)
        if c
            x = preserved_obj(1)
            GC.@preserve x return preserved_freed(pointer_from_objref(x))
        else
            y = preserved_obj(2)
            GC.@preserve y return preserved_freed(pointer_from_objref(y))
        end
    end
    # inlined, they end with a jump instead of a `return`
    @noinline merged_inlined(c) = !(@inline merged(c))
    @test !merged(true)
    @test merged_inlined(true)

    # loop unrolling duplicates the start of the region
    @noinline function unrolled(leave::F, k) where {F}
        for i in 1:3
            x = preserved_obj(i)
            GC.@preserve x begin
                i == k || continue
                leave(pointer_from_objref(x))
            end
        end
    end
    # LLVM doesn't know that this call doesn't return
    @inline throw_dynamic(p) = preserved_throw(p, Base.inferencebarrier(1))
    # this one already has a value to keep alive
    @inline throw_ccall(p) = ccall(@cfunction(preserved_throw, Union{}, (Ptr{Cvoid},)),
                                   Union{}, (Ptr{Cvoid},), Ref(preserved_obj(4)))
    for leave in (preserved_throw, throw_dynamic, throw_ccall)
        @test !(try; unrolled(leave, 2); catch freed; freed; end)
    end

    # SimplifyCFG duplicates the block in front of an endless loop, after the loop passes changed it
    @noinline function endless(c, k)
        obj = preserved_obj(1)
        p = pointer_from_objref(obj)
        x = Ref(obj)
        q = c ? (preserved_other(1); true) : k == 3
        GC.@preserve x while true
            q && preserved_other(preserved_new(2))
            preserved_maybe_throw(p)
        end
    end
    @test !(try; endless(true, 3); catch freed; freed; end)

    # after the `break`, only the region of `y` still needs a use
    function nested(x, y)
        GC.@preserve x while true
            GC.@preserve y break
        end
    end
    @test count(r"gc_preserve_begin\(ptr addrspace\(10\) %[^,()]+\)",
                get_llvm(nested, Tuple{PreservedObj, PreservedObj}, true, false, false)) == 3
end

@testset "GC.@preserve region that ends only on some paths" begin
    @noinline function count_until(x)
        n = 0
        while n < 2
            buf = read(IOBuffer("abc"))
            GC.@preserve buf begin
                unsafe_load(pointer(buf)) == x && break
            end
            n += 1
            GC.gc()
        end
        GC.gc() # the `break` leads here, but the last `buf` may be freed already
        return n
    end
    @test count_until(0x00) == 2

    # LLVM copies the end of the region into both branches
    @noinline function every_exit_ends(c)
        x = preserved_obj(1)
        p = pointer_from_objref(x)
        GC.@preserve x (c && preserved_other(p))
        c && GC.gc()
        return preserved_freed(p)
    end
    @test every_exit_ends(false)

    # LLVM leaves the loop from inside of the region
    @noinline function exit_in_region(codes)
        x = preserved_obj(1)
        p = pointer_from_objref(x)
        freed = false
        for code in codes
            ok = GC.@preserve x begin
                code == 0 || (freed = preserved_freed(p))
                code == 0
            end
            ok || break
        end
        return freed
    end
    @test !exit_in_region([0, 0, 5])

    # JuliaLICM removes the end of a region in an endless loop. Then LLVM must not copy its start
    @noinline function no_exit_after_region(c, k)
        x = preserved_obj(1)
        p = pointer_from_objref(x)
        q = c ? (preserved_other(1); true) : k == 3
        while true
            q && preserved_other(preserved_new(2))
            GC.@preserve x preserved_maybe_throw(p)
        end
    end
    @test !(try; no_exit_after_region(true, 3); catch freed; freed; end)

    # The same if LLVM finds out that a loop in the region never exits, and removes the end
    @noinline function endless_loop_in_region(c, n::UInt)
        x = preserved_obj(1)
        p = pointer_from_objref(x)
        c = c || preserved_freed(p)
        GC.@preserve x begin
            c && @goto second # so that the loop has two entries
            @label first
            preserved_other(1)
            @label second
            preserved_maybe_throw(p)
            n >= 0 && @goto first
        end
    end
    @test !(try; endless_loop_in_region(true, UInt(1)); catch freed; freed; end)
end

# A reference copied out of a boxed immutable must be rooted from the box, also if LLVM can
# take it from an earlier copy that was made before a safepoint
struct SmallFields # as large as an Int64 on 32-bit
    o::PreservedObj
    k::Int32
end
struct Wrapped{T}
    x::T
end
@noinline wrapped_obj(::Type{PreservedObj}) = Ref{Any}(Wrapped(Wrapped(Wrapped(preserved_obj(1)))))
@noinline wrapped_obj(::Type{SmallFields}) = Ref{Any}(Wrapped(Wrapped(Wrapped(SmallFields(preserved_obj(1), 2)))))
@noinline take_wrapped!(r::Ref{Any}) = (x = r[]; r[] = nothing; x)
@noinline wrapped_freed() = (GC.gc(); preserved_weakref[].value === nothing)
@noinline function copy_boxed_reference(::Type{T}) where {T}
    r = wrapped_obj(T)
    outer = take_wrapped!(r)::Wrapped{Wrapped{Wrapped{T}}}
    middle = (Base.inferencebarrier(Ref{Any}(outer.x))::Base.RefValue{Any})[]::Wrapped{Wrapped{T}}
    freed = wrapped_freed()
    Base.donotdelete(Base.inferencebarrier(Ref{Any}(middle.x)))
    return freed
end
@test !copy_boxed_reference(PreservedObj)
@test !copy_boxed_reference(SmallFields)
# The reference is only there if the type check succeeds, so its load has to stay behind the check
box_checked_field(r) = (x = r[]; x isa Wrapped{Wrapped{PreservedObj}} ? Base.inferencebarrier(x.x) : nothing)
@test occursin("julia.objref_slot", get_llvm(box_checked_field, Tuple{Base.RefValue{Any}}, true, false, false))

# issue #32843
function f32843(vals0, v)
    (length(vals0) > 1) && (vals = v[1])
    (length(vals0) == 1 && vals0[1]==1) && (vals = 1:2)
    vals
end
@test_throws UndefVarError f32843([6], Vector[[1]])

# issue #40855, struct constants with union fields
@enum T40855 X40855
struct A40855
    d::Union{Nothing, T40855}
    b::Union{Nothing, Int}
end
g() = string(A40855(X40855, 1))
let mod_prefix = (@__MODULE__) == Core.Main ? "" : "$(@__MODULE__)."
    @test g() == "$(mod_prefix)A40855($(mod_prefix)X40855, 1)"
end

# issue #40612
f40612(a, b) = a|b === a|b
g40612(a, b) = a[]|a[] === b[]|b[]
@test f40612(true, missing)
@test !g40612(Union{Bool,Missing}[missing], Union{Bool,Missing}[true])
@test !g40612(Union{Bool,Missing}[false], Union{Bool,Missing}[true])
@test g40612(Union{Bool,Missing}[missing], Union{Bool,Missing}[missing])
@test g40612(Union{Bool,Missing}[true], Union{Bool,Missing}[true])
@test g40612(Union{Bool,Missing}[false], Union{Bool,Missing}[false])

# issue #41438
struct A41438{T}
    x::Ptr{T}
end
struct B41438{T}
    x::T
end
f41438(y) = y[].x
@test A41438.body.layout != C_NULL
@test B41438.body.layout === C_NULL
@test f41438(Ref{A41438}(A41438(C_NULL))) === C_NULL
@test f41438(Ref{B41438}(B41438(C_NULL))) === C_NULL

const S41438 = Pair{Any, Ptr{T}} where T
g41438() = Array{S41438,1}(undef,1)[1].first
get_llvm(g41438, ()); # cause allocation of layout
@test S41438.body.layout != C_NULL
@test !Base.datatype_pointerfree(S41438.body)
@test S41438{Int}.layout != C_NULL
@test !Base.datatype_pointerfree(S41438{Int})


# issue #43303
struct A43303{T}
    x::Pair{Ptr{T},Ptr{T}}
end
@test A43303.body.layout != C_NULL
@test isbitstype(A43303{Int})
@test A43303.body.types[1].layout != C_NULL

# issue #41157
f41157(a, b) = a[1] = b[1]
@test_throws BoundsError f41157(Tuple{Int}[], (NTuple{N,Union{}} where N)[])

# issue #41096
struct Modulate41096{M<:Union{Function, Val{true}, Val{false}}, id}
    modulate::M
    Modulate41096(id::Symbol, modulate::Function) = new{typeof(modulate), id}(modulate)
    Modulate41096(id::Symbol, modulate::Bool=true) = new{Val{modulate}, id}(modulate|>Val)
end
@inline ismodulatable41096(modulate::Modulate41096) = ismodulatable41096(typeof(modulate))
@inline ismodulatable41096(::Type{<:Modulate41096{Val{B}}}) where B = B
@inline ismodulatable41096(::Type{<:Modulate41096{<:Function}}) = true

mutable struct Term41096{I, M<:Modulate41096}
    modulate::M
    Term41096{I}(modulate::Modulate41096) where I = new{I, typeof(modulate)}(modulate)
end
@inline ismodulatable41096(term::Term41096) = ismodulatable41096(typeof(term))
@inline ismodulatable41096(::Type{<:Term41096{I, M} where I}) where M = ismodulatable41096(M)

function newexpand41096(gen, name::Symbol)
    flag = ismodulatable41096(getfield(gen, name))
    if flag
        return true
    else
        return false
    end
end

t41096 = Term41096{:t}(Modulate41096(:t, false))
μ41096 = Term41096{:μ}(Modulate41096(:μ, false))
U41096 = Term41096{:U}(Modulate41096(:U, false))

@test !newexpand41096((t=t41096, μ=μ41096, U=U41096), :U)


# test that we can start julia with libjulia-codegen removed; PR #41936
mktempdir() do pfx
    cp(dirname(Sys.BINDIR), pfx; force=true)
    libpath = relpath(dirname(dlpath(libjulia_codegen_name())), dirname(Sys.BINDIR))
    libs_deleted = 0
    libfiles = filter(f -> startswith(f, "libjulia-codegen"), readdir(joinpath(pfx, libpath)))
    for f in libfiles
        rm(joinpath(pfx, libpath, f); force=true, recursive=true)
        libs_deleted += 1
    end
    @test libs_deleted > 0
    @test readchomp(`$pfx/bin/$(Base.julia_exename()) --startup-file=no -e 'print("no codegen!\n")'`) == "no codegen!"

    # PR #47343
    libs_emptied = 0
    for f in libfiles
        touch(joinpath(pfx, libpath, f))
        libs_emptied += 1
    end

    errfile = joinpath(pfx, "stderr.txt")
    @test libs_emptied > 0
    @test_throws ProcessFailedException run(pipeline(`$pfx/bin/$(Base.julia_exename()) -e 'print("This should fail!\n")'`; stderr=errfile))
    @test contains(readline(errfile), "ERROR: Unable to load dependent library")
end

# issue #42645
mutable struct A42645{T}
    x::Bool
    function A42645(a::Vector{T}) where T
        r = new{T}()
        r.x = false
        return r
    end
end
mutable struct B42645{T}
    y::A42645{T}
end
x42645 = 1
function f42645()
    res = B42645(A42645([x42645]))
    res.y = A42645([x42645])
    res.y.x = true
    res
end
@test ((f42645()::B42645).y::A42645{Int}).x

struct A44921{T}
    x::T
end
function f44921(a)
    if a === :x
        A44921(_f) # _f purposefully undefined
    elseif a === :p
        g44921(a)
    end
end
function g44921(a)
    if !@isdefined _f # just needs to be some non constprop-able condition
        A44921(())
    end
end
@test f44921(:p) isa A44921

# issue #43123
@noinline cmp43123(a::Some, b::Some) = something(a) === something(b)
@noinline cmp43123(a, b) = a[] === b[]
@test cmp43123(Some{Function}(+), Some{Union{typeof(+), typeof(-)}}(+))
@test !cmp43123(Some{Function}(+), Some{Union{typeof(+), typeof(-)}}(-))
@test cmp43123(Ref{Function}(+), Ref{Union{typeof(+), typeof(-)}}(+))
@test !cmp43123(Ref{Function}(+), Ref{Union{typeof(+), typeof(-)}}(-))
@test cmp43123(Function[+], Union{typeof(+), typeof(-)}[+])
@test !cmp43123(Function[+], Union{typeof(+), typeof(-)}[-])

# Test that donotdelete survives through to LLVM time
f_donotdelete_input(x) = Base.donotdelete(x+1)
f_donotdelete_const() = Base.donotdelete(1+1)
@test occursin("call void (...) @jl_f_donotdelete(i64", get_llvm(f_donotdelete_input, Tuple{Int64}, true, false, false))
@test occursin("call void (...) @jl_f_donotdelete()", get_llvm(f_donotdelete_const, Tuple{}, true, false, false))

# Test 45476 fixes
struct MaybeTuple45476
    val::Union{Nothing, Tuple{Float32}}
end

@test MaybeTuple45476((0,)).val[1] == 0f0

# Test int paths for getfield/isdefined
f_getfield_nospecialize(@nospecialize(x)) = getfield(x, 1)
f_isdefined_nospecialize(@nospecialize(x)) = isdefined(x, 1)

@test !occursin("jl_box_int", get_llvm(f_getfield_nospecialize, Tuple{Any}, true, false, false))
@test !occursin("jl_box_int", get_llvm(f_isdefined_nospecialize, Tuple{Any}, true, false, false))

# Test codegen for isa(::Any, Type)
f_isa_type(@nospecialize(x)) = isa(x, Type)
@test !occursin("jl_isa", get_llvm(f_isa_type, Tuple{Any}, true, false, false))

# Test codegen for isa(::Any, AnyType)
f_isa_anytype(@nospecialize(x)) = isa(x, Core.AnyType)
@test !occursin("jl_subtype", get_llvm(f_isa_anytype, Tuple{Any}, true, false, false))

# the intersection with `Tuple{DataType,Int}` is this type itself, although it isn't a subtype
const PairOfType = Tuple{Type{T},T} where T
f_typeassert_pair(x) = x::PairOfType
@test_throws TypeError f_typeassert_pair((String, 1))

# Issue #47247
f47247(a::Ref{Int}, b::Nothing) = setfield!(a, :x, b)
@test_throws TypeError f47247(Ref(5), nothing)

f48085(@nospecialize x...) = length(x)
@test Compiler.get_compileable_sig(which(f48085, (Vararg{Any},)), Tuple{typeof(f48085), Vararg{Int}}, Core.svec()) === nothing
@test Compiler.get_compileable_sig(which(f48085, (Vararg{Any},)), Tuple{typeof(f48085), Int, Vararg{Int}}, Core.svec()) === Tuple{typeof(f48085), Any, Vararg{Any}}

# Make sure that the bounds check is elided in tuple iteration
@test !occursin("call void @", strip_debug_calls(get_llvm(iterate, Tuple{NTuple{4, Float64}, Int})))

# issue #34459
function f34459(args...)
    Base.pointerset(args[1], 1, 1, 1)
    return
end
# only the egality type `TypeEgal{Int}` is a ghost that codegen can elide (#61323)
@test !occursin("jl_f_tuple", get_llvm(f34459, Tuple{Ptr{Int}, Core.TypeEgal{Int}}, true, false, false))

# splatting varargs next to other arguments costs the same however many arguments are splatted
const splat_count = Ref(0)
@noinline splat_set(args...) = (splat_count[] = length(args); nothing)
splat_lead(V...) = splat_set(0, V...)
splat_trail(V...) = splat_set(V..., 0)
splat_middle(V...) = splat_set(0, V..., 0)
splat_twice(V...) = splat_set(V..., V...)
splat_req(x, V...) = splat_set(x, V..., x)
splat_call(f, xs) = f(xs...)
splat_allocs(f, xs) = (splat_call(f, xs); @allocated splat_call(f, xs))
@testset "splat varargs next to other arguments: $f" for f in (splat_lead, splat_trail, splat_middle, splat_twice, splat_req)
    @test splat_allocs(f, fill([1], 10)) == splat_allocs(f, fill([1], 200))
end

# issue #48394: incorrectly-inferred getproperty shouldn't introduce invalid cgval_t
#               when dealing with unions of ghost values
struct X48394
    x::Nothing
    y::Bool
end
struct Y48394
    x::Nothing
    z::Missing
end
function F48394(a, b, i)
    c = i ? a : b
    c.y
end
@test F48394(X48394(nothing,true), Y48394(nothing, missing), true)
@test occursin("llvm.trap", get_llvm(F48394, Tuple{X48394, Y48394, Bool}))

# issue 48917, hoisting load to above the parent
f48917(x, w) = (y = (a=1, b=x); z = (; a=(a=(1, w), b=(3, y))))
@test f48917(1,2) == (a = (a = (1, 2), b = (3, (a = 1, b = 1))),)
# the result of the store is the stored tuple, but it is used more often
mutable struct AtomicTriple; @atomic t::NTuple{3,Int}; end
function store_and_use_twice(a, x)
    t = @atomic a.t = (x, 2, 3)
    return (t, x), t
end
@test store_and_use_twice(AtomicTriple((0, 0, 0)), 1) === (((1, 2, 3), 1), (1, 2, 3))

# https://github.com/JuliaLang/julia/issues/50317 getproperty allocation on struct with 1 field
struct Wrapper50317
    lock::ReentrantLock
end
const MONITOR50317 = Wrapper50317(ReentrantLock())
issue50317() = @noinline MONITOR50317.lock
issue50317()
let res = @timed issue50317()
    @test res.bytes == 0
    return res # must return otherwise the compiler may eliminate the result entirely
end
struct Wrapper50317_2
    lock::ReentrantLock
    fun::Vector{Int}
end
const MONITOR50317_2 = Wrapper50317_2(ReentrantLock(),[1])
issue50317_2() = @noinline MONITOR50317.lock
issue50317_2()
let res = @timed issue50317_2()
    @test res.bytes == 0
    return res
end
const a50317 = (b=3,)
let res = @timed a50317[:b]
    @test res.bytes == 0
    return res
end

# the scope of a `try` block is a use of `s`: another use must not take over its memory
@noinline current_scope_noinline() = Core.current_scope()
@eval function scope_used_twice(x)
    s = (x, 2, 3)
    t = (s, x)
    return t, $(Expr(:tryfinally, :(current_scope_noinline()), nothing, :s))
end
@test scope_used_twice(1) === (((1, 2, 3), 1), (1, 2, 3))
module UninferredScope # and a variable that is only used there needs a value
import ..current_scope_noinline
Base.Experimental.@compiler_options infer=false
@eval f(x) = (s = Ref(x); $(Expr(:tryfinally, :(current_scope_noinline()), nothing, :s)))
@eval assigned_in_try(x) = let s = Ref(0) # the `catch` block must see the last value
    try
        s = Ref(x)
        error()
    catch
        $(Expr(:tryfinally, :(current_scope_noinline()), nothing, :s))
    end
end
end
@test UninferredScope.f(3)[] === 3
@test UninferredScope.assigned_in_try(3)[] === 3

# https://github.com/JuliaLang/julia/issues/50964
@noinline bar50964(x::Core.Const) = Base.inferencebarrier(1)
@noinline bar50964(x::DataType) = Base.inferencebarrier(2)
foo50964(x) = bar50964(Base.inferencebarrier(Core.Const(x)))
foo50964(1) # Shouldn't assert!

# https://github.com/JuliaLang/julia/issues/51233
obj51233 = (1,)
@test_throws FieldError obj51233.x

# Very specific test for multiversioning
if Sys.ARCH === :x86_64
    foo52079() = Core.Intrinsics.have_fma(Float64)
    if foo52079() == true
        let io = IOBuffer()
            code_native(io,Base.Math.exp_impl,(Float64,Float64,Val{:ℯ}), dump_module=false)
            str = String(take!(io))
            @test !occursin("fma_emulated", str)
            @test occursin("vfmadd", str)
        end
    end
end

#Check if we aren't emitting the store with the wrong TBAA metadata

foo54166(x,i,y) = x[i] = y
let io = IOBuffer()
    code_llvm(io,foo54166, (Vector{Union{Missing,Int}}, Int, Int), dump_module=true, raw=true)
    str = String(take!(io))
    @test !occursin("jtbaa_unionselbyte", str)
    @test occursin("jtbaa_memoryselbyte", str)
end

ex54166 = Union{Missing, Int64}[missing -2; missing -2];
dims54166 = (1,2)
@test (minimum(ex54166; dims=dims54166)[1] === missing)

bar54599() = Base.inferencebarrier(true) ? (Base.PkgId(Main),1) : nothing

function foo54599()
    pkginfo = @noinline bar54599()
    pkgid = pkginfo !== nothing ? pkginfo[1] : nothing
    @noinline println(devnull, pkgid)
    pkgid.uuid !== nothing ? pkgid.uuid : false
end

#this function used to crash allocopt due to a no predecessors bug
barnopreds() = Base.inferencebarrier(true) ? (Base.PkgId(Test),1) : nothing
function foonopreds()
    pkginfo = @noinline barnopreds()
    pkgid = pkginfo !== nothing ? pkginfo[1] : nothing
    pkgid.uuid !== nothing ? pkgid.uuid : false
end
@test foonopreds() !== nothing

# issue 55396
struct Incomplete55396
  x::Tuple{Int}
  y::Int
  @noinline Incomplete55396(x::Int) = new((x,))
end
let x = Incomplete55396(55396)
    @test x.x === (55396,)
end

# Core.getptls() special handling
@test !occursin("call ptr @jlplt", get_llvm(Core.getptls, Tuple{})) #It should lower to a direct load of the ptls and not a ccall

# issue 55208
@noinline function f55208(x, i)
    z = (i == 0 ? x[1] : x[i])
    return z isa Core.TypeofBottom
end
@test f55208((Union{}, 5, 6, 7), 0)

@noinline function g55208(x, i)
    z = (i == 0 ? x[1] : x[i])
    typeof(z)
end
@test g55208((Union{}, true, true), 0) === typeof(Union{})

@test string((Core.Union{}, true, true, true)) == "(Union{}, true, true, true)"

# Issue #55558
for (T, StructName) in ((Int128, :Issue55558), (UInt128, :UIssue55558))
    @eval begin
        struct $(StructName)
            a::$(T)
            b::Int64
            c::$(T)
        end
        local broken_i128 = Base.BinaryPlatforms.arch(Base.BinaryPlatforms.HostPlatform()) == "powerpc64le"
        @test fieldoffset($(StructName), 2) == 16
        @test fieldoffset($(StructName), 3) == 32 broken=broken_i128
        @test sizeof($(StructName)) == 48 broken=broken_i128
    end
end

# Issue #42326
primitive type PadAfter64_42326 448 end
mutable struct CheckPadAfter64_42326
    a::UInt64
    pad::PadAfter64_42326
    b::UInt64
end
@test fieldoffset(CheckPadAfter64_42326, 3) == 80
@test sizeof(CheckPadAfter64_42326) == 96

@noinline Base.@nospecializeinfer f55768(@nospecialize z::UnionAll) = z === Vector
@test f55768(Vector)
@test f55768(Vector{T} where T)
@test !f55768(Vector{S} where S)

# test that values get rooted correctly over throw
for a in ((@noinline Ref{Int}(2)),
          (@noinline Ref{Int}(3)),
          5,
          (@noinline Ref{Int}(4)),
          6)
    @test a[] != 0
    try
        b = (@noinline Ref{Int}(5),
             @noinline Ref{Int}(6),
             @noinline Ref{Int}(7),
             @noinline Ref{Int}(8),
             @noinline Ref{Int}(9),
             @noinline Ref{Int}(10),
             @noinline Ref{Int}(11))
        GC.gc(true)
        GC.@preserve b throw(a)
    catch ex
        @test ex === a
    end
end

# Make sure that code that has unbound sparams works
#https://github.com/JuliaLang/julia/issues/56739

@test_warn r"declares type variable T but does not use it" @eval f56739(a) where {T} = a

@test f56739(1) == 1
g56739(x) = @noinline f56739(x)
@test g56739(1) == 1

struct Vec56937 x::NTuple{8, VecElement{Int}} end

x56937 = Ref(Vec56937(ntuple(_->VecElement(1),8)))
@test x56937[].x[1] == VecElement{Int}(1) # shouldn't crash

# issue #56996
let
   ()->() # trigger various heuristics
   Base.Experimental.@force_compile
   default_rng_orig = [] # make a value in a Slot
   try
       # overwrite the gc-slots in the exception branch
       throw(ErrorException("This test is supposed to throw an error"))
   catch ex
       # destroy any values that aren't referenced
       GC.gc()
       # make sure that default_rng_orig value is still valid
       @noinline copy!([], default_rng_orig)
   end
   nothing
end

# The right side of an assignment to a variable can read its value from before an exception
module UninferredSlotReads
    Base.Experimental.@compiler_options infer=false
    function isdefined_in_catch()
        local x
        try
            x = 1
            error()
        catch
            x = @isdefined(x)
            return x
        end
    end
end
@test UninferredSlotReads.isdefined_in_catch()

# Test that turning an implicit import into an explicit one doesn't pessimize codegen
module TurnedIntoExplicit
    using Test
    import ..get_llvm

    module ReExportBitCast
        export bitcast
        import Base: bitcast
    end
    using .ReExportBitCast

    f(x::UInt) = bitcast(Float64, x)

    @test !occursin("jl_apply_generic", get_llvm(f, Tuple{UInt}))

    import Base: bitcast

    @test !occursin("jl_apply_generic", get_llvm(f, Tuple{UInt}))
end

# Test codegen for `isdefinedglobal` of constant (#57872)
const x57872 = "Hello"
f57872() = (Core.isdefinedglobal(@__MODULE__, Base.compilerbarrier(:const, :x57872)), x57872) # Extra globalref here to force world age bounds
@test f57872() == (true, "Hello")

@noinline f_mutateany(@nospecialize x) = x[] = 1
g_mutateany() = (y = Ref(0); f_mutateany(y); y[])
@test g_mutateany() === 1

# 58470 tbaa for unionselbyte of heap allocated mutables
mutable struct Wrapper58470
    x::Union{Nothing,Int}
end

function findsomething58470(dict, inds)
    default = Wrapper58470(nothing)
    for i in inds
        x = get(dict, i, default).x
        if !isnothing(x)
            return x
        end
    end
    return nothing
end

let io = IOBuffer()
    code_llvm(io, findsomething58470, Tuple{Dict{Int64, Wrapper58470}, Vector{Int}}, dump_module=true, raw=true, optimize=false)
    str = String(take!(io))
    @test !occursin("jtbaa_unionselbyte", str)
end

# The runtime computes the field types and the layout of a type with free type variables when
# they are first needed, so a load of them isn't constant
struct LazyTypeFields{T,N}; x::NTuple{N,Int}; y::Vector{T}; end
function lazy_type_fields(T::DataType)
    before = isdefined(T, :types), getfield(T, :layout) === C_NULL
    fieldoffset(T, 1)
    return before, (isdefined(T, :types), getfield(T, :layout) === C_NULL)
end
@test lazy_type_fields(Core.apply_type(LazyTypeFields, TypeVar(:T), 2)) === ((false, true), (true, false))

# JIT-compiled code refers to the installed Base sources in its debug info,
# while relative file names of user code are left alone
let ir = replace(sprint(io -> code_llvm(io, sum, Tuple{Vector{Int}}, dump_module=true, raw=true)), "\\5C" => "\\")
    m = match(r"!DIFile\(filename: \"reduce\.jl\", directory: \"([^\"]*)\"", ir)
    @test m !== nothing && samefile(joinpath(m[1], "reduce.jl"),
                                    joinpath(Sys.BINDIR, Base.DATAROOTDIR, "julia", "base", "reduce.jl"))
end
let f = include_string(@__MODULE__, "difile_user_code(x) = x + 1", "int.jl")
    ir = sprint(io -> code_llvm(io, f, Tuple{Int}, dump_module=true, raw=true))
    @test occursin("!DIFile(filename: \"int.jl\", directory: \".\")", ir)
end
# ... and keep the recorded file names, which is what `code_llvm` and `code_native` print
let str = sprint(io -> code_llvm(io, findnext, Tuple{Base.Fix2{typeof(==),UInt8}, Vector{UInt8}, Int}; debuginfo=:source))
    @test occursin(r"@ strings[/\\]search\.jl:\d+", str)
end
let str = sprint(io -> code_llvm(io, Base.Compiler.widenconst, Tuple{Base.Compiler.Const}; debuginfo=:source))
    @test occursin(r"@ Compiler[/\\]src[/\\]typelattice\.jl:\d+", str)
end
mktempdir() do dir
    file = joinpath(dir, "difile_abspath.jl")
    write(file, "difile_abspath(x) = x + 1")
    f = Base.include(@__MODULE__, file)
    @test occursin("@ $file:1", sprint(io -> code_llvm(io, f, Tuple{Int}; debuginfo=:source)))
    @test occursin("@ $file:1", sprint(io -> code_native(io, f, Tuple{Int}; debuginfo=:source)))
end
# The first matching rewrite applies, whether or not the file exists
let difiles(f, sig, map) = try
        ccall(:jl_set_debuginfo_source_paths, Cvoid, (Any,), Core.svec(map...))
        ir = sprint(io -> code_llvm(io, f, sig; dump_module=true, raw=true))
        # the IR escapes a backslash as `\\` or `\5C`
        unescape(s) = replace(s, "\\\\" => "/", "\\5C" => "/", "\\" => "/")
        Dict(unescape(m[1]) => unescape(m[2])
             for m in eachmatch(r"!DIFile\(filename: \"([^\"]*)\", directory: \"([^\"]*)\"", ir))
    finally
        Base.init_debuginfo_source_paths()
    end
    sig = Tuple{Base.Fix2{typeof(==),UInt8}, Vector{UInt8}, Int}
    d = difiles(findnext, sig, ("strings/", "/nonexistent/strings", "", "/nonexistent/base"))
    @test endswith(d["search.jl"], "/nonexistent/strings")
    @test endswith(d["int.jl"], "/nonexistent/base")
    d = difiles(findnext, sig, ("strings/", "/nonexistent/strings"))
    @test endswith(d["search.jl"], "/nonexistent/strings")
    @test d["int.jl"] == "."
    mktempdir() do dir
        file = joinpath(dir, "difile_rewrite.jl")
        write(file, "difile_rewrite(x) = x + 1")
        f = Base.include(@__MODULE__, file)
        d = difiles(f, Tuple{Int}, (joinpath(dir, ""), "/nonexistent/abs"))
        name = only(k for k in keys(d) if endswith(k, "difile_rewrite.jl"))
        @test endswith(name, "/nonexistent/abs/difile_rewrite.jl")
        @test endswith(d[name], "/nonexistent/abs")
    end
end

let io = IOBuffer()
    code_llvm(io, (x, y) -> (@atomic x[1] = y; nothing), (AtomicMemory{Pair{Any,Any}}, Pair{Any,Any},), raw=true, optimize=false)
    str = String(take!(io))
    @test occursin("julia.field_write_barrier", str)
end

# A thread that reads a new reference must also see the object, so the store is at least `release`
mutable struct AtomicRefField{T}; @atomic x::T; end
@testset "order of stores of references" begin
    atomic_ops = ((r, x) -> (@atomic :unordered r.x = x; nothing),
                  (r, x) -> (@atomic :monotonic r.x = x; nothing),
                  (r, x) -> @atomicswap(:monotonic, r.x = x),
                  (r, x) -> @atomicswap(:acquire, r.x = x),
                  (r, x) -> @atomicreplace(:monotonic, r.x, x => x),
                  (r, x) -> @atomicreplace(:acquire, r.x, x => x))
    plain_ops = ((r, x) -> replacefield!(r, :x, x, x),)
    for (R, ops) in ((AtomicRefField{Any}, atomic_ops), (AtomicRefField{Some{Any}}, atomic_ops),
                     (Base.RefValue{Any}, plain_ops)), op in ops
        ir = get_llvm(op, Tuple{R,fieldtype(R, :x)}, true, false, false)
        stores = filter(contains(r"(store|atomicrmw|cmpxchg) .*ptr addrspace\(11\)"), split(ir, '\n'))
        @test length(stores) == 1
        # for `cmpxchg`, the order without success follows
        @test all(contains(r" (release|acq_rel)( \w+)?, align"), stores)
    end
end

# No write barrier on an object allocated since the last safepoint
mutable struct FreshBarrierBox
    x::Any
end
fresh_barrier(y) = (b = FreshBarrierBox(nothing); b.x = y; b)
aged_barrier(y) = (b = FreshBarrierBox(nothing); GC.safepoint(); b.x = y; b)
if opt_level > 0
    @test !occursin("queue_root", get_llvm(fresh_barrier, Tuple{Any}))
    # MMTk lowers write barriers without `jl_gc_queue_root`
    @static if Base.USING_STOCK_GC
        @test occursin("queue_root", get_llvm(aged_barrier, Tuple{Any}))
    end
end

# No write barrier for a permanently allocated child, also if it is one of several (#22426)
old_barrier(b, y) = (b.x = y; nothing)
old_barrier_boxed(b, c) = (b.x = c.x::Bool; nothing)
old_barrier_constants(b, c) = (b.x = ifelse(c, "a", "b"); nothing)
old_barrier_maybe_constant(b, c, y) = (b.x = ifelse(c, "a", y); nothing)
# The concurrent GC of MMTk needs the barrier for the reference that is overwritten, whatever the child is
if opt_level > 0 && Base.USING_STOCK_GC
    @test !occursin("queue_root", get_llvm(old_barrier, Tuple{FreshBarrierBox, Bool}))
    @test !occursin("queue_root", get_llvm(old_barrier, Tuple{FreshBarrierBox, Union{Bool, Nothing}}))
    @test !occursin("queue_root", get_llvm(old_barrier_boxed, Tuple{FreshBarrierBox, FreshBarrierBox}))
    @test !occursin("queue_root", get_llvm(old_barrier_constants, Tuple{FreshBarrierBox, Bool}))
    @test occursin("queue_root", get_llvm(old_barrier_maybe_constant, Tuple{FreshBarrierBox, Bool, String}))
end

# Aggregate barriers identify the stored payload's references, including locked elements.
struct FieldBarrierElement
    tag::Int
    a::Any
    b::Any
    c::Any
end
unset_field_barrier(r, ::Val{order}) where {order} = Core.memoryrefunset!(r, order, false)
set_field_barrier(r, x, ::Val{order}) where {order} = (Core.memoryrefset!(r, x, order, false); nothing)
swap_field_barrier(r, x, ::Val{order}) where {order} = Core.memoryrefswap!(r, x, order, false)
set_object_field_barrier(r, x) = (r[] = x; nothing)

@testset "aggregate field barriers" begin
    T = FieldBarrierElement
    function check_slots(ir, slot_as; clear=false)
        lines = split(ir, '\n')
        barriers = filter(line -> occursin("call void", line) && occursin("@julia.field_write_barrier", line), lines)
        @test length(barriers) == 1
        isempty(barriers) && return
        slots = [m.captures[1] for m in eachmatch(r"ptr addrspace\((?:11|13)\) (%[^ ,]+), ptr addrspace\(10\)", only(barriers))]
        @test length(slots) == 3
        @test occursin("@julia.field_write_barrier.p$slot_as", only(barriers))
        if clear
            @test length(collect(eachmatch(r"ptr addrspace\(10\) null", only(barriers)))) == 3
        end
        geps = Dict(m.captures[1] => (m.captures[2], parse(Int, m.captures[3]))
                    for m in eachmatch(r"(%[^ ,]+) = getelementptr(?: inbounds)? i8, ptr addrspace\((?:11|13)\) (%[^ ,]+), i(?:32|64) ([0-9]+)", ir))
        payloads = String[]
        offsets = Int[]
        for slot in slots
            @test haskey(geps, slot)
            haskey(geps, slot) || continue
            payload, offset = geps[slot]
            push!(payloads, payload)
            push!(offsets, offset)
        end
        @test offsets == [fieldoffset(T, i) for i in 2:4]
        @test length(unique(payloads)) == 1
        if clear && !isempty(payloads)
            @test any(line -> occursin("store ", line) && occursin("zeroinitializer, ptr addrspace(13) $(first(payloads)),", line), lines)
        end
    end
    for (M, order) in ((Memory{T}, :not_atomic), (AtomicMemory{T}, :sequentially_consistent))
        R = typeof(GenericMemoryRef(M(undef, 0)))
        check_slots(get_llvm(unset_field_barrier, Tuple{R,Val{order}}, true, false, false), 13; clear=true)
        for f in (set_field_barrier, swap_field_barrier)
            check_slots(get_llvm(f, Tuple{R,T,Val{order}}, true, false, false), 13)
        end
    end
    check_slots(get_llvm(set_object_field_barrier, Tuple{Base.RefValue{T},T}, true, false, false), 11)
end

# Cancellation-token clears and rebinds must barrier the slot before storing it.
cancellation_binding_barrier(src) = Core.cancellation_point!(src)
@testset "cancellation binding barriers" begin
    ir = get_llvm(cancellation_binding_barrier, Tuple{Union{Nothing,Core.CancellationTokenSource}}, true, false, false)
    lines = split(ir, '\n')
    barriers = findall(line -> occursin("call void", line) && occursin("@julia.field_write_barrier.p11", line), lines)
    @test length(barriers) == 2
    casts = Dict(m.captures[1] => m.captures[2]
                 for m in eachmatch(r"(%[^ ,]+) = addrspacecast ptr (%[^ ,]+) to ptr addrspace\(11\)", ir))
    for i in barriers
        operands = match(r"@julia.field_write_barrier.p11\(ptr addrspace\(10\) [^,]+, ptr addrspace\(11\) ([^,]+), ptr addrspace\(10\) (.*)\)", lines[i])
        @test operands !== nothing
        operands === nothing && continue
        slot, child = operands.captures
        destination = haskey(casts, slot) ? "ptr $(casts[slot])" : "ptr addrspace(11) $slot"
        @test occursin("store atomic ptr addrspace(10) $child, $destination", lines[i + 1])
    end
end

# Atomic operations that write a struct of just one reference use a tracked pointer and not an
# integer, so that late-gc-lowering sees what has to stay rooted.
struct AtomicOneRef
    x::Base.RefValue{Int}
end
mutable struct AtomicOneRefField
    @atomic x::AtomicOneRef
    AtomicOneRefField() = new()
end
one_ref_replace(a, x, y) = @atomicreplace a.x x => y
one_ref_swap(a, x) = @atomicswap a.x = x
one_ref_once(a, x) = @atomiconce a.x = x
one_ref_store(a, x) = (@atomic a.x = x; nothing)
@testset "atomic operations on a struct of one reference" begin
    A, T, ptr = AtomicOneRefField, AtomicOneRef, "ptr addrspace(10)"
    @test occursin(Regex("cmpxchg ptr addrspace\\(11\\) %[^ ]+, \\Q$ptr\\E %[^ ]+, \\Q$ptr\\E %"), get_llvm(one_ref_replace, Tuple{A,T,T}, true, false, false))
    @test occursin(Regex("atomicrmw xchg ptr addrspace\\(11\\) %[^ ]+, \\Q$ptr\\E %"), get_llvm(one_ref_swap, Tuple{A,T}, true, false, false))
    @test occursin(Regex("cmpxchg ptr addrspace\\(11\\) %[^ ]+, \\Q$ptr\\E null, \\Q$ptr\\E %"), get_llvm(one_ref_once, Tuple{A,T}, true, false, false))
    @test occursin(Regex("store atomic \\Q$ptr\\E %[^ ]+, ptr addrspace\\(11\\) %[^ ]+ seq_cst"), get_llvm(one_ref_store, Tuple{A,T}, true, false, false))
end

# Test phi node codegen for union types with inline roots
function union_phi_inline_roots(x::Bool)
    if x
        return ("Q8", 1)
    else
        return ("Q10", Ref(5))
    end
end
@test union_phi_inline_roots(true) === ("Q8", 1)

# A union of a type with several references and an abstract type, narrowed so that a subtype
# of the latter with fewer references is unboxed too, must keep the references of the former
@noinline pair_or_abstract(c, a, b, v) = c ? (a, b) : v[1]
@noinline function narrow_union_return(c, a, b, v)
    x = pair_or_abstract(c, a, b, v)
    return x isa Union{Tuple{String,String},SubString{String}} ? x : nothing
end
@noinline function narrow_union_phi(c, a, b, v)
    x = pair_or_abstract(c, a, b, v)
    y = 0
    if x isa Union{Tuple{String,String},SubString{String}}
        y = x
    end
    GC.gc(false)
    return y
end
@noinline function narrow_union_ifelse(c, a, b, v)
    x = pair_or_abstract(c, a, b, v)
    x isa Union{Tuple{String,String},SubString{String}} || return nothing
    return Core.ifelse(a == "a", x, 1)
end
# here the type with more references is not part of the narrower union
abstract type AbstractNarrowed end
struct NarrowedBits <: AbstractNarrowed
    a::Int
    b::Int
end
struct NarrowedRef <: AbstractNarrowed
    a::String
    b::UInt8
end
@noinline narrow_union_throw(c) = c && error()
@noinline function narrow_union_phic(c, a, b, v)
    x = Base.inferencebarrier(NarrowedRef("x", 0x01))::NarrowedRef
    try
        x = pair_or_abstract(c, a, b, v)
        x isa NarrowedBits || return nothing
        narrow_union_throw(x.a == 1)
    catch
    end
    return x
end
# the narrower union is only the type of the `PhiCNode`, whose value the `catch` block returns
@noinline function narrow_union_catch(c, r, s)
    x = c ? s : r[]
    try
        x isa Union{typeof(s), Pair{String,Int}} || return
        error()
    catch
        return x
    end
end
@testset "narrowing a union with inline roots" begin
    for f in (narrow_union_return, narrow_union_phi, narrow_union_ifelse)
        @test f(true, "a", "b", AbstractString[]) === ("a", "b")
        @test f(false, "a", "b", AbstractString[SubString("abc", 2)]) === SubString("abc", 2)
    end
    @test narrow_union_ifelse(true, "b", "a", AbstractString[]) === 1
    @test narrow_union_phic(true, "a", "b", AbstractNarrowed[]) === nothing
    @test narrow_union_phic(false, "a", "b", AbstractNarrowed[NarrowedBits(1, 2)]) === NarrowedBits(1, 2)
    let s = (Ref(1), Ref(2)), r = Ref{Pair}("ok" => 1)
        @test narrow_union_catch(true, r, s) === s
        @test narrow_union_catch(false, r, s) === r[]
    end
end

# issue #64090
function filter_singleton_types(t)
    out = Any[]
    for x in Iterators.filter(x -> x isa Val, t)
        push!(out, typeof(x))
    end
    out
end
function narrow_union_with_bits_member(t, i, j, k::Int, c::Bool)
    x = c ? t[i] : t[j]
    y = x isa Tuple ? k : x
    typeof(y)
end
function narrow_union_in_try_slot(t, i)
    local x
    try
        x = t[i]
        error("jump")
    catch
    end
    y = x isa Val ? x : Val(:c)
    typeof(y)
end
struct NumberSetting
    value::Number
end
lookup_setting(s::NumberSetting, key::Symbol) =
    key === :value ? s.value : key === :none ? nothing : (key, :alias)
function last_int_setting(s, keys)
    last = nothing
    try
        for key in keys
            key === :stop && error("stop")
            v = lookup_setting(s, key)
            v isa Union{Nothing,Int} || continue
            last = v
        end
    catch
    end
    last
end
function last_simple_setting(s, key)
    result = 0
    try
        v = lookup_setting(s, key)
        if v isa Union{Nothing,Int,Tuple{Symbol,Symbol}}
            result = v
        end
        error("jump")
    catch
    end
    result
end
@testset "#64090" begin
    @test filter_singleton_types((Val(:b), Val(:a), (:x, :y))) == [Val{:b}, Val{:a}]
    @test collect(Iterators.filter(x -> x isa Val, (Val(:b), Val(:a), (:x, :y)))) == [Val(:b), Val(:a)]

    t = (nothing, missing, (:x, :y))
    @test narrow_union_with_bits_member(t, 1, 1, 5, true) === Nothing
    @test narrow_union_with_bits_member(t, 2, 2, 5, false) === Missing
    @test narrow_union_with_bits_member(t, 3, 3, 5, true) === Int

    t = (Val(:b), Val(:a), (:x, :y))
    @test narrow_union_in_try_slot(t, 1) === Val{:b}
    @test narrow_union_in_try_slot(t, 2) === Val{:a}
    @test narrow_union_in_try_slot(t, 3) === Val{:c}

    s = NumberSetting(12345)
    @test last_int_setting(s, (:value, :pair, :stop)) === 12345
    @test last_int_setting(s, (:none, :stop)) === nothing
    @test last_simple_setting(s, :value) === 12345
    @test last_simple_setting(s, :none) === nothing
    @test last_simple_setting(s, :pair) === (:pair, :alias)
end

mutable struct AnyBoxEA val::Any end
function preserve_any_ea(x)
    b = AnyBoxEA(x)
    GC.@preserve b begin
        return b.val
    end
end
function loop_preserve_any_ea(n)
    s = "v"
    for _ in 1:n
        s = preserve_any_ea(s)::String
    end
    s
end
loop_preserve_any_ea(10)
@test (@allocated loop_preserve_any_ea(10)) == 0

# blackbox compiles to zero-cost inline asm, not a runtime call
@testset "blackbox codegen" begin
    # Scalar blackbox: should produce inline asm, no call
    blackbox_int(x::Int) = Base.blackbox(x)
    ir_int = get_llvm(blackbox_int, Tuple{Int})
    @test !occursin("call ", strip_debug_calls(ir_int)) || occursin("asm", ir_int)
    @test !occursin("jl_", ir_int)

    # Pointer/boxed blackbox: should produce julia.blackbox intrinsic (lowered to asm after GC)
    blackbox_str(x::String) = Base.blackbox(x)
    ir_str = get_llvm(blackbox_str, Tuple{String}, true, false, false)
    @test occursin("julia.blackbox", ir_str)

    # blackbox preserves value identity at runtime
    @test Base.blackbox(42) == 42
    @test Base.blackbox([1,2,3]) == [1,2,3]

    # blackbox does not allocate for isbits types
    @test (@allocated Base.blackbox(42)) == 0

    # No gc frame needed for scalar blackbox
    @test !occursin("%gcframe", get_llvm(blackbox_int, Tuple{Int}))

    # Struct blackbox: uses memory clobber for unboxed aggregates
    struct BlackboxTestStruct
        a::Float64
        b::Float64
    end
    blackbox_struct(x::BlackboxTestStruct) = Base.blackbox(x)
    @test blackbox_struct(BlackboxTestStruct(1.0, 2.0)) == BlackboxTestStruct(1.0, 2.0)
    ir_struct = get_llvm(blackbox_struct, Tuple{BlackboxTestStruct})
    @test occursin("~{memory}", ir_struct)
    @test !occursin("jl_", strip_debug_calls(ir_struct))

    # blackbox barriers Julia-level constprop: return type must be Int, not Const(42)
    @test Base.return_types() do; Base.blackbox(42); end |> only === Int
end

# invalid arguments of builtins that codegen inlines
compilerbarrier_setting(setting) = Base.compilerbarrier(setting, 1)
svec_len(x) = Core._svec_len(x)
@test_throws ErrorException compilerbarrier_setting(:bogus)
@test_throws TypeError svec_len("abc")

# sret parameters must have an alignment attribute (required by LLVM LangRef).
@testset "sret alignment attribute" begin
    struct SretAlignTest
        a::Float32
        b::Float32
        c::Float32
    end
    @noinline f_srettest(x::Float32) = SretAlignTest(x, x+1, x+2)
    ir = get_llvm(f_srettest, Tuple{Float32}, true, true, true)
    @test occursin(r"sret\([^)]+\) align \d+", ir)
end

# Indexing a SimpleVector is a load, not a call to the `_svec_ref` builtin
const const_svec_ref = Core.svec(1, "a", :b)
@testset "inline _svec_ref" begin
    svec_ref_test(v::Core.SimpleVector, i::Int) = v[i]
    ir = get_llvm(svec_ref_test, Tuple{Core.SimpleVector, Int})
    @test !occursin("jl_f__svec_ref", ir)
    @test !occursin(r"box_int(?:32|64)", ir)
    v = Core.svec(1, "a", :b)
    @test svec_ref_test(v, 1) === 1
    @test svec_ref_test(v, 3) === :b
    @test_throws BoundsError(v, 0) svec_ref_test(v, 0)
    @test_throws BoundsError(v, 4) svec_ref_test(v, 4)
    @test_throws BoundsError(Core.svec(), 1) svec_ref_test(Core.svec(), 1)

    # a constant svec has a constant length
    const_svec_ref_test(i::Int) = const_svec_ref[i]
    ir = get_llvm(const_svec_ref_test, Tuple{Int})
    @test !occursin("jl_f__svec_ref", ir)
    @test occursin(Regex("icmp ult $Iptr %\\S+, 3\\b"), ir)
    @test const_svec_ref_test(1) === 1
    @test const_svec_ref_test(3) === :b
    @test_throws BoundsError(const_svec_ref, 0) const_svec_ref_test(0)
    @test_throws BoundsError(const_svec_ref, 4) const_svec_ref_test(4)
end

# LLVM can merge allocations of arrays whose element types differ in whether they need zeroing
memory_zeroinit_merge(row, names) = collect(getfield(row, nm) for nm in names)
@testset "merged Memory allocations" begin
    row = (a=1, b=4.0, c="7")
    @test memory_zeroinit_merge(row, (:c, :a, :b)) == ["7", 1, 4.0]
    @test memory_zeroinit_merge(row, (:a, :b, :c)) == [1, 4.0, "7"]
    @test memory_zeroinit_merge(row, (:b, :b, :b)) == [4.0, 4.0, 4.0]
end

function missing_edge_union_tag(c::Bool, d::Bool, e::Bool)
    local x
    if c
        x = e ? nothing : missing
    end
    if d
        x = 1
    end
    return (c | d) ? x : 0
end
let llvm = get_llvm(missing_edge_union_tag, Tuple{Bool, Bool, Bool}, true, false, false)
    @test occursin(r"%tindex_phi\d* = phi i8", llvm)
    @test !occursin(r"%tindex_phi\d* = phi i8 [^\n]*poison", llvm)
end
@test missing_edge_union_tag(false, false, true) === 0
@test missing_edge_union_tag(false, true, false) === 1
@test missing_edge_union_tag(true, false, false) === missing
@test missing_edge_union_tag(true, false, true) === nothing

# Bounds checks of a 2-d index left inside a loop (a wrapper that forwards indexing without
# `@propagate_inbounds`) must not keep the loop from vectorizing: `checkbounds_indices`
# evaluates all dimensions eagerly, so their sizes are loaded up front and can be hoisted
struct ForwardingMatrix <: AbstractMatrix{Float64}
    data::Matrix{Float64}
end
Base.size(a::ForwardingMatrix) = size(a.data)
Base.getindex(a::ForwardingMatrix, i::Int, j::Int) = a.data[i, j]
Base.setindex!(a::ForwardingMatrix, v, i::Int, j::Int) = (a.data[i, j] = v)
scale_forwarding!(b::ForwardingMatrix, a::ForwardingMatrix) = (b .= 2.0 .* a)
@testset "forwarded 2-d indexing vectorizes" begin
    a = ForwardingMatrix(rand(4, 3))
    b = ForwardingMatrix(zeros(4, 3))
    @test scale_forwarding!(b, a).data == 2 .* a.data
    if Sys.ARCH in (:x86_64, :aarch64)
        @test occursin(r"<\d+ x double>", get_llvm(scale_forwarding!, Tuple{ForwardingMatrix, ForwardingMatrix}))
    end
end

# The data of an array and memory behind a `Ptr` are in different address spaces, which must not
# keep LLVM from checking at run time that they do not overlap
function double_from_ptr!(a, p)
    @inbounds for i in eachindex(a)
        a[i] = 2 * unsafe_load(p, i)
    end
    return a
end
@testset "loops over arrays and pointers vectorize (#63599)" begin
    x = ones(Float32, 100)
    GC.@preserve x begin
        @test double_from_ptr!(zeros(Float32, 100), pointer(x)) == fill(2f0, 100)
        double_from_ptr!(view(x, 2:100), pointer(x))
        @test x == 2f0 .^ (0:99)
    end
    if !is_debug_build && opt_level >= 2 && !coverage && Sys.ARCH in (:x86_64, :aarch64)
        @test occursin(r"load <\d+ x float>", get_llvm(double_from_ptr!, Tuple{Vector{Float32}, Ptr{Float32}}))
    end
end

# IRCE must not drop a range check from a loop that goes on where it should end, because the
# index wraps around there
@noinline Base.@constprop :none function count_down_by_three(n::UInt, i::UInt)
    k = 0
    while true
        i <= 1 && return k
        k == 100 && return -1
        i - 1 < n || return -2
        i -= 3
        k += 1
    end
end
@noinline function count_or_throw(i, count)
    count[] == 100 && error("the loop should have ended")
    count[] += 1
    return
end
function count_up_by_two(n::Int8)
    count = Ref(0)
    i = Int8(0)
    i < n || return 0
    while true
        count_or_throw(i, count)
        i += Int8(2)
        i - n < 2 || return count[]
        count_or_throw(i, Ref(0))
        i < n || return -1
    end
end
@testset "range checks in a loop with an index that wraps around" begin
    @test count_down_by_three(UInt(20), UInt(19)) == 6   # 19, 16, ..., 4
    @test count_down_by_three(UInt(20), UInt(20)) == -2  # 20, 17, ..., 2, typemax(UInt)
    @test count_up_by_two(Int8(126)) == -1               # 0, 2, ..., 124
    @test count_up_by_two(Int8(127)) == 65               # 0, 2, ..., 126, -128
end

# IRCE must not drop a range check from a loop that starts past the bound at which it leaves
@noinline Base.@constprop :none function start_past_bound(i, n)
    s = 0
    n &= 15
    0 <= i < n + 7 || return -1
    while true
        i < 21 || return -2
        s += i
        i += 7
        i > n && return s
    end
end
@testset "range checks in a loop that starts past its bound" begin
    @test start_past_bound(1, 15) == 1 + 8 + 15
    @test start_past_bound(20, 15) == 20
    @test start_past_bound(21, 15) == -2
end

# A union phi whose incoming value is a singleton constant that the union stores unboxed
# must not carry a box pointer (regression from #55045)
struct UnionPhiStart end
function union_phi_singleton(x::Vector{Int})
    acc = UnionPhiStart()
    for v in x
        if isodd(v)
            acc = acc isa UnionPhiStart ? v : acc + v
        end
    end
    return acc
end
function union_phi_nothing(x::Vector{Int})
    acc = nothing
    for v in x
        if isodd(v)
            acc = acc === nothing ? v : acc + v
        end
    end
    return acc
end
@testset "union phi with an unboxed singleton constant" begin
    for f in (union_phi_singleton, union_phi_nothing)
        @test !occursin("= phi ptr", get_llvm(f, Tuple{Vector{Int}}))
    end
    @test union_phi_singleton([2, 4]) === UnionPhiStart()
    @test union_phi_singleton([1, 2, 3]) === 4
    @test union_phi_nothing(Int[]) === nothing
    @test union_phi_nothing([1, 2, 3]) === 4
    # `Union{}` (typed `Type{Union{}}`) is an unboxed ghost of `TypeofBottom`
    @test isequal(Base.mapany(identity, (Union{}, 'a')), Any[Union{}, 'a'])
    @test isequal(Any[x for x in (Union{}, 1.0)], Any[Union{}, 1.0])
end

# A constant type with free type variables in a union that inference gives
open_type_return(b) = b ? Vector.body : 1
open_type_variable(b) = (x = b ? Vector.body : 1; (x, 2))
open_type_ifelse(b) = ifelse(b, Vector.body, 1)
@testset "union with a constant type that has free type variables" begin
    for f in (open_type_return, open_type_ifelse)
        @test f(true) === Vector.body
        @test f(false) === 1
    end
    @test open_type_variable(true) === (Vector.body, 2)
    @test open_type_variable(false) === (1, 2)
end

# a value split out of a union keeps its box when it is boxed again, and gets a
# new box when it arrived unboxed
@noinline getu_union(v, i) = i == 0 ? v[1]::Union{Int, String} : i
function recopy_union!(w, v, i)
    y = getu_union(v, i)
    if y isa Int
        w[1] = y
    end
    nothing
end
let v = Any[typemax(Int)], w = Any[nothing]
    recopy_union!(w, v, 0)
    @test w[1] === typemax(Int)
    @test (@allocated recopy_union!(w, v, 0)) == 0
    recopy_union!(w, v, 1000)
    @test w[1] === 1000
end

# Reading a field at a runtime index from a homogeneous struct whose bits and GC roots
# are split on the stack must not box the struct to look the field up (#64822)
struct HomogeneousSplit
    a::Tuple{Int,Vector{Int}}
    b::Tuple{Int,Vector{Int}}
    c::Tuple{Int,Vector{Int}}
end
@noinline getfield_runtime(x, i) = getfield(x, i)
function allocated_getfield_runtime(x, i)
    getfield_runtime(x, i)
    return @allocated getfield_runtime(x, i)
end
@noinline new_split_boxed(a, b, c, i) = (a, b, c)[i]
@noinline new_split_inline(x, a, b, c, i) = (p=(x, a), q=(x + 1, b), r=(x + 2, c))[i]
@noinline new_split_allptr(a, b, c, i) = (p=(a, b), q=(b, c), r=(c, a))[i]
@testset "runtime getfield of a split value" begin
    vs = [[i] for i in 1:3]
    elts = ntuple(i -> (i, vs[i]), 3)
    for x in (elts, NamedTuple{(:a, :b, :c)}(elts), HomogeneousSplit(elts...))
        for i in 1:3
            @test getfield_runtime(x, i) === elts[i]
            @test allocated_getfield_runtime(x, i) == 0
            x isa Tuple && continue
            @test getfield_runtime(x, (:a, :b, :c)[i]) === elts[i]
            @test allocated_getfield_runtime(x, (:a, :b, :c)[i]) == 0
        end
        @test_throws BoundsError getfield_runtime(x, 0)
        @test_throws BoundsError getfield_runtime(x, 4)
        for I in (x isa Tuple ? (Int,) : (Int, Symbol))
            @test !occursin("jl_get_nth_field_checked", get_llvm(getfield_runtime, Tuple{typeof(x), I}))
        end
    end
    # the same for a value built in the function, whose roots are not in memory yet
    for i in 1:3
        @test new_split_boxed(vs[1], "2", :c, i) === (vs[1], "2", :c)[i]
        @test new_split_inline(1, vs..., i) === elts[i]
        @test new_split_allptr(vs..., i) === (vs[i], vs[mod1(i + 1, 3)])
    end
    @test_throws BoundsError new_split_boxed(vs[1], "2", :c, 4)
    @test_throws BoundsError new_split_inline(1, vs..., 4)
    @test_throws BoundsError new_split_allptr(vs..., 0)
    @test !occursin("jl_get_nth_field_checked", get_llvm(new_split_boxed, Tuple{Vector{Int}, String, Symbol, Int}))
    @test !occursin("jl_get_nth_field_checked", get_llvm(new_split_inline, Tuple{Int, Vector{Int}, Vector{Int}, Vector{Int}, Int}))
    @test !occursin("jl_get_nth_field_checked", get_llvm(new_split_allptr, Tuple{Vector{Int}, Vector{Int}, Vector{Int}, Int}))
end

# `rem` only guards the overflowing `typemin % -1`, so a numerator that can't be `typemin`
# leaves a plain `srem`, which can be CSE'd and paired with a division
srem_index(i::UInt16, n::Int) = rem(i % Int, n)
@noinline srem_dynamic(x, y) = rem(x, y)
@testset "checked srem" begin
    ir = get_llvm(srem_index, Tuple{UInt16, Int}, false)
    @test occursin(" = srem $Iptr ", ir)
    @test !occursin("phi", ir)
    for T in Base.BitSigned_types
        x, y = Base.inferencebarrier(typemin(T)), Base.inferencebarrier(T(-1))
        @test srem_dynamic(x, y) === T(0)
        @test srem_dynamic(x + T(1), y) === T(0)
        @test srem_dynamic(x, T(7)) === T(rem(big(typemin(T)), 7))
        @test_throws DivideError srem_dynamic(x, zero(T))
    end
end

# AllocOpt moves an object whose fields are all references, read at a runtime index, to the
# stack as a whole; the fields that `new` left undefined must still read as undefined
mutable struct UndefRefFields
    a
    b
    UndefRefFields() = new()
end
undef_ref_fields_getfield(i) = getfield(UndefRefFields(), i, false)
function undef_ref_fields_loop(i)
    r = 0
    for k in 1:2
        s = UndefRefFields()
        k == 1 && (s.a = k)
        r += getfield(s, i)::Int
    end
    return r
end
@testset "undefined fields of an object moved to the stack" begin
    @test_throws UndefRefError undef_ref_fields_getfield(1)
    @test_throws UndefRefError undef_ref_fields_loop(1)
end

# SimplifyCFG can sink calls that pass different constants into one call and turn the
# switch over the constants into a lookup table of derived pointers
@noinline function switch_table_consume!(A::Vector{Int}, t::NTuple{9,Int})
    for i in 1:9; A[i] = t[i]; end
    A
end
function switch_table_tuples(d::Int)
    A = Vector{Int}(undef, 9)
    if d == -1
        switch_table_consume!(A, (0, 1, 0, -1, 0, 0, 0, 0, 1))
    elseif d == 1
        switch_table_consume!(A, (0, 0, 1, 1, 0, 0, 0, 1, 0))
    elseif d == -2
        switch_table_consume!(A, (0, 0, 1, 0, -1, 0, 1, 0, 0))
    elseif d == -3
        switch_table_consume!(A, (1, 0, 0, 0, 0, -1, 0, 1, 0))
    elseif d == 3
        switch_table_consume!(A, (0, 1, 0, 0, 0, 1, 1, 0, 0))
    else
        switch_table_consume!(A, (1, 0, 0, 0, 1, 0, 0, 0, 1))
    end
    return A
end
@testset "switch lookup table of constant tuples" begin
    @test switch_table_tuples(3) == [0, 1, 0, 0, 0, 1, 1, 0, 0]
    @test switch_table_tuples(-1) == [0, 1, 0, -1, 0, 0, 0, 0, 1]
    @test switch_table_tuples(7) == [1, 0, 0, 0, 1, 0, 0, 0, 1]
end

# LLVM hoists `julia.gc_loaded` out of the loop, to where `r` may be unassigned
function hoisted_gc_loaded(c, m, use)
    c && (r = memoryref(m))
    s = 0
    for i in 1:3
        if @inbounds use[i]
            s += @inbounds r[]
        end
    end
    return c ? s : -1
end
@test hoisted_gc_loaded(false, Memory{Int}(undef, 1), fill(false, 3)) == -1

# `Expr(:loopinfo)` annotates the innermost loop around it. If the optimizer removes that loop,
# the annotation must not end up on another one.
let simd = Expr(:loopinfo, Symbol("julia.simdloop"), nothing),
    unroll(n) = Expr(:loopinfo, (Symbol("llvm.loop.unroll.count"), n))
    @eval begin
        @noinline throw_loopinfo(i) = throw(ArgumentError(string(i)))
        function loopinfo_inner_for(x, y)
            s = 0.0
            for j in 1:length(x)
                @inbounds s += x[j]
                for i in 1:1
                    @inbounds y[i] = 1.0
                    $simd
                end
            end
            return s
        end
        function loopinfo_inner_break(x, y)
            s = 0.0
            for j in 1:length(x)
                @inbounds s += x[j]
                while true
                    @inbounds y[1] = 1.0
                    $simd
                    break
                end
            end
            return s
        end
        function loopinfo_inner_goto(x, y) # both loops start at the same statement
            s = 0.0
            j = 0
            @label outer
            @label inner
            @inbounds y[1] = 1.0
            $simd
            false && @goto inner
            (j += 1) > length(x) && return s
            @inbounds s += x[j]
            @goto outer
        end
        function loopinfo_inner_throw(x, y)
            s = 0.0
            flag = isempty(y)
            for j in 1:length(x)
                if flag
                    @simd for i in 1:j
                        throw_loopinfo(i)
                    end
                end
                @inbounds s += x[j]
            end
            return s
        end
        function loopinfo_loop_before(x, y)
            for i in 1:1
                @inbounds y[i] = 1.0
                $simd
            end
            s = 0.0
            for j in 1:length(x)
                @inbounds s += x[j]
            end
            return s
        end
        @inline function loopinfo_callee(y, n)
            for i in 1:n
                @inbounds y[i] = 1.0
                $simd
            end
        end
        function loopinfo_inlined(x, y)
            s = 0.0
            for j in 1:length(x)
                @inbounds s += x[j]
                loopinfo_callee(y, 1)
            end
            return s
        end
        function loopinfo_both(x, y)
            s = 0.0
            for j in 1:length(x)
                $(unroll(3))
                @inbounds s += x[j]
                for i in 1:1
                    @inbounds y[i] = 1.0
                    $(unroll(5))
                end
            end
            return s
        end
    end
end
@testset "loopinfo of a removed loop" begin
    x = repeat([1e16, 1.0, -1e16, 1.0], 100)
    function matches(r, f)
        ir = get_llvm(f, Tuple{Vector{Float64}, Vector{Float64}}, true, true, false)
        return [m.match for m in eachmatch(r, ir)]
    end
    for f in (loopinfo_inner_for, loopinfo_inner_break, loopinfo_inner_goto, loopinfo_inner_throw,
              loopinfo_loop_before, loopinfo_inlined)
        @test f(x, [0.0]) == 1.0
        @test isempty(matches(r"br .*!llvm\.loop.*", f))
    end
    @test loopinfo_both(x, [0.0]) == 1.0
    @test length(matches(r"br .*!llvm\.loop.*", loopinfo_both)) == 1
    @test matches(r"llvm\.loop\.unroll\.count\", i64 \d", loopinfo_both) == ["llvm.loop.unroll.count\", i64 3"]
end

# MemorySanitizer: Clang checks `noundef` arguments and return values before passing them
# along, and then doesn't pass their shadow, so our C ABI signatures must mark the same
# values `noundef` as Clang does.
struct MSanABIPair
    a::Cint
    b::Cdouble
end
msan_abi_scalars(x::Int32, y::Float64, p::Ptr{Cvoid}) =
    ccall(:msan_abi_scalars, Cint, (Cint, Cdouble, Ptr{Cvoid}), x, y, p)
msan_abi_struct(s::MSanABIPair) = ccall(:msan_abi_struct, MSanABIPair, (MSanABIPair,), s)
msan_abi_vararg(n::Int32) = ccall(:printf, Cint, (Cstring, Cint...), "%d", n)
msan_abi_callback(x::Cint, s::MSanABIPair) = x + s.b
msan_abi_cfunction() = @cfunction(msan_abi_callback, Cdouble, (Cint, MSanABIPair))
@testset "msan parameter and return value ABI" begin
    function msan_ir(f, t; sanitize_memory=true, sanitize_memory_origins=false, optimize=false)
        params = Base.CodegenParams(; sanitize_memory, sanitize_memory_origins, debug_info_level=Cint(0))
        return sprint(io -> code_llvm(io, f, t; raw=true, dump_module=true, optimize, params, debuginfo=:none))
    end

    scalars = (Int32, Float64, Ptr{Cvoid})
    @test occursin(r"call noundef i32 [%@]\"?msan_abi_scalars\"?\(i32 noundef [^,]+, double noundef [^,]+, ptr noundef [^,]+\)",
                   msan_ir(msan_abi_scalars, scalars))
    @test !occursin(r"call noundef i32 [%@]\"?msan_abi_scalars", msan_ir(msan_abi_scalars, scalars; sanitize_memory=false))
    cstring = "i$(Sys.WORD_SIZE)"
    @test occursin(Regex("call noundef i32 \\($cstring, \\.\\.\\.\\) [^(]+\\($cstring noundef [^,]+, i32 noundef [^,]+\\)"),
                   msan_ir(msan_abi_vararg, (Int32,)))
    if Sys.ARCH === :x86_64 && !Sys.iswindows()
        # Structs may have padding, so they are never `noundef`
        @test occursin(r"call \{ i64, double \} [%@]\"?msan_abi_struct\"?\(\{ i64, double \} %", msan_ir(msan_abi_struct, (MSanABIPair,)))
        @test occursin(r"define [^\n]*noundef double @\"?jlcapi_msan_abi_callback[^\n]*\(i32 noundef %0, \{ i64, double \} %1\)",
                       msan_ir(msan_abi_cfunction, ()))
    end

    if Sys.islinux() && Sys.ARCH === :x86_64
        # Origins are only tracked for `sanitize_memory_origins`
        branch(p::Ptr{Int}) = unsafe_load(p) == 1 ? 1.0 : 2.0
        ir = msan_ir(branch, (Ptr{Int},); optimize=true)
        @test occursin("call void @__msan_warning_noreturn", ir)
        @test !occursin("call void @__msan_warning_with_origin_noreturn", ir)
        ir = msan_ir(branch, (Ptr{Int},); sanitize_memory_origins=true, optimize=true)
        @test occursin("call void @__msan_warning_with_origin_noreturn", ir)
    end
end

# a `const` field that is also `@atomic` keeps the requested ordering
mutable struct ConstAtomicField
    const @atomic x::Int
end
@test occursin(r"load atomic .* acquire", get_llvm(r -> getfield(r, :x, :acquire), Tuple{ConstAtomicField}))

# the last bytes of a union whose size isn't a multiple of its alignment
struct UnionLastBytes; r::String; u::Union{Int32,NTuple{11,UInt8}}; end
union_last_bytes(c, x, y) = Core.ifelse(c, x, y).u
let x = UnionLastBytes("", ntuple(UInt8, 11))
    @test union_last_bytes(true, x, UnionLastBytes("", Int32(0))) === x.u
end

# An exception thrown after LLVM's loop was left continues in the loop, whose next iteration
# must not get the same object again
function loop_try_refs(ns)
    out = Ref{Int}[]
    for n in ns
        try
            r = Ref(n)
            if n < 0
                push!(out, r)
                error()
            end
        catch
        end
    end
    return out
end
@test getindex.(loop_try_refs([-1, -2])) == [-1, -2]

# issue #64790: a reference that is stored in an object as plain bits, by a memcpy or by an atomic
# store of an integer, has to be rooted through the object like any other
mutable struct RefBitsBox
    o::Any
end
struct RefBitsElt
    o::Any
end
struct RefBitsPair
    elt::RefBitsElt
    k::Int8
end
mutable struct RefBitsAtomic
    @atomic elt::RefBitsElt
    RefBitsAtomic() = new()
end
@noinline refbits_obj() = Ref{Any}(preserved_obj(1))
@noinline refbits_pair() = Ref{Any}(RefBitsPair(RefBitsElt(preserved_obj(1)), 1))
@noinline refbits_take!(r::Ref{Any}) = (x = r[]; r[] = nothing; x)
@noinline refbits_box() = RefBitsBox(preserved_obj(1))
@noinline refbits_clear!(b::RefBitsBox) = (b.o = nothing; nothing)
@noinline refbits_freed() = (GC.gc(true); preserved_weakref[].value === nothing)
@noinline function refbits_unsafe_load()
    box = refbits_box()
    copy = GC.@preserve box unsafe_load(Ptr{RefBitsBox}(pointer_from_objref(box)))
    refbits_clear!(box)
    return GC.@preserve copy refbits_freed()
end
@noinline function refbits_ref()
    ref = Ref(refbits_take!(refbits_pair())::RefBitsPair)
    return GC.@preserve ref refbits_freed()
end
@noinline function refbits_boxed_field()
    pair = refbits_take!(refbits_pair())::RefBitsPair
    box = RefBitsBox(pair.elt)
    return GC.@preserve box refbits_freed()
end
@noinline function refbits_atomic_field()
    a = RefBitsAtomic()
    @atomic a.elt = RefBitsElt(refbits_take!(refbits_obj()))
    return GC.@preserve a refbits_freed()
end
@noinline function refbits_atomic_memory()
    obj = refbits_obj()
    m = AtomicMemory{RefBitsElt}(undef, 1)
    @atomic m[1] = RefBitsElt(obj[])
    refbits_take!(obj)
    return GC.@preserve m refbits_freed()
end
@testset "references stored as plain bits" begin
    @test !refbits_unsafe_load()
    @test !refbits_ref()
    @test !refbits_boxed_field()
    @test !refbits_atomic_field()
    @test !refbits_atomic_memory()
end

# The GC must not follow the undefined pointer of an undefined variable. That would be whatever
# is in the same register, here an argument of `undefined_root_caller`.
@noinline function undefined_root(c, n)
    if n > 1
        q = c ? (string(n), 1) : (string(n), 0x02)
    end
    try
        GC.gc(false)
        n > 1 && print(q[1])
    catch
    end
end
function undefined_root_caller(a, b, c, d, e, f)
    undefined_root(true, 1)
    return a + b + c + d + e + f
end
@test undefined_root_caller((1000000 * i for i in 1:6)...) == 21000000

# LLVM must keep what the body of a `try` writes to an object that is used after the handler
@inline handler_try(f) = try f() catch end
function handler_object(x::Int)
    r = Ref(1)
    handler_try() do
        GC.@preserve r unsafe_store!(Ptr{Int}(pointer_from_objref(r)), x)
        x > 1 && error()
    end
    return r[]
end
@test handler_object(2) == 2
# here only a pointer and the token of `GC.@preserve` are live into the handler
function handler_preserved(x::Int)
    r = Ref(1)
    GC.@preserve r begin
        p = Ptr{Int}(pointer_from_objref(r))
        handler_try(() -> (unsafe_store!(p, x); x > 1 && error()))
        return unsafe_load(p)
    end
end
@test handler_preserved(2) == 2
# and here only a stack slot with the references in the tuple (LLVM finds out that the index is 1)
function handler_slot(x::Int)
    t = ((Ref(1), 1), (Ref(1), 2))[x - x + 1]
    handler_try(() -> (t[1][] = x; x > 1 && error()))
    return t[1][]
end
@test handler_slot(2) == 2
# and here only the address of a field: codegen computes it where it loads the object
mutable struct HandlerCell; v::Any; end
mutable struct HandlerCells; c::HandlerCell; end
function handler_field_address(r, x)
    c = r.c
    handler_try(() -> (c.v = x; x === nothing && error()))
    return c.v
end
@test handler_field_address(HandlerCells(HandlerCell(1)), nothing) === nothing
@test handler_field_address(HandlerCells(HandlerCell(1)), 2) === 2
# the slot of a tuple that is made only after the handler doesn't escape there
@noinline handler_call(x::Int) = x > 1000 ? error() : x
function handler_unrelated(n::Int)
    try handler_call(n) catch end
    s = 0
    for i in 1:n
        t = (Ref(i), Ref(i))
        handler_call(i)
        s += t[i - i + 1][]
    end
    return s
end
handler_unrelated(1)
@test @allocated(handler_unrelated(10)) == 0

# A write barrier must not move in front of a loop if the store may never run and the new
# value or the object that is written to can be undefined.
mutable struct LoopBarrier; x::Any; LoopBarrier() = new(); end
const loop_barrier_obj = LoopBarrier()
const loop_barrier_mem = Memory{Any}(undef, 4)
@noinline loop_barrier_str(n) = string(n)::String
@noinline loop_barrier_getobj() = loop_barrier_obj
@noinline loop_barrier_getmem() = loop_barrier_mem
@noinline function loop_barrier_child(n, m)
    local q
    b = loop_barrier_getobj()
    if n > 1
        q = loop_barrier_str(n)
    end
    for i in 1:m
        if n > 1 && i > 1
            b.x = q
        end
    end
    return n
end
@noinline function loop_barrier_parent(n, m)
    local b
    q = loop_barrier_str(n)
    if n > 1
        b = loop_barrier_getobj()
    end
    for i in 1:m
        if n > 1 && i > 1
            b.x = q
        end
    end
    return n
end
@noinline function loop_barrier_slot(n, m)
    local r
    q = loop_barrier_str(n)
    if n > 1
        r = memoryref(loop_barrier_getmem(), n)
    end
    for i in 1:m
        if n > 1 && i > 1
            r[] = q
        end
    end
    return n
end
# Here LLVM sees that `x` is `s`, but not that its type is wrong, so it moves the load of the
# field in front of the loop, too.
struct LoopBarrierName; name::String; other::Any; end
struct LoopBarrierMem; mem::Memory{Any}; other::Any; end
mutable struct LoopBarrierInts; a::Int; b::Int; end
@noinline function loop_barrier_loaded_child(b, s::LoopBarrierInts, @nospecialize(t), m)
    x = ifelse(m < typemax(Int) || m > 0, s, t)
    for i in 1:m
        if x isa LoopBarrierName && i > 1
            b.x = x.name
        end
    end
    return m
end
@noinline function loop_barrier_loaded_parent(q, s::LoopBarrierInts, @nospecialize(t), m)
    x = ifelse(m < typemax(Int) || m > 0, s, t)
    for i in 1:m
        if x isa LoopBarrierMem && i > 1
            @inbounds x.mem[i] = q
        end
    end
    return m
end
@testset "write barrier of a store in a loop that never runs" begin
    GC.gc(); GC.gc() # the barrier only looks at the new value if the object is old
    @test loop_barrier_child(1, 3) == 1
    @test loop_barrier_parent(1, 3) == 1
    @test loop_barrier_slot(1, 3) == 1
    @test loop_barrier_loaded_child(loop_barrier_obj, LoopBarrierInts(5, 5), 1, 3) == 3
    @test loop_barrier_loaded_parent("q", LoopBarrierInts(5, 5), 1, 3) == 3
    @test loop_barrier_child(2, 3) == 2 && loop_barrier_obj.x == "2"
    @test loop_barrier_parent(3, 3) == 3 && loop_barrier_obj.x == "3"
    @test loop_barrier_slot(4, 3) == 4 && loop_barrier_mem[4] == "4"
end

# A loop around a `try` computes its values again in each round. If LLVM rotated the loop, that
# would be between a second `setjmp` and the call that throws, so the handler could find the new
# value. Here they are used directly behind the handler, because the `try` was inlined.
@noinline handler_throw(b::Bool) = b ? error() : nothing
@noinline handler_maythrow(x, b::Bool) = b ? error() : x
@inline function handler_try(f::F, i::Int, b::Bool) where {F}
    try
        handler_maythrow(f(i), b)
    catch
        nothing
    end
end
function handler_rounds(f::F, x::T, n::Int) where {F, T}
    q = r = x
    for i in 1:n
        s = handler_try(f, i, i == n)
        s === nothing && return (q, r)
        q = r
        r = s
    end
end
# the values are made in the body, so that LLVM can take them apart
@inline function handler_try_inline(f::F, i::Int, b::Bool) where {F}
    try
        r = f(handler_maythrow(i, false))
        handler_throw(b)
        r
    catch
        nothing
    end
end
function handler_rounds_inline(f::F, x::T, n::Int) where {F, T}
    p = q = r = x
    for i in 1:n
        s = handler_try_inline(f, i, i == n)
        s === nothing && return (p, q, r)
        p = q
        q = r
        r = s
    end
end
# the `try` is written out, and its handler uses the value
function handler_rounds_written(x::T, n::Int) where {T}
    q = r = x
    for i in 1:n
        s = try
            handler_maythrow(x + 10i, i == n)
        catch
            return q
        end
        q = r
        r = s
    end
end
# `c` is the same in each round, but LLVM may use `q` for it, which is not
@inline handler_assume(b::Bool) = Base.llvmcall(("""
    declare void @llvm.assume(i1)
    define void @entry(i8 %0) alwaysinline {
        %2 = trunc i8 %0 to i1
        call void @llvm.assume(i1 %2)
        ret void
    }""", "entry"), Cvoid, Tuple{Bool}, b)
@noinline handler_effect(r::Ref{Int}, i::Int) = (r[] += i; nothing)
function handler_rounds_assume(q::Int, r::Int, a::Int, b::Int, n::Int, effect::Ref{Int})
    i = 0
    while true
        i += 1
        handler_effect(effect, i)
        c = Core.Intrinsics.udiv_int(a, b)
        handler_assume(q === c)
        s = handler_try(identity, i, i == n)
        s === nothing && return c
        q = r
        r = s
    end
end
# an object that only `GC.@preserve` keeps alive for the handler; no path ends the preserved region
mutable struct HandlerObject
    t::NTuple{9,Int}
end
handler_ptr(m::HandlerObject) = Ptr{Int}(pointer_from_objref(m))
@noinline handler_object(i::Int) = HandlerObject(ntuple(j -> 100i + j, 9))
@noinline handler_ptr_noinline(r::HandlerObject) = handler_ptr(r)
@noinline handler_note(refs::Vector{WeakRef}, r::HandlerObject) = (push!(refs, WeakRef(r)); nothing)
@noinline handler_last_alive(refs::Vector{WeakRef}) = (GC.gc(); refs[end].value !== nothing)
function handler_rounds_preserved(n::Int, refs::Vector{WeakRef})
    r = handler_object(0)
    handler_note(refs, r)
    i = 0
    while true
        i += 1
        GC.@preserve r begin
            p = handler_ptr_noinline(r)
            s = try
                x = handler_object(i)
                handler_throw(i == n)
                handler_note(refs, x)
                x
            catch
                return handler_last_alive(refs) && unsafe_load(p, 3)
            end
            r = s
            continue
        end
    end
end
# an inner `try` that throws again, in a loop that goes on
function handler_rounds_nested(n::Int)
    log = Tuple{Float64,Float64}[]
    q = r = 0.5
    for i in 1:n
        s = try
            try
                handler_maythrow(i + 0.5, i % 2 == 0)
            catch
                push!(log, (q, r))
                handler_maythrow(-r, i % 4 == 0)
            end
        catch
            push!(log, (q, r))
            2r
        end
        q = r
        r = s
    end
    return log
end
struct HandlerPair{T}
    a::Float64
    b::T
end
@testset "values of a loop in a `try`" begin
    @testset "$(typeof(f(1))), $(typeof(f(2)))" for f in Any[
            i -> i,
            i -> i + 0.5,
            i -> Int128(i) << 70,
            i -> ntuple(j -> VecElement(i + 10.0j), 4),
            i -> string(i),
            i -> (i + 0.5, i + 1.5),
            i -> ntuple(j -> i + 10j, 9),
            i -> HandlerPair{Any}(i, Ref(i)),
            i -> i % 2 == 0 ? i : i + 0.5,
            i -> i % 2 == 0 ? i : [i],
            i -> i % 2 == 0 ? i : HandlerPair(1.0i, string(i))]
        for n in 1:8
            v(k) = f(max(n - k, 0)) # what was assigned `k` rounds ago
            @test string(Base.invokelatest(handler_rounds, f, f(0), n)) == string((v(2), v(1)))
            @test string(Base.invokelatest(handler_rounds_inline, f, f(0), n)) == string((v(3), v(2), v(1)))
        end
    end
    @test [Base.invokelatest(handler_rounds_preserved, n, WeakRef[]) for n in 1:5] == [3, 103, 203, 303, 403]
    @test Base.invokelatest(handler_rounds_nested, 8) ==
        [(0.5, 1.5), (-1.5, 3.5), (-1.5, 3.5), (7.0, 5.5), (-5.5, 7.5), (-5.5, 7.5)]
    @test [Base.invokelatest(handler_rounds_written, 1, n) for n in 1:5] == [1, 1, 11, 21, 31]
    @test [Base.invokelatest(handler_rounds_written, 1.5, n) for n in 1:5] == [1.5, 1.5, 11.5, 21.5, 31.5]
    @test [Base.invokelatest(handler_rounds_assume, 9, 9, 18, 2, n, Ref(0)) for n in 1:2] == [9, 9]
    # LLVM must not duplicate the `setjmp`
    for (f, t) in Any[(handler_rounds, (typeof(identity), Int, Int)),
                      (handler_rounds_written, (Float64, Int)),
                      (handler_rounds_assume, (Int, Int, Int, Int, Int, typeof(Ref(0))))]
        @test count(r"call i32 @\w*setjmp", get_llvm(f, t)) == 1
    end
end
