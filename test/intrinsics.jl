# This file is a part of Julia. License is MIT: https://julialang.org/license

# intrinsic functions

# For curmod_*
include("testenv.jl")
using InteractiveUtils: code_llvm

# bits types
@test isa((() -> Core.Intrinsics.bitcast(Ptr{Int8}, 0))(), Ptr{Int8})
@test isa(convert(Char, 65), Char)

truncbool(u) = reinterpret(UInt8, reinterpret(Bool, u))
@test truncbool(0x01) == 0x01
@test truncbool(0x02) == 0x00
@test truncbool(0x03) == 0x01

# runtime intrinsics
@testset "runtime intrinsics" begin
    @test Core.Intrinsics.add_int(1, 1) == 2
    @test Core.Intrinsics.sub_int(1, 1) == 0

    @test_throws ErrorException("fpext: output bitsize must be > input bitsize")    Core.Intrinsics.fpext(Float32, 1.0)
    @test_throws ErrorException("fpext: output bitsize must be > input bitsize")    Core.Intrinsics.fpext(Float32, 1.0)

    @test_throws ErrorException("fptrunc: output bitsize must be < input bitsize")  Core.Intrinsics.fptrunc(Int32, 0x0000_0000)
    @test_throws ErrorException("fptrunc: output bitsize must be < input bitsize")  Core.Intrinsics.fptrunc(Int64, 0x0000_0000)
    @test_throws ErrorException("fptrunc: output bitsize must be < input bitsize")  Core.Intrinsics.fptrunc(Float16, Float16(1.0))
    @test_throws ErrorException("fptrunc: output bitsize must be < input bitsize")  Core.Intrinsics.fptrunc(Core.BFloat16, Float16(1.0))
    @test_throws ErrorException("fptrunc: output bitsize must be < input bitsize")  Core.Intrinsics.fptrunc(Float32, Float16(1.0))
    @test_throws ErrorException("fptrunc: output bitsize must be < input bitsize")  Core.Intrinsics.fptrunc(Float32, 1.0f0)
    @test_throws ErrorException("fptrunc: output bitsize must be < input bitsize")  Core.Intrinsics.fptrunc(Float64, 1.0)

    let bf16_1 = Core.Intrinsics.bitcast(Core.BFloat16, 0x3f80)
        @test_throws ErrorException("fptrunc: output bitsize must be < input bitsize")  Core.Intrinsics.fptrunc(Core.BFloat16, bf16_1)
        @test_throws ErrorException("fptrunc: output bitsize must be < input bitsize")  Core.Intrinsics.fptrunc(Float16, bf16_1)
        @test_throws ErrorException("fptrunc: output bitsize must be < input bitsize")  Core.Intrinsics.fptrunc(Float32, bf16_1)
    end

    @test_throws ErrorException("ZExt: output bitsize must be > input bitsize")     Core.Intrinsics.zext_int(Int8, 0x00)
    @test_throws ErrorException("SExt: output bitsize must be > input bitsize")     Core.Intrinsics.sext_int(Int8, 0x00)
    @test_throws ErrorException("ZExt: output bitsize must be > input bitsize")     Core.Intrinsics.zext_int(Int8, 0x0000)
    @test_throws ErrorException("SExt: output bitsize must be > input bitsize")     Core.Intrinsics.sext_int(Int8, 0x0000)
    @test_throws ErrorException("Trunc: output bitsize must be < input bitsize")    Core.Intrinsics.trunc_int(Int8, 0x00)
    @test_throws ErrorException("Trunc: output bitsize must be < input bitsize")    Core.Intrinsics.trunc_int(Int16, 0x00)

    @test_throws ErrorException("add_float: runtime floating point intrinsics require both arguments to be Float16, BFloat16, Float32, or Float64") Core.Intrinsics.add_float(1, 2)
end

# issue #4581
primitive type Date4581{T} 64 end
let
    x = Core.Intrinsics.bitcast(Date4581{Int}, Int64(1234))
    xs = Date4581[x]
    ys = copy(xs)
    @test ys !== xs
    @test ys == xs
end

# issue #6591
function f6591(d)
    Core.Intrinsics.bitcast(Int64, d)
    return (f -> f(d))(identity)
end
let d = Core.Intrinsics.bitcast(Date4581{Int}, Int64(1))
    @test isa(f6591(d), Date4581)
end

# test functionality of non-power-of-2 primitive type constants
primitive type Int24 24 end
Int24(x::Int) = Core.Intrinsics.trunc_int(Int24, x)
Base.Int(x::Int24) = Core.Intrinsics.zext_int(Int, x)
let x, y, f
    x = Int24(Int(0x12345678)) # create something (via truncation)
    @test Int(0x345678) === Int(x)
    f() = Int24(Int(0x02468ace))
    y = f() # invoke llvm constant folding
    @test Int(0x468ace) === Int(y)
    @test x !== y
    @test string(y) == "$(curmod_prefix)Int24(0x468ace)"
end

@testset "non-standard integer widths" begin
    primitive type TestUInt24 24 end
    primitive type TestUInt40 40 end
    primitive type TestUInt48 48 end
    primitive type TestUInt5 5 end
    primitive type TestUInt17 17 end
    primitive type TestUInt63 63 end
    primitive type TestInt17 <: Signed 17 end
    primitive type TestInt63 <: Signed 63 end
    primitive type TestUInt129 129 end
    primitive type TestP24{T} 24 end
    primitive type TestUInt28 28 end

    @test Core.bitsizeof(TestUInt24) == 24
    @test Core.bitsizeof(TestUInt40) == 40
    @test Core.bitsizeof(TestUInt48) == 48
    @test Core.bitsizeof(TestUInt5) == 5
    @test Core.bitsizeof(TestUInt17) == 17
    @test Core.bitsizeof(TestUInt63) == 63

    x24 = Core.Intrinsics.trunc_int(TestUInt24, UInt64(0xffee_ddcc_bbaa_9988))
    @test Core.Intrinsics.zext_int(UInt64, x24) === 0x0000_0000_00aa_9988

    x40 = Core.Intrinsics.trunc_int(TestUInt40, UInt64(0xffee_ddcc_bbaa_9988))
    @test Core.Intrinsics.zext_int(UInt64, x40) === 0x0000_00cc_bbaa_9988

    x48 = Core.Intrinsics.trunc_int(TestUInt48, UInt64(0xffee_ddcc_bbaa_9988))
    @test Core.Intrinsics.zext_int(UInt64, x48) === 0x0000_ddcc_bbaa_9988

    x5 = Core.Intrinsics.trunc_int(TestUInt5, UInt16(0xffff))
    @test Core.Intrinsics.zext_int(UInt16, x5) === 0x001f

    x17 = Core.Intrinsics.trunc_int(TestUInt17, UInt32(0xffff_ffff))
    @test Core.Intrinsics.zext_int(UInt32, x17) === 0x0001_ffff

    # A whole primitive is loaded and stored at its full size: sizeof is 4 here,
    # so one i32 access rather than several sub-word ones.
    load17(p::Ptr{TestUInt17}) = unsafe_load(p)
    store17(p::Ptr{TestUInt17}, x::TestUInt17) = unsafe_store!(p, x)
    load_boxed17(x::Any) = Core.Intrinsics.zext_int(UInt32, x::TestUInt17)
    bitcast17(x::Any) = Core.Intrinsics.bitcast(TestInt17, x::TestUInt17)
    load_tuple17(x::Any) = x::Tuple{TestUInt17,TestUInt17}
    box17(x::TestUInt17) = Ref{Any}(x)[]
    objectid17(x::TestUInt17) = objectid(x) # spills x to a stack slot
    # global, for `@cfunction`; returns through sret
    @eval ret129(x::UInt128) = Core.Intrinsics.zext_int($TestUInt129, x)
    ccall129(p::Ptr{Cvoid}, x::UInt128) = ccall(p, TestUInt129, (UInt128,), x)
    # codegen does not know `T`, so it boxes the result with the runtime type
    ccallp24(@nospecialize(x::Vector{T}), p::Ptr{Cvoid}) where {T} = ccall(p, TestP24{T}, ())
    @eval cfunction129() = @cfunction(ret129, $TestUInt129, (UInt128,))
    ccall_narrow(p::Ptr{Cvoid}, x::TestInt17, y::TestUInt24, z::TestUInt28) =
        ccall(p, Cvoid, (TestInt17, TestUInt24, TestUInt28), x, y, z)
    # Under Revise these `code_llvm` queries can fail in InteractiveUtils'
    # reflective inference path before reaching the odd-bit lowering.
    if !isdefined(Main, :Revise)
        load_ir = sprint(io -> code_llvm(io, load17, Tuple{Ptr{TestUInt17}};
            debuginfo=:none, optimize=false))
        @test occursin(r"\bload i32\b", load_ir)
        @test occursin(r"\btrunc i32\b", load_ir)
        boxed_ir = sprint(io -> code_llvm(io, load_boxed17, Tuple{Any};
            debuginfo=:none, optimize=false))
        @test occursin(r"\bload i32\b", boxed_ir)
        @test occursin(r"\btrunc i32\b", boxed_ir)
        store_ir = sprint(io -> code_llvm(io, store17,
            Tuple{Ptr{TestUInt17}, TestUInt17}; debuginfo=:none, optimize=false))
        @test occursin(r"\bzext i17\b.*\bto i32\b", store_ir)
        @test occursin(r"\bstore i32\b", store_ir)
        box_ir = sprint(io -> code_llvm(io, box17, Tuple{TestUInt17};
            debuginfo=:none, optimize=false))
        @test occursin(r"\bstore i32\b", box_ir)
        objectid_ir = sprint(io -> code_llvm(io, objectid17, Tuple{TestUInt17};
            debuginfo=:none, optimize=false))
        @test occursin(r"\bstore i32\b", objectid_ir)
        store129 = Regex("\\bstore i$(8 * sizeof(TestUInt129))\\b")
        ret_ir = sprint(io -> code_llvm(io, ret129, Tuple{UInt128};
            debuginfo=:none, optimize=false))
        @test occursin(store129, ret_ir)
        ccall_ir = sprint(io -> code_llvm(io, ccall129, Tuple{Ptr{Cvoid}, UInt128};
            debuginfo=:none, optimize=false))
        @test occursin(store129, ccall_ir)
        ccallp24_ir = sprint(io -> code_llvm(io, ccallp24, Tuple{Vector, Ptr{Cvoid}};
            debuginfo=:none, optimize=false))
        @test occursin(r"\bstore i32\b", ccallp24_ir)
        # A C caller sizes an sret buffer by the C ABI, which may be less than
        # `sizeof`, so the wrapper writes only the value bytes. 32-byte results
        # return through sret on these architectures.
        if Sys.ARCH in (:x86_64, :aarch64)
            cfunction_ir = sprint(io -> code_llvm(io, cfunction129, Tuple{};
                debuginfo=:none, dump_module=true, optimize=false))
            wrapper = match(r"^define [^\n]*@jlcapi_ret129_.*?^}"ms, cfunction_ir).match
            @test occursin(r"\bstore i136\b", wrapper)
        end
        # Arguments narrower than 32 bits are extended by signedness, as for
        # `_BitInt(N)` in C, although `sizeof` rounds them up to 4. RISC-V
        # sign-extends everything stored in 4 bytes.
        narrow_ir = sprint(io -> code_llvm(io, ccall_narrow,
            Tuple{Ptr{Cvoid}, TestInt17, TestUInt24, TestUInt28}; debuginfo=:none, optimize=false))
        narrow_call = only(filter(contains("call void %\"p::Ptr\""), split(narrow_ir, '\n')))
        @test count("signext", narrow_call) == (Sys.ARCH === :riscv64 ? 3 : 1)
        @test count("zeroext", narrow_call) == (Sys.ARCH === :riscv64 ? 0 : 2)
        bitcast_ir = sprint(io -> code_llvm(io, bitcast17, Tuple{Any};
            debuginfo=:none, optimize=false))
        @test occursin(r"\bload i32\b", bitcast_ir)
        # The elements of a tuple take their full size too. On 32-bit targets
        # the tuple is returned through sret as a single memcpy instead, which
        # never materializes the elements.
        if Sys.WORD_SIZE == 64
            tuple_ir = sprint(io -> code_llvm(io, load_tuple17, Tuple{Any};
                debuginfo=:none, optimize=false))
            @test occursin(r"\bload \[2 x i32\]", tuple_ir)
            @test occursin(r"\btrunc i32\b", tuple_ir)
        end
    end

    # Round-trips through mutable fields, Memory, and field-modification
    # builtins (the non-atomic typed_store paths in codegen).
    mutable struct Mut17
        x::TestUInt17
    end
    u17(x) = Core.Intrinsics.trunc_int(TestUInt17, UInt32(x))
    let m = Mut17(u17(5))
        setfield!(m, :x, u17(6))
        @test getfield(m, :x) === u17(6)
        @test swapfield!(m, :x, u17(7)) === u17(6)
        @test getfield(m, :x) === u17(7)
        let r = replacefield!(m, :x, u17(7), u17(8))
            @test r.success && r.old === u17(7)
        end
        @test getfield(m, :x) === u17(8)
        @test modifyfield!(m, :x, (a, b) -> b, u17(9)).second === u17(9)
        @test getfield(m, :x) === u17(9)
    end
    let mem = Memory{TestUInt17}(undef, 3)
        for i = 1:3
            mem[i] = u17(0x1fff0 + i)
        end
        @test mem[1] === u17(0x1fff1) && mem[3] === u17(0x1fff3)
    end
    let t = (u17(1), u17(0x1ffff))
        @test t[1] === u17(1) && t[2] === u17(0x1ffff)
        @test Ref{Any}(t)[] === t
    end

    # Bits above the logical width belong to nobody: a load must drop them,
    # even when the memory was written by something other than codegen.
    let dirty = fill(0xff, 8)
        GC.@preserve dirty begin
            p = Ptr{TestUInt17}(pointer(dirty))
            @test Core.Intrinsics.zext_int(UInt32, unsafe_load(p)) === 0x0001_ffff
            @test unsafe_load(Ptr{Tuple{TestUInt17,TestUInt17}}(p)) ===
                (u17(0x1ffff), u17(0x1ffff))
        end
    end
    for (T, mask) in ((TestUInt5, 0x1f), (TestUInt17, 0x0001_ffff),
                      (TestUInt24, 0x00ff_ffff), (TestUInt40, 0x0000_00ff_ffff_ffff),
                      (TestUInt63, 0x7fff_ffff_ffff_ffff))
        dirty = fill(0xff, sizeof(T))
        v = GC.@preserve dirty ccall(:jl_new_bits, Any, (Any, Ptr{Cvoid}), T, pointer(dirty))
        @test Core.Intrinsics.zext_int(UInt64, v::T) == mask
        @test v::T === Core.Intrinsics.trunc_int(T, typemax(UInt64))
    end

    # sizeof rounds the value bytes up to a multiple of the alignment
    for (nb, sz) in ((1, 1), (2, 1), (5, 1), (8, 1), (9, 2), (17, 4), (24, 4), (25, 4),
                     (33, 8), (40, 8), (48, 8), (63, 8), (64, 8), (65, 16), (128, 16))
        T = Core.eval(@__MODULE__, :(primitive type $(Symbol("TestSz", nb)) $nb end;
                                     $(Symbol("TestSz", nb))))
        @test Core.bitsizeof(T) == nb
        @test sizeof(T) == sz
        @test sizeof(T) == Base.aligned_sizeof(T)
        @test Base.datatype_haspadding(T) == (nb != 8 * sz)
    end

    # A 1-bit primitive is not a Bool: boxing must keep its own type.
    primitive type TestUInt1 1 end
    box1(n::UInt8) = Ref{Any}(Core.Intrinsics.trunc_int(TestUInt1, n))[]
    let one = Ref(0x01)[], zero = Ref(0x00)[]
        @test box1(one) isa TestUInt1
        @test box1(one) === Core.Intrinsics.trunc_int(TestUInt1, one)
        @test box1(one) !== box1(zero)
    end
    # Bool keeps boxing to the `jl_true`/`jl_false` singletons, which `===` on
    # Bool depends on (`jl_pointer_egal`); `===` alone compares by value here,
    # so check the address. Both boxing paths: plain and via a union.
    addr(@nospecialize x) = ccall(:jl_value_ptr, Ptr{Cvoid}, (Any,), x)
    boxbool(b::Bool) = Ref{Any}(b)[]
    boxboolunion(x::Union{Bool,Int}) = Ref{Any}(x)[]
    let t = Ref(true)[], f = Ref(false)[]
        @test addr(boxbool(t)) === addr(true) && addr(boxbool(f)) === addr(false)
        @test addr(boxboolunion(t)) === addr(true) && addr(boxboolunion(f)) === addr(false)
    end

    # Runtime intrinsics ignore the bits above an operand's width, which may hold
    # anything there, and write them as zero in results. `===` ignores those bits,
    # but zeros keep memory and package images consistent, so check the bytes of
    # the box the runtime returns. The helpers take `@nospecialize` arguments: a
    # specialized method would receive the value unboxed and box it anew.
    rawbytes(@nospecialize x) = GC.@preserve x [unsafe_load(Ptr{UInt8}(addr(x)), i) for i in 1:sizeof(x)]
    highbits(@nospecialize x) = [b & ~(0xff >> (8 - clamp(Core.bitsizeof(typeof(x)) - 8(i - 1), 0, 8)))
                                 for (i, b) in enumerate(rawbytes(x))]
    dirty(T, bytes...) = (m = UInt8[bytes...];
                          GC.@preserve m Base.invokelatest(Core.Intrinsics.pointerref, Ptr{T}(pointer(m)), 1, 1))
    @test all(iszero, highbits(Base.invokelatest(Core.Intrinsics.sext_int, TestInt17, Int8(-1))))
    @test all(iszero, highbits(Base.invokelatest(Core.Intrinsics.sext_int, TestInt63, Int8(-1))))
    # out of range, so only the bits above the width are defined
    @test all(iszero, highbits(Base.invokelatest(Core.Intrinsics.fptoui, TestUInt17, 0x1p20)))
    let x = Base.invokelatest(Core.Intrinsics.flipsign_int, dirty(TestInt17, 0xfd, 0xff, 0xff, 0xff),
                              Core.Intrinsics.trunc_int(TestInt17, Int32(1)))
        @test x === Core.Intrinsics.trunc_int(TestInt17, Int32(-3))
        @test all(iszero, highbits(x))
    end
    let one17 = dirty(TestUInt17, 0x01, 0x00, 0xfe, 0x00), one24 = dirty(TestUInt24, 0x01, 0x00, 0x00, 0xff)
        @test Base.invokelatest(Core.Intrinsics.shl_int, UInt64(1), one17) === UInt64(2)
        @test Base.invokelatest(Core.Intrinsics.shl_int, UInt64(1), one24) === UInt64(2)
        @test Base.invokelatest(Core.Intrinsics.lshr_int, UInt64(4), one24) === UInt64(2)
    end
    # an amount wider than the shifted value shifts it all out, as in codegen (#63460)
    @test Base.invokelatest(Core.Intrinsics.shl_int, UInt8(1), UInt16(256)) === 0x00
    @test Base.invokelatest(Core.Intrinsics.lshr_int, UInt8(0x80), UInt16(257)) === 0x00
    @test Base.invokelatest(Core.Intrinsics.ashr_int, Int8(-128), UInt16(256)) === Int8(-1)
    @test Base.invokelatest(Core.Intrinsics.shl_int, Core.Intrinsics.trunc_int(TestUInt5, 0x01),
                            UInt16(256)) === Core.Intrinsics.trunc_int(TestUInt5, 0x00)
    # so does an amount of 2^width or more when the width is no C type's
    shl(x, y) = Core.Intrinsics.shl_int(x, y)
    lshr(x, y) = Core.Intrinsics.lshr_int(x, y)
    ashr(x, y) = Core.Intrinsics.ashr_int(x, y)
    for x in (Core.Intrinsics.trunc_int(TestUInt5, 0x01), Core.Intrinsics.trunc_int(TestUInt17, 0x0001ffff),
              Core.Intrinsics.trunc_int(TestInt17, Int32(-4)), Core.Intrinsics.trunc_int(TestUInt24, 0x00000001)),
        y in (UInt8(32), UInt8(33), UInt32(1 << 17 + 1), UInt32(1 << 24)),
        (f, op) in ((shl, Core.Intrinsics.shl_int), (lshr, Core.Intrinsics.lshr_int), (ashr, Core.Intrinsics.ashr_int))
        @test Base.invokelatest(op, x, y) === f(x, y)
    end
    # an amount that does not fit the width fills with the sign for `ashr_int`,
    # and the bits above the width of the result are zero
    let neg = Core.Intrinsics.trunc_int(TestInt17, Int32(-4)), pos = Core.Intrinsics.trunc_int(TestInt17, Int32(4))
        r = Base.invokelatest(Core.Intrinsics.ashr_int, neg, UInt32(0x20000))
        @test r === Core.Intrinsics.trunc_int(TestInt17, Int32(-1)) && all(iszero, highbits(r))
        @test Base.invokelatest(Core.Intrinsics.ashr_int, pos, UInt32(0x20000)) === Core.Intrinsics.trunc_int(TestInt17, Int32(0))
        @test Base.invokelatest(Core.Intrinsics.ashr_int, dirty(TestInt17, 0xfc, 0xff, 0xf1, 0xff), UInt32(0x20000)) ===
              Core.Intrinsics.trunc_int(TestInt17, Int32(-1))
    end

    # a runtime replace compares values, not the bits above their width
    mutable struct AtomicTestUInt5
        @atomic x::TestUInt5
    end
    let s = AtomicTestUInt5(Core.Intrinsics.trunc_int(TestUInt5, 0x1f))
        Base.invokelatest(setfield!, s, :x, dirty(TestUInt5, 0xff), :sequentially_consistent)
        @test Base.invokelatest(replacefield!, s, :x, Core.Intrinsics.trunc_int(TestUInt5, 0x1f),
                                Core.Intrinsics.trunc_int(TestUInt5, 0x00),
                                :sequentially_consistent, :sequentially_consistent).success
    end

    # The padding that rounding `sizeof` up to the alignment adds is zero in the
    # results of runtime intrinsics.
    let a = Core.Intrinsics.trunc_int(TestUInt24, 0x00123456),
        b = Core.Intrinsics.trunc_int(TestUInt24, 0x00000789)
        # fill recycled GC cells with all-ones, so an unwritten byte shows
        Base.donotdelete([Ref(typemax(UInt64)) for _ in 1:100_000])
        GC.gc(false)
        # byte 4 is the padding of the tuple's first field
        @test all(1:100) do _
            r = Base.invokelatest(Core.Intrinsics.checked_sadd_int, a, b)
            GC.@preserve r unsafe_load(Ptr{UInt8}(addr(r)), 4) == 0
        end
        @test all(iszero, highbits(Base.invokelatest(Core.Intrinsics.fptoui, TestUInt129, 3.0)))
    end
    # `compilerbarrier` hides the constant from inference, so codegen boxes the
    # folded LLVM constant
    const129() = Ref{Any}(Core.Intrinsics.zext_int(TestUInt129, Base.compilerbarrier(:const, 0x01)))[]
    @test rawbytes(const129()) == [0x01; zeros(UInt8, sizeof(TestUInt129) - 1)]

    x63 = Core.Intrinsics.trunc_int(TestUInt63, UInt64(0xffff_ffff_ffff_ffff))
    @test Core.Intrinsics.zext_int(UInt64, x63) === 0x7fff_ffff_ffff_ffff

    i17 = Core.Intrinsics.trunc_int(TestInt17, Int32(-1))
    @test Core.Intrinsics.sext_int(Int32, i17) === Int32(-1)
    i17min = Core.Intrinsics.trunc_int(TestInt17, Int32(-65536))
    @test Core.Intrinsics.sext_int(Int32, i17min) === Int32(-65536)

    i63 = Core.Intrinsics.trunc_int(TestInt63, Int64(-1))
    @test Core.Intrinsics.sext_int(Int64, i63) === Int64(-1)

    @test Core.Intrinsics.bitcast(TestUInt24, x24) === x24
    @test Core.Intrinsics.bitcast(TestUInt63, i63) === Core.Intrinsics.trunc_int(TestUInt63, typemax(UInt64))
    @test_throws ErrorException Core.Intrinsics.bitcast(TestUInt24, x40)
    @test_throws ErrorException Core.Intrinsics.bitcast(TestUInt63, x24)

    function compiled_sitofp(::Type{T}, x) where T
        Core.Intrinsics.sitofp(Float64, x)::Float64
    end
    function compiled_uitofp(::Type{T}, x) where T
        Core.Intrinsics.uitofp(Float64, x)::Float64
    end
    function compiled_fptosi(::Type{T}, x) where T
        Core.Intrinsics.fptosi(T, x)
    end
    function compiled_fptoui(::Type{T}, x) where T
        Core.Intrinsics.fptoui(T, x)
    end

    si17 = Core.Intrinsics.trunc_int(TestInt17, Int32(-12345))
    @test compiled_sitofp(TestInt17, si17) === -12345.0
    @test compiled_fptosi(TestInt17, -12345.0) === si17

    ui17 = Core.Intrinsics.trunc_int(TestUInt17, UInt32(54321))
    @test compiled_uitofp(TestUInt17, ui17) === 54321.0
    @test compiled_fptoui(TestUInt17, 54321.0) === ui17

    si63 = Core.Intrinsics.trunc_int(TestInt63, Int64(-(Int64(1) << 52) + 3))
    @test compiled_sitofp(TestInt63, si63) === -4.503599627370493e15
    @test compiled_fptosi(TestInt63, -4.503599627370493e15) === si63

    ui63 = Core.Intrinsics.trunc_int(TestUInt63, UInt64((UInt64(1) << 52) + 3))
    @test compiled_uitofp(TestUInt63, ui63) === 4.503599627370499e15
    @test compiled_fptoui(TestUInt63, 4.503599627370499e15) === ui63

    chain40 = Core.Intrinsics.trunc_int(TestUInt40, UInt64(0x0000_00aa_bbcc_ddee))
    chain24 = Core.Intrinsics.trunc_int(TestUInt24, chain40)
    chain17 = Core.Intrinsics.trunc_int(TestUInt17, chain24)
    @test Core.Intrinsics.zext_int(UInt64, chain24) === 0x0000_0000_00cc_ddee
    @test Core.Intrinsics.zext_int(UInt32, chain17) === 0x0000_ddee
    @test invokelatest(Core.Intrinsics.zext_int, UInt64, x63) === 0x7fff_ffff_ffff_ffff

    ref63 = Ref(ui63)
    @test ref63[] === ui63
    ref63[] = x63
    @test ref63[] === x63

    struct FieldWrap63
        x::TestUInt63
        y::UInt8
    end
    field_wrap = FieldWrap63(ui63, 0x12)
    @test field_wrap.x === ui63
    @test field_wrap.y === 0x12

    struct HashWrap63
        x::TestUInt63
    end
    hw1 = Ref(HashWrap63(Core.Intrinsics.trunc_int(TestUInt63, UInt64(1))))
    hw2 = Ref(HashWrap63(Core.Intrinsics.trunc_int(TestUInt63, UInt64(1))))
    GC.@preserve hw1 hw2 begin
        p2 = Ptr{UInt8}(Base.unsafe_convert(Ptr{HashWrap63}, hw2))
        unsafe_store!(p2 + 7, unsafe_load(p2 + 7) | 0x80)
    end
    @test hw1[] === hw2[]
    @test hash(hw1[]) == hash(hw2[])
    @test objectid(hw1[]) == objectid(hw2[])

    primitive type TestBits63 63 end
    bits63 = Core.Intrinsics.trunc_int(TestBits63, UInt64(0xffff_ffff_ffff_ffff))
    @test repr(bits63) == "$(curmod_prefix)TestBits63(0x7fffffffffffffff)"

    primitive type TestBits5 5 end
    primitive type TestBits6 6 end
    primitive type TestBits7 7 end
    @test repr(Core.Intrinsics.trunc_int(TestBits5, UInt8(1))) ==
        "$(curmod_prefix)TestBits5(0x01)"
    @test repr(Core.Intrinsics.trunc_int(TestBits6, UInt8(1))) ==
        "$(curmod_prefix)TestBits6(0x01)"
    @test repr(Core.Intrinsics.trunc_int(TestBits7, UInt8(1))) ==
        "$(curmod_prefix)TestBits7(0x01)"
end

# odd-bit primitive integers keep byte-rounded storage but logical bit widths
primitive type Int63 <: Signed 63 end
primitive type UInt63 <: Unsigned 63 end
Int63(x::Int64) = Core.Intrinsics.trunc_int(Int63, x)
Int63(x::Signed) = Core.Intrinsics.trunc_int(Int63, Int64(x))
UInt63(x::UInt64) = Core.Intrinsics.trunc_int(UInt63, x)
Base.Int64(x::Int63) = Core.Intrinsics.sext_int(Int64, x)
Base.UInt64(x::UInt63) = Core.Intrinsics.zext_int(UInt64, x)
let x = UInt63(0xc000_ba98_8765_4321), y = Int63(-1)
    @test sizeof(UInt63) == 8
    @test Core.bitsizeof(UInt63) == 63
    @test Core.bitsizeof(x) == 63
    @test Core.bitsizeof(Int64) == 64
    @test Core.bitsizeof(1.0) == 64
    @test UInt64(x) === 0x4000_ba98_8765_4321
    @test Int64(y) === Int64(-1)
    @test Int64(Int63(Int32(-1))) === Int64(-1)
    # Under Revise`, this `code_llvm` query can fail in InteractiveUtils'
    # reflective inference path before it reaches the actual odd-bit lowering.
    if !isdefined(Main, :Revise)
        id_u63(x::UInt63) = x
        ir = sprint(io -> code_llvm(io, id_u63, Tuple{UInt63}; debuginfo=:none))
        @test occursin(r"\bi63\b", ir)
    end
end

# bitsizeof is only defined for primitive types and their instances
@test Core.bitsizeof(true) == 1
@test Core.bitsizeof(C_NULL) == Sys.WORD_SIZE
for x in (Pair{Int32,Int16}, Tuple{UInt63}, Tuple{}, (), nothing, "abc", :abc, zeros(UInt8, 3),
          Memory{UInt8}(undef, 3), Union{Int8,Int16}, Ptr, Integer, Union{}, DataType)
    @test_throws ErrorException Core.bitsizeof(x)
end
@test_throws "Type Pair is not a primitive type" Core.bitsizeof(Pair{Int32,Int16})

# test nonsensical valid conversions and errors

compiled_addi(x, y) = Core.Intrinsics.add_int(x, y)
@test compiled_addi(C_NULL, C_NULL) === C_NULL
@test_throws ErrorException compiled_addi(C_NULL, 1)
@test_throws ErrorException ((x)->compiled_addi(Float64(x), x))(1)
@test ((x)->compiled_addi(Float64(x), Float64(x)))(2) === -0.0
@test compiled_addi(0.5, 5.0e-323) === 0.5000000000000011
@test_throws ErrorException compiled_addi(Int8(1), UInt8(1))
@test compiled_addi(UInt8(1), UInt8(2)) === UInt8(3)
@test_throws ErrorException compiled_addi(UInt8(1), UInt16(2))
@test compiled_addi(Float32(.125), Float32(10)) === 2.1267648f38
@test compiled_addi(true, true) === false

compiled_addf(x, y) = Core.Intrinsics.add_float(x, y)
@test_throws ErrorException compiled_addf(C_NULL, C_NULL)
@test_throws ErrorException compiled_addf(C_NULL, 1)
@test compiled_addf(0.5, 5.0e-323) === 0.5
@test_throws ErrorException compiled_addf(im, im)
@test_throws ErrorException compiled_addf(true, true)

function compiled_conv(::Type{T}, x) where T
    t = Core.Intrinsics.trunc_int(T, x)
    z = Core.Intrinsics.zext_int(typeof(x), t)
    s = Core.Intrinsics.sext_int(typeof(x), t)
    return (t, z, s)
end
@test compiled_conv(UInt32, Int64(0x8000_0000)) ==
    (0x80000000, Int64(0x80000000), -Int64(0x80000000))
@test compiled_conv(UInt32, UInt64(0xC000_BA98_8765_4321)) ==
    (0x87654321, 0x0000000087654321, 0xffffffff87654321)
@test compiled_conv(UInt63, UInt64(0xC000_BA98_8765_4321)) ==
    (UInt63(0x4000_BA98_8765_4321), 0x4000_BA98_8765_4321, 0xC000_BA98_8765_4321)
@test compiled_conv(Int63, Int64(-1)) ==
    (Int63(-1), typemax(Int64), -Int64(1))
@test_throws ErrorException compiled_conv(Bool, im)

function compiled_fptrunc(::Type{T}, x) where T
    return Core.Intrinsics.fptrunc(T, x)

end
#           1.234
#           0 01111111 00111011111001110110110
#   float32 0 01111111 00111011111001110110110
#   float16 0    01111 0011101111              (truncated/rtz)
#   float16 0    01111 0011110000              (round-to-nearest)
#  bfloat16 0 01111111 0011110                 (round-to-nearest)
@test compiled_fptrunc(Float16, 1.234) === reinterpret(Float16, 0b0_01111_0011110000)
# On arm64, LLVM gives an assertion failure when compiling this:
# LLVM ERROR: Cannot select: 0x106c8e570: bf16 = fp_round 0x106c8df50, TargetConstant:i64<0>, intrinsics.jl:114
#   0x106c8df50: f64,ch = CopyFromReg 0x104545960, Register:f64 %1
#     0x106c8dee0: f64 = Register %1
#   0x106c8e3b0: i64 = TargetConstant<0>
# In function: julia_compiled_fptrunc_3480
# @test compiled_fptrunc(Core.BFloat16, 1.234) === reinterpret(Core.BFloat16, 0b0_01111111_0011110)
@test compiled_fptrunc(Float32, 1.234) === 1.234f0
# Float32 to BFloat16 conversion must preserve subnormals (JuliaMath/BFloat16s.jl#125).
@noinline compiled_bfloat_fptrunc(x::Float32) = Core.Intrinsics.fptrunc(Core.BFloat16, x)
let x = reinterpret(Float32, 0x00400000) # 2^-127, exactly the bf16 subnormal 0x0040
    @test reinterpret(UInt16, compiled_bfloat_fptrunc(x)) === 0x0040
    @test reinterpret(UInt16, compiled_bfloat_fptrunc(-x)) === 0x8040
end
# BFloat16 values that are exactly halfway after rounding to Float32 must not double round
@test Base.invokelatest(Core.Intrinsics.fptrunc, Core.BFloat16, 1 + 0x1p-8 + 0x1p-40) === reinterpret(Core.BFloat16, 0x3f81)
# 1.75 * 0.578125 - 2^-40 is just below a BFloat16 halfway point
@test Base.invokelatest(Core.Intrinsics.fma_float, reinterpret.(Core.BFloat16, (0x3fe0, 0x3f14, 0xab80))...) === reinterpret(Core.BFloat16, 0x3f81)
@noinline compiled_fma(a, b, c) = Core.Intrinsics.fma_float(a, b, c)
let fma_cases = (
        (0x3fe0, 0x3f14, 0xab80) => 0x3f81, # rounds incorrectly via Float32
        (0x3fc0, 0x3f81, 0x8d80) => 0x3fc1, # 1.5 * (1 + 2^-7) is a halfway point, -2^-100 breaks the tie (lost in Float64)
        (0x5f80, 0x5fc0, 0xff7f) => 0x7f01, # 1.5 * 2^128 overflows Float32, but -floatmax(BFloat16) brings it back
    )
    for (args, res) in fma_cases
        a, b, c = reinterpret.(Core.BFloat16, args)
        @test compiled_fma(a, b, c) === reinterpret(Core.BFloat16, res)
        @test Base.invokelatest(Core.Intrinsics.fma_float, a, b, c) === reinterpret(Core.BFloat16, res)
    end
end
# integer to BFloat16 conversions must not double round through Float32
@noinline compiled_sitofp(::Type{T}, x) where {T} = Core.Intrinsics.sitofp(T, x)
@noinline compiled_uitofp(::Type{T}, x) where {T} = Core.Intrinsics.uitofp(T, x)
@test compiled_sitofp(Core.BFloat16, Int32(2^24 + 2^16 + 1)) === reinterpret(Core.BFloat16, 0x4b81)
@test compiled_sitofp(Core.BFloat16, -Int32(2^24 + 2^16 + 1)) === reinterpret(Core.BFloat16, 0xcb81)
@test compiled_uitofp(Core.BFloat16, UInt64(2)^60 + UInt64(2)^52 + 1) === reinterpret(Core.BFloat16, 0x5d81)
let vals = Any[Int8(-128), Int16(-32768), typemin(Int32), typemax(Int32), typemin(Int64), typemax(Int64),
               typemin(Int128), typemax(Int128), typemax(UInt32), typemax(UInt64), typemax(UInt128), 0, -1, 1]
    for T in (Int16, Int32, Int64, Int128, UInt16, UInt32, UInt64, UInt128), _ in 1:200
        # BFloat16 halfway points (9 significant bits, the last one set), and their neighbors
        h = T(rand(0x0101:0x0002:0x01ff)) << rand(0:8sizeof(T) - 9 - (T <: Signed))
        push!(vals, h, h - one(T), h + one(T))
        T <: Signed && push!(vals, -h, -h - one(T), -h + one(T))
    end
    for n in vals
        cvt = n isa Signed ? Core.Intrinsics.sitofp : Core.Intrinsics.uitofp
        compiled = n isa Signed ? compiled_sitofp : compiled_uitofp
        @test compiled(Core.BFloat16, n) === Base.invokelatest(cvt, Core.BFloat16, n)
    end
end
# 128-bit integer <-> Float16 conversions may lower to libcalls (e.g. `__floattihf`)
@noinline compiled_fptosi_f16(::Type{T}, x) where {T} = Core.Intrinsics.fptosi(T, x)
@noinline compiled_fptoui_f16(::Type{T}, x) where {T} = Core.Intrinsics.fptoui(T, x)
for n in Int128[0, 3, 2049, 2051, 65504, 65519, 65520, 65536, typemax(Int128)]
    @test compiled_sitofp(Float16, n) === Float16(n)
    @test compiled_sitofp(Float16, -n) === Float16(-n)
    @test compiled_uitofp(Float16, UInt128(n)) === Float16(UInt128(n))
end
@test compiled_sitofp(Float16, typemin(Int128)) === -Inf16
@test compiled_uitofp(Float16, typemax(UInt128)) === Inf16
# LLVM miscompiles negative f16 -> i128 on Win64 with avx512fp16 (zero-extends the i64 result):
# llvm/llvm-project#230703, fix in llvm/llvm-project#230779
fptosi_f16_i128_broken = Sys.iswindows() && Sys.ARCH === :x86_64 &&
    occursin("+avx512fp16", ccall(:jl_get_cpu_features, String, ()))
for x in Float16[0, 0.5, 2.5, 5, 2049, 65504]
    @test compiled_fptosi_f16(Int128, x) === trunc(Int128, x)
    @test compiled_fptosi_f16(Int128, -x) === trunc(Int128, -x) broken=(fptosi_f16_i128_broken && x >= 1)
    @test compiled_fptoui_f16(UInt128, x) === trunc(UInt128, x)
end
@static if Sys.ARCH === :x86_64 || Sys.ARCH === :i686
    script = """
        using InteractiveUtils
        @noinline f(x::Float32) = Core.Intrinsics.fptrunc(Core.BFloat16, x)
        code_native(stdout, f, (Float32,); debuginfo=:none, dump_module=false)
    """
    for cpu_target in ("native,+avx512bf16,+avx512vl", "native,+avxneconvert")
        asm = read(`$(Base.julia_cmd(; cpu_target)) --startup-file=no -e $script`, String)
        @test !occursin("vcvtneps2bf16", asm)
    end
end
@test_throws ErrorException compiled_fptrunc(Float64, 1.234f0)
@test_throws ErrorException compiled_fptrunc(Int32, 1.234)
@test_throws ErrorException compiled_fptrunc(Float32, 1234)

function compiled_fpext(::Type{T}, x) where T
    return Core.Intrinsics.fpext(T, x)
end
#           1.234
#   float16 0    01111 0011110000
#           0 01111111 00111100000000000000000 = 1.234375

#           1.234
#   float32 0 01111111    00111011111001110110110
#   float64 0 01111111111 0011101111100111011011000000000000000000000000000000
#                         3be76c
@test compiled_fpext(Float32, reinterpret(Float16, 0b0_01111_0011110000)) === 1.234375f0
@test compiled_fpext(Float64, reinterpret(Float16, 0b0_01111_0011110000)) === 1.234375
@test compiled_fpext(Float64, 1.234f0) === 0x1.3be76cp0
@test_throws ErrorException compiled_fpext(Float16, Float16(1.0))
@test_throws ErrorException compiled_fpext(Float16, 1.0f0)
@test_throws ErrorException compiled_fpext(Float32, 1.0f0)
@test_throws ErrorException compiled_fpext(Float32, 1.0)
@test_throws ErrorException compiled_fpext(Float64, 1.0)

let f = Core.Intrinsics.ashr_int
    @test f(Int8(-17), 1) == -9
    @test f(Int32(-1), 33) == -1
    @test f(Int32(-1), -1) == -1
    @test f(Int32(-1), -10) == -1
    @test f(Int32(2), -1) == 0
end

const ReplaceType = ccall(:jl_apply_cmpswap_type, Any, (Any,), T) where T

@testset "elsize(::Type{<:Ptr})" begin
    @test Base.elsize(Ptr{Any}) == sizeof(Int)
    @test Base.elsize(Ptr{NTuple{3,Int8}}) == 3
    @test Base.elsize(Ptr{Cvoid}) == 0
    @test Base.elsize(Ptr{Base.RefValue{Any}}) == sizeof(Int)
    @test Base.elsize(Ptr{Int}) == sizeof(Int)
    @test_throws MethodError Base.elsize(Ptr)
    @test_throws ErrorException Base.elsize(Ptr{Ref{Int}})
    @test_throws ErrorException Base.elsize(Ptr{Ref})
    @test_throws ErrorException Base.elsize(Ptr{Complex})
end

# issue #29929
let p = Ptr{Nothing}(0)
    @test unsafe_store!(p, nothing) === C_NULL
    @test unsafe_load(p) === nothing
    @test unsafe_load(p, :sequentially_consistent) === nothing
    @test unsafe_store!(p, nothing, :sequentially_consistent) === p
    @test unsafe_swap!(p, nothing, :sequentially_consistent) === nothing
    @test unsafe_modify!(p, (i, j) -> j, nothing, :sequentially_consistent) === Pair(nothing, nothing)
    @test unsafe_replace!(p, nothing, nothing, :sequentially_consistent, :sequentially_consistent) === ReplaceType{Nothing}((nothing, true))
    @test unsafe_replace!(p, missing, nothing, :sequentially_consistent, :sequentially_consistent) === ReplaceType{Nothing}((nothing, false))
end

struct GhostStruct end
@test unsafe_load(Ptr{GhostStruct}(rand(Int))) === GhostStruct()
mutable struct EmptyMutable end
let load_atomic(p) = unsafe_load(p, :sequentially_consistent)
    @test load_atomic(Ptr{EmptyMutable}(0)) isa EmptyMutable
end

# `Ptr{Type{Union{}}}` is the same type as `Ptr{typeof(Union{})}`. Test the intrinsics in
# compiled code and, if the type isn't known, in the runtime.
for TT in (Ptr{Type{Union{}}}, Ptr)
    (function (r, x)
        p = r[]
        T = Type{Union{}}
        @test Core.Intrinsics.pointerref(p, 1, 1) === x
        @test Core.Intrinsics.pointerset(p, x, 1, 1) === p
        @test_throws TypeError Core.Intrinsics.pointerset(p, nothing, 1, 1)
        @test Core.Intrinsics.atomic_pointerref(p, :sequentially_consistent) === x
        @test Core.Intrinsics.atomic_pointerset(p, x, :sequentially_consistent) === p
        @test Core.Intrinsics.atomic_pointerswap(p, x, :sequentially_consistent) === x
        @test Core.Intrinsics.atomic_pointermodify(p, Returns(x), nothing, :sequentially_consistent) === Pair{T,T}(x, x)
        @test Core.Intrinsics.atomic_pointerreplace(p, x, x, :sequentially_consistent, :sequentially_consistent) === ReplaceType{T}((x, true))
        @test Core.Intrinsics.atomic_pointerreplace(p, nothing, x, :sequentially_consistent, :sequentially_consistent) === ReplaceType{T}((x, false))
    end)(Ref{TT}(Ptr{Type{Union{}}}(0)), Union{})
end

# macro to verify and compare the compiled output of an intrinsic with its runtime version
macro test_intrinsic(intr, args...)
    output = args[end]
    inputs = args[1:end-1]
    quote
        function f()
            $intr($(inputs...))
        end
        @test f() === Base.invokelatest($intr, $(inputs...))
        @test f() === $output
    end
end

macro test_intrinsic_pred(intr, args...)
    p = args[end]
    inputs = args[1:end-1]
    quote
        function f()
            $intr($(inputs...))
        end
        @test $(p)(Base.invokelatest($intr, $(inputs...)))
        @test $(p)(f())
    end
end

@testset "Float64 intrinsics" begin
    # unary
    @test_intrinsic Core.Intrinsics.abs_float Float64(-3.3) Float64(3.3)
    @test_intrinsic Core.Intrinsics.neg_float Float64(3.3) Float64(-3.3)

    # binary
    @test_intrinsic Core.Intrinsics.add_float Float64(3.3) Float64(2) Float64(5.3)
    @test_intrinsic Core.Intrinsics.sub_float Float64(3.3) Float64(2) Float64(1.2999999999999998)
    @test_intrinsic Core.Intrinsics.mul_float Float64(3.3) Float64(2) Float64(6.6)
    @test_intrinsic Core.Intrinsics.div_float Float64(3.3) Float64(2) Float64(1.65)
    @test_intrinsic Core.Intrinsics.max_float Float64(1.0) Float64(2.0) Float64(2.0)
    @test_intrinsic Core.Intrinsics.min_float Float64(1.0) Float64(2.0) Float64(1.0)

    # ternary
    @test_intrinsic Core.Intrinsics.fma_float Float64(3.3) Float64(4.4) Float64(5.5) Float64(20.02)
    @test_intrinsic Core.Intrinsics.muladd_float Float64(3.3) Float64(4.4) Float64(5.5) Float64(20.02)
    @test_intrinsic Core.Intrinsics.fma_float 0x1.0000000000001p0 1.25 0x1p-54 0x1.4000000000002p0
    @test 0x1.0000000000001p0*1.25+0x1p-54 === 0x1.4000000000001p0 # for comparison

    # boolean
    @test_intrinsic Core.Intrinsics.eq_float Float64(3.3) Float64(3.3) true
    @test_intrinsic Core.Intrinsics.eq_float Float64(3.3) Float64(2) false
    @test_intrinsic Core.Intrinsics.ne_float Float64(3.3) Float64(3.3) false
    @test_intrinsic Core.Intrinsics.ne_float Float64(3.3) Float64(2) true
    @test_intrinsic Core.Intrinsics.le_float Float64(3.3) Float64(3.3) true
    @test_intrinsic Core.Intrinsics.le_float Float64(3.3) Float64(2) false

    # conversions
    @test_intrinsic Core.Intrinsics.sitofp Float64 3 Float64(3.0)
    @test_intrinsic Core.Intrinsics.uitofp Float64 UInt(3) Float64(3.0)
    @test_intrinsic Core.Intrinsics.fptosi Int Float64(3.3) 3
    @test_intrinsic Core.Intrinsics.fptoui UInt Float64(3.3) UInt(3)

    # #57384
    @test_intrinsic Core.Intrinsics.fptosi Int 1.5 1
    @test_intrinsic Core.Intrinsics.fptosi Int128 1.5 Int128(1)
end

@testset "Float32 intrinsics" begin
    # unary
    @test_intrinsic Core.Intrinsics.abs_float Float32(-3.3) Float32(3.3)
    @test_intrinsic Core.Intrinsics.neg_float Float32(3.3) Float32(-3.3)
    @test_intrinsic Core.Intrinsics.fpext Float64 Float32(3.3) 3.299999952316284
    @test_intrinsic Core.Intrinsics.fptrunc Float32 Float64(3.3) Float32(3.3)

    # binary
    @test_intrinsic Core.Intrinsics.add_float Float32(3.3) Float32(2) Float32(5.3)
    @test_intrinsic Core.Intrinsics.sub_float Float32(3.3) Float32(2) Float32(1.3)
    @test_intrinsic Core.Intrinsics.mul_float Float32(3.3) Float32(2) Float32(6.6)
    @test_intrinsic Core.Intrinsics.div_float Float32(3.3) Float32(2) Float32(1.65)
    @test_intrinsic Core.Intrinsics.max_float Float32(1.0) Float32(2.0) Float32(2.0)
    @test_intrinsic Core.Intrinsics.min_float Float32(1.0) Float32(2.0) Float32(1.0)

    # ternary
    @test_intrinsic Core.Intrinsics.fma_float Float32(3.3) Float32(4.4) Float32(5.5) Float32(20.02)
    @test_intrinsic Core.Intrinsics.muladd_float Float32(3.3) Float32(4.4) Float32(5.5) Float32(20.02)
    @test_intrinsic Core.Intrinsics.fma_float Float32(0x1.000002p0) 1.25f0 Float32(0x1p-25) Float32(0x1.400004p0)
    @test Float32(0x1.000002p0)*1.25f0+Float32(0x1p-25) === Float32(0x1.400002p0) # for comparison


    # boolean
    @test_intrinsic Core.Intrinsics.eq_float Float32(3.3) Float32(3.3) true
    @test_intrinsic Core.Intrinsics.eq_float Float32(3.3) Float32(2) false
    @test_intrinsic Core.Intrinsics.ne_float Float32(3.3) Float32(3.3) false
    @test_intrinsic Core.Intrinsics.ne_float Float32(3.3) Float32(2) true
    @test_intrinsic Core.Intrinsics.le_float Float32(3.3) Float32(3.3) true
    @test_intrinsic Core.Intrinsics.le_float Float32(3.3) Float32(2) false

    # conversions
    @test_intrinsic Core.Intrinsics.sitofp Float32 3 Float32(3.0)
    @test_intrinsic Core.Intrinsics.uitofp Float32 UInt(3) Float32(3.0)
    @test_intrinsic Core.Intrinsics.fptosi Int Float32(3.3) 3
    @test_intrinsic Core.Intrinsics.fptoui UInt Float32(3.3) UInt(3)
end

function f16(sign, exp, sig)
    x = (sign&1)<<15 | (exp&((1<<5)-1))<<10 | sig&((1<<10)-1)
    return reinterpret(Float16, UInt16(x))
end
function f32(sign, exp, sig)
    x = (sign&1)<<31 | (exp&((1<<8)-1))<<23 | sig&((1<<23)-1)
    return reinterpret(Float32, UInt32(x))
end
function f64(sign, exp, sig)
    x = Int64(sign&1)<<31 | Int64(exp&((1<<11)-1))<<52 | sig&((Int64(1)<<52)-1)
    return reinterpret(Float64, UInt64(x))
end

@testset "Float16 intrinsics" begin
    # unary
    @test_intrinsic Core.Intrinsics.abs_float Float16(-3.3) Float16(3.3)
    @test_intrinsic Core.Intrinsics.neg_float Float16(3.3) Float16(-3.3)
    # See <https://github.com/JuliaLang/julia/issues/57130>
    @test_intrinsic Core.Intrinsics.fpext Float32 Float16(3.3) 3.3007812f0
    @test_intrinsic Core.Intrinsics.fpext Float64 Float16(3.3) 3.30078125
    @test_intrinsic Core.Intrinsics.fptrunc Float16 Float32(3.3) Float16(3.3)
    @test_intrinsic Core.Intrinsics.fptrunc Float16 Float64(3.3) Float16(3.3)

    # #57805 - cases where rounding Float64 -> Float32 -> Float16 would fail
    #     2^-25 * 0b1.0000000000000000000000000000000000000001 binary
    #   0 01111100110 0000000000000000000000000000000000000001000000000000
    #     2^-25 * 0b1.0                                        binary
    #   0    01100110 00000000000000000000000
    #     2^-14 * 0b0.0000000001 (subnormal)
    #   0       00000 0000000001 (correct)
    #   0       00000 0000000000 (incorrect)
    @test_intrinsic Core.Intrinsics.fptrunc Float16 0x1.0000000001p-25 Float16(6.0e-8)
    @test_intrinsic Core.Intrinsics.fptrunc Float16 -0x1.0000000001p-25 Float16(-6.0e-8)
    # Float64 -> Float32 rounds to one Float32 ulp above a Float16 subnormal midpoint
    @test_intrinsic Core.Intrinsics.fptrunc Float16 2.2917987282156105e-5 Float16(2.295e-5)

    # float_to_half/bfloat_to_float special cases
    @test_intrinsic Core.Intrinsics.fptrunc Float16 Inf32 Inf16
    @test_intrinsic Core.Intrinsics.fptrunc Float16 -Inf32 -Inf16
    @test_intrinsic Core.Intrinsics.fptrunc Float16 Inf64 Inf16
    @test_intrinsic Core.Intrinsics.fptrunc Float16 -Inf64 -Inf16

    # LLVM gives us three things that may happen to NaNs in an fptrunc on
    # "normal" platforms (x86, ARM):
    # - Return a canonical NaN (quiet, all-zero payload)
    # - Copy high bits of payload to output, and:
    #   - Set the quiet bit
    #   - Leave the quiet bit as-is.  This option isn't possible if doing so
    #     would result in an infinity (all-zero payload and quiet bit clear)
    #
    # We'll just test a NaN is returned at all.
    #
    # Refer to #49353 and https://llvm.org/docs/LangRef.html#floatnan

    # Canonical NaN
    @test_intrinsic_pred Core.Intrinsics.fptrunc Float16 NaN32 isnan
    @test_intrinsic_pred Core.Intrinsics.fptrunc Float16 NaN isnan
    # Quiet NaN
    @test_intrinsic_pred Core.Intrinsics.fptrunc Float16 f32(0, 0xff, 1<<22 | 1<<13) isnan
    @test_intrinsic_pred Core.Intrinsics.fptrunc Float16 f64(0, 0x7ff, Int64(1)<<51 | Int64(1)<<42) isnan
    # Signalling NaN that can be propagated to Float16
    @test_intrinsic_pred Core.Intrinsics.fptrunc Float16 f32(0, 0xff, 1<<13) isnan
    @test_intrinsic_pred Core.Intrinsics.fptrunc Float16 f64(0, 0x7ff, Int64(1)<<42) isnan
    # Signalling NaN that cannot be propagated to Float16
    @test_intrinsic_pred Core.Intrinsics.fptrunc Float16 f32(0, 0xff, 1) isnan
    @test_intrinsic_pred Core.Intrinsics.fptrunc Float16 f64(0, 0x7ff, 1) isnan

    # binary
    @test_intrinsic Core.Intrinsics.add_float Float16(3.3) Float16(2) Float16(5.3)
    @test_intrinsic Core.Intrinsics.sub_float Float16(3.3) Float16(2) Float16(1.301)
    @test_intrinsic Core.Intrinsics.mul_float Float16(3.3) Float16(2) Float16(6.6)
    @test_intrinsic Core.Intrinsics.div_float Float16(3.3) Float16(2) Float16(1.65)
    @test_intrinsic Core.Intrinsics.max_float Float16(1.0) Float16(2.0) Float16(2.0)
    @test_intrinsic Core.Intrinsics.min_float Float16(1.0) Float16(2.0) Float16(1.0)

    # ternary
    @test_intrinsic Core.Intrinsics.fma_float Float16(3.3) Float16(4.4) Float16(5.5) Float16(20.02)
    @test_intrinsic Core.Intrinsics.muladd_float Float16(3.3) Float16(4.4) Float16(5.5) Float16(20.02)
    @test_intrinsic Core.Intrinsics.fma_float Float16(0x1.004p0) Float16(1.25) Float16(0x1p-12) Float16(0x1.408p0)
    @test Float16(0x1.004p0)*Float16(1.25)+Float16(0x1p-12) === Float16(0x1.404p0) # for comparison
    # a*b+c rounded to Float32 is exactly halfway between two Float16 values
    @test_intrinsic Core.Intrinsics.fma_float Float16(-336.0) Float16(-37.25) Float16(0.0003653) Float16(1.252e4)
    # muladd must be either fma(x, y, z) or x*y + z, not a*b+c rounded to Float32 then to Float16
    let (x, y, z) = reinterpret.(Float16, (0x8d2e, 0x7258, 0x85fe))
        @test Base.invokelatest(Core.Intrinsics.muladd_float, x, y, z) === x * y + z
    end

    # boolean
    @test_intrinsic Core.Intrinsics.eq_float Float16(3.3) Float16(3.3) true
    @test_intrinsic Core.Intrinsics.eq_float Float16(3.3) Float16(2) false
    @test_intrinsic Core.Intrinsics.ne_float Float16(3.3) Float16(3.3) false
    @test_intrinsic Core.Intrinsics.ne_float Float16(3.3) Float16(2) true
    @test_intrinsic Core.Intrinsics.le_float Float16(3.3) Float16(3.3) true
    @test_intrinsic Core.Intrinsics.le_float Float16(3.3) Float16(2) false

    # conversions
    @test_intrinsic Core.Intrinsics.sitofp Float16 3 Float16(3.0)
    @test_intrinsic Core.Intrinsics.uitofp Float16 UInt(3) Float16(3.0)
    @test_intrinsic Core.Intrinsics.fptosi Int Float16(3.3) 3
    @test_intrinsic Core.Intrinsics.fptoui UInt Float16(3.3) UInt(3)
end

@testset "Float16 intrinsics (crt)" begin
    gnu_h2f_ieee(x::Float16) = ccall("julia__gnu_h2f_ieee", Float32, (Float16,), x)
    gnu_f2h_ieee(x::Float32) = ccall("julia__gnu_f2h_ieee", Float16, (Float32,), x)

    @test gnu_h2f_ieee(Float16(3.3)) == 3.3007812f0
    @test gnu_f2h_ieee(3.3f0) == Float16(3.3)
end

using Base.Experimental: @force_compile
@test_throws ConcurrencyViolationError("invalid atomic ordering") (@force_compile; Core.Intrinsics.atomic_fence(:u, :system)) === nothing
@test_throws ConcurrencyViolationError("invalid atomic ordering") (@force_compile; Core.Intrinsics.atomic_fence(Symbol("u", "x"), :system)) === nothing
@test_throws ConcurrencyViolationError("invalid atomic ordering") Core.Intrinsics.atomic_fence(Symbol("u", "x"), :system) === nothing
for order in (:not_atomic, :monotonic, :acquire, :release, :acquire_release, :sequentially_consistent)
    @test Core.Intrinsics.atomic_fence(order, :system) === nothing
    @test (order -> Core.Intrinsics.atomic_fence(order, :system))(order) === nothing
    @test Base.invokelatest(@eval () -> Core.Intrinsics.atomic_fence($(QuoteNode(order)), :system)) === nothing
end
@test Core.Intrinsics.atomic_pointerref(C_NULL, :sequentially_consistent) === nothing
@test (@force_compile; Core.Intrinsics.atomic_pointerref(C_NULL, :sequentially_consistent)) === nothing

primitive type Int256 <: Signed 256 end
Int256(i::Int) = Core.Intrinsics.sext_int(Int256, i)
primitive type Int512 <: Signed 512 end
Int512(i::Int) = Core.Intrinsics.sext_int(Int512, i)
function add(i::T, j)::T where {T}; return i + j; end
swap(i, j) = j

for TT in (Int8, Int16, Int32, Int64, Int128, Int256, Int512, Complex{Int32}, Complex{Int512}, Any)
    r = Ref{TT}(10)
    GC.@preserve r begin
        (@noinline function (::Type{TT}) where TT
            p = Base.unsafe_convert(Ptr{TT}, r)
            T(x) = convert(TT, x)
            S = UInt32
            if TT !== Any
                @test_throws TypeError Core.Intrinsics.atomic_pointerset(p, S(1), :sequentially_consistent)
                @test_throws TypeError Core.Intrinsics.atomic_pointerswap(p, S(2), :sequentially_consistent)
                @test_throws TypeError Core.Intrinsics.atomic_pointerreplace(p, T(10), S(3), :sequentially_consistent, :sequentially_consistent)
            end
            @test Core.Intrinsics.pointerref(p, 1, 1) === T(10) === r[]
            if sizeof(r) > 2*sizeof(Int)
                @test_throws ErrorException("atomic_pointerref: invalid pointer for atomic operation") unsafe_load(p, :sequentially_consistent)
                @test_throws ErrorException("atomic_pointerset: invalid pointer for atomic operation") unsafe_store!(p, T(1), :sequentially_consistent)
                @test_throws ErrorException("atomic_pointerswap: invalid pointer for atomic operation") unsafe_swap!(p, T(100), :sequentially_consistent)
                @test_throws ErrorException("atomic_pointermodify: invalid pointer for atomic operation") unsafe_modify!(p, add, T(1), :sequentially_consistent)
                @test_throws ErrorException("atomic_pointermodify: invalid pointer for atomic operation") unsafe_modify!(p, swap, S(1), :sequentially_consistent)
                @test_throws ErrorException("atomic_pointerreplace: invalid pointer for atomic operation") unsafe_replace!(p, T(100), T(2), :sequentially_consistent, :sequentially_consistent)
                @test_throws ErrorException("atomic_pointerreplace: invalid pointer for atomic operation") unsafe_replace!(p, S(100), T(2), :sequentially_consistent, :sequentially_consistent)
                @test Core.Intrinsics.pointerref(p, 1, 1) === T(10) === r[]
            else
                if TT !== Any
                    @test_throws TypeError Core.Intrinsics.atomic_pointermodify(p, swap, S(1), :sequentially_consistent)
                    @test_throws TypeError Core.Intrinsics.atomic_pointermodify(p, Returns(S(5)), T(10), :sequentially_consistent)
                end
                @test unsafe_load(p, :sequentially_consistent) === T(10)
                @test unsafe_store!(p, T(1), :sequentially_consistent) === p
                @test unsafe_load(p, :sequentially_consistent) === T(1)
                @test unsafe_replace!(p, T(1), T(100), :sequentially_consistent, :sequentially_consistent) === ReplaceType{TT}((T(1), true))
                @test unsafe_load(p, :sequentially_consistent) === T(100)
                @test unsafe_replace!(p, T(1), T(1), :sequentially_consistent, :sequentially_consistent) === ReplaceType{TT}((T(100), false))
                @test unsafe_load(p, :sequentially_consistent) === T(100)
                @test unsafe_modify!(p, add, T(1), :sequentially_consistent) === Pair{TT,TT}(T(100), T(101))
                @test unsafe_modify!(p, add, T(1), :sequentially_consistent) === Pair{TT,TT}(T(101), T(102))
                @test unsafe_load(p, :sequentially_consistent) === T(102)
                @test unsafe_swap!(p, T(103), :sequentially_consistent) === T(102)
                @test unsafe_replace!(p, S(100), T(2), :sequentially_consistent, :sequentially_consistent) === ReplaceType{TT}((T(103), false))
                @test unsafe_load(p, :sequentially_consistent) === T(103)
                @test unsafe_modify!(p, Returns(T(105)), nothing, :sequentially_consistent) === Pair{TT,TT}(T(103), T(105))
                @test unsafe_load(p, :sequentially_consistent) === T(105)
            end
            if TT === Any
                @test unsafe_modify!(p, swap, S(105), :sequentially_consistent) === Pair{TT,TT}(T(105), S(105))
                @test unsafe_load(p, :sequentially_consistent) === S(105)
                @test unsafe_store!(p, S(1), :sequentially_consistent) === p
                @test unsafe_swap!(p, S(100), :sequentially_consistent) === S(1)
                @test unsafe_replace!(p, T(100), S(2), :sequentially_consistent, :sequentially_consistent) === ReplaceType{TT}((S(100), false))
                @test unsafe_replace!(p, S(100), T(2), :sequentially_consistent, :sequentially_consistent) === ReplaceType{TT}((S(100), true))
                @test unsafe_load(p, :sequentially_consistent) === T(2)
            end
        end)(TT,)
    end
end

for TT in (Ptr{Nothing}, Ptr)
    r = Ref(nothing)
    GC.@preserve r begin
        p = Ref{TT}(Base.unsafe_convert(Ptr{Nothing}, r))
        (@noinline function (p::Ref)
            p = p[]
            S = UInt32
            @test_throws TypeError Core.Intrinsics.atomic_pointerset(p, S(1), :sequentially_consistent)
            @test_throws TypeError Core.Intrinsics.atomic_pointerswap(p, S(100), :sequentially_consistent)
            @test_throws TypeError Core.Intrinsics.atomic_pointerreplace(p, nothing, S(2), :sequentially_consistent, :sequentially_consistent)
            @test Core.Intrinsics.pointerref(p, 1, 1) === nothing === r[]
            @test_throws TypeError Core.Intrinsics.atomic_pointermodify(p, swap, S(1), :sequentially_consistent)
            @test_throws TypeError Core.Intrinsics.atomic_pointermodify(p, Returns(S(1)), nothing, :sequentially_consistent)
            @test Core.Intrinsics.atomic_pointerref(p, :sequentially_consistent) === nothing
            @test Core.Intrinsics.atomic_pointerset(p, nothing, :sequentially_consistent) === p
            @test Core.Intrinsics.atomic_pointerref(p, :sequentially_consistent) === nothing
            @test Core.Intrinsics.atomic_pointerreplace(p, nothing, nothing, :sequentially_consistent, :sequentially_consistent) === ReplaceType{Nothing}((nothing, true))
            @test Core.Intrinsics.atomic_pointerref(p, :sequentially_consistent) === nothing
            @test Core.Intrinsics.atomic_pointerreplace(p, S(1), nothing, :sequentially_consistent, :sequentially_consistent) === ReplaceType{Nothing}((nothing, false))
            @test Core.Intrinsics.atomic_pointerref(p, :sequentially_consistent) === nothing
            @test Core.Intrinsics.atomic_pointermodify(p, Returns(nothing), nothing, :sequentially_consistent) === Pair{Nothing,Nothing}(nothing, nothing)
            @test Core.Intrinsics.atomic_pointermodify(p, Returns(nothing), S(1), :sequentially_consistent) === Pair{Nothing,Nothing}(nothing, nothing)
            @test Core.Intrinsics.atomic_pointerref(p, :sequentially_consistent) === nothing
            @test Core.Intrinsics.atomic_pointerswap(p, nothing, :sequentially_consistent) === nothing
            @test Core.Intrinsics.atomic_pointerreplace(p, S(100), nothing, :sequentially_consistent, :sequentially_consistent) === ReplaceType{Nothing}((nothing, false))
            @test Core.Intrinsics.atomic_pointerref(p, :sequentially_consistent) === nothing
        end)(p,)
    end
end


mutable struct IntWrap <: Signed
    x::Int
end
Base.:(+)(a::IntWrap, b::Int) = IntWrap(a.x + b)
Base.:(+)(a::IntWrap, b::IntWrap) = IntWrap(a.x + b.x)
Base.show(io::IO, a::IntWrap) = print(io, "IntWrap(", a.x, ")")
(function()
    TT = IntWrap
    T(x) = convert(TT, x)
    r = Ref{TT}(10)
    p = Base.unsafe_convert(Ptr{TT}, r)
    GC.@preserve r begin
        S = UInt32
        @test_throws TypeError Core.Intrinsics.atomic_pointerset(p, S(1), :sequentially_consistent)
        @test_throws TypeError Core.Intrinsics.atomic_pointerswap(p, S(100), :sequentially_consistent)
        @test_throws TypeError Core.Intrinsics.atomic_pointerreplace(p, T(100), S(2), :sequentially_consistent, :sequentially_consistent)
        r2 = unsafe_load(p, 1)
        @test r2 isa IntWrap && r2.x === 10 === r[].x && r2 !== r[]
        @test_throws TypeError Core.Intrinsics.atomic_pointermodify(p, swap, S(1), :sequentially_consistent)
        r2 = unsafe_load(p, :sequentially_consistent)
        @test r2 isa IntWrap && r2.x === 10 === r[].x && r2 !== r[]
        @test unsafe_store!(p, T(1), :sequentially_consistent) === p
        r2 = unsafe_load(p, :sequentially_consistent)
        @test r2 isa IntWrap && r2.x === 1 === r[].x && r2 !== r[]
        r2, succ = unsafe_replace!(p, T(1), T(100), :sequentially_consistent, :sequentially_consistent)
        @test r2 isa IntWrap && r2.x === 1 && r[].x === 100 && r2 !== r[]
        @test succ
        r2 = unsafe_load(p, :sequentially_consistent)
        @test r2 isa IntWrap && r2.x === 100 === r[].x && r2 !== r[]
        r2, succ = unsafe_replace!(p, T(1), T(1), :sequentially_consistent, :sequentially_consistent)
        @test r2 isa IntWrap && r2.x === 100 === r[].x && r2 !== r[]
        @test !succ
        r2 = unsafe_load(p, :sequentially_consistent)
        @test r2 isa IntWrap && r2.x === 100 === r[].x && r2 !== r[]
        r2, r3 = unsafe_modify!(p, add, T(1), :sequentially_consistent)
        @test r2 isa IntWrap && r2.x === 100 !== r[].x && r2 !== r[]
        @test r3 isa IntWrap && r3.x === 101 === r[].x && r3 !== r[]
        r2, r3 = unsafe_modify!(p, add, T(1), :sequentially_consistent)
        @test r2 isa IntWrap && r2.x === 101 !== r[].x && r2 !== r[]
        @test r3 isa IntWrap && r3.x === 102 === r[].x && r3 !== r[]
        r2 = unsafe_load(p, :sequentially_consistent)
        @test r2 isa IntWrap && r2.x === 102 === r[].x && r2 !== r[]
        r2 = unsafe_swap!(p, T(103), :sequentially_consistent)
        @test r2 isa IntWrap && r2.x === 102 !== r[].x && r[].x == 103 && r2 !== r[]
        r2, succ = unsafe_replace!(p, S(100), T(2), :sequentially_consistent, :sequentially_consistent)
        @test r2 isa IntWrap && r2.x === 103 === r[].x && r2 !== r[]
        @test !succ
        r2 = unsafe_load(p, :sequentially_consistent)
        @test r2 isa IntWrap && r2.x === 103 === r[].x && r2 !== r[]
    end
end)()

@testset "issue #54548" begin
    @inline passthrough(ptr::Core.LLVMPtr{T,A}) where {T,A} = Base.llvmcall(("""
            define ptr addrspace(1) @entry(ptr addrspace(1) %0) #0 {
            entry:
                ret ptr addrspace(1) %0
            }

            attributes #0 = { alwaysinline }""", "entry"),
        Core.LLVMPtr{T,A}, Tuple{Core.LLVMPtr{T,A}}, ptr)
    f(gws) = passthrough(Core.bitcast(Core.LLVMPtr{UInt32,1}, gws))
    f(C_NULL)
end

# Test bitcast on union values with inline_roots (split representation)
@testset "bitcast union with inline_roots" begin
    struct BitcastMixedGC
        a::Vector{Int}
        b::Vector{Int}
        c::Vector{Float64}
        d::Int
    end
    @noinline function _bitcast_returns_union(x::Int)
        x == 0 && return BitcastMixedGC(Int[], Int[], Float64[], 0)
        x == 1 && return UInt(0)
        x == 2 && return Int(0)
        x == 3 && return C_NULL
        return nothing
    end
    function _bitcast_trigger(x::Int)
        val = _bitcast_returns_union(x)
        return Core.Intrinsics.bitcast(Ptr{Nothing}, val)
    end
    @test _bitcast_trigger(1) === Ptr{Nothing}(0)
    @test _bitcast_trigger(3) === Ptr{Nothing}(0)

@testset "bitcast float <-> pointer" begin
    # issue #63218: codegen used to emit inttoptr on a float operand and
    # abort in the LLVM verifier; coerce through an integer like the runtime does
    ptrbits = 8 * sizeof(Ptr{Cvoid})
    FT = ptrbits == 64 ? Float64 : Float32
    UIT = ptrbits == 64 ? UInt64 : UInt32
    x = Core.bitcast(FT, one(UIT))
    p = Core.bitcast(Core.LLVMPtr{UInt8,1}, x)
    y = Core.bitcast(FT, p)
    @test y === x
end
end

# Test unsafe_store! on union values with inline_roots (split representation)
@testset "pointerset union with inline_roots" begin
    struct PointersetMixedGC
        a::Vector{Int}
        b::Int
    end
    @noinline function _pointerset_returns_union(x::Int)
        x == 0 && return PointersetMixedGC(Int[1,2,3], 42)
        x == 1 && return UInt(0)
        return nothing
    end
    function _pointerset_trigger(x::Int)
        val = _pointerset_returns_union(x)::PointersetMixedGC
        p = Ptr{PointersetMixedGC}(Libc.malloc(2 * sizeof(PointersetMixedGC)))
        GC.@preserve val begin
            unsafe_store!(p, val, 1)
            unsafe_store!(p, val, 2)
            r1 = unsafe_load(p, 1)
            r2 = unsafe_load(p, 2)
        end
        Libc.free(p)
        return r1.a, r1.b, r2.a, r2.b
    end
    @test _pointerset_trigger(0) == (Int[1,2,3], 42, Int[1,2,3], 42)
end

# unsafe_load of inline immutables that hold only references, so no bits
# remain beside the inline_roots
@testset "pointerref of all-pointer structs" begin
    struct PointerrefOneRef
        x::Any
    end
    struct PointerrefThreeRefs
        a::String
        b::Any
        c::Vector{Int}
    end
    struct PointerrefRefAndBits
        a::Vector{Int}
        b::Int
    end
    _pointerref_load(v, i) = GC.@preserve v unsafe_load(pointer(v), i)
    for v in ([PointerrefOneRef("a"), PointerrefOneRef([1])],
              [PointerrefThreeRefs("a", 1, [1]), PointerrefThreeRefs("b", :c, [2, 3])],
              [("a",), ("b",)],
              [PointerrefRefAndBits([1], 2), PointerrefRefAndBits([3], 4)])
        @test Base.allocatedinline(eltype(v))
        for i in eachindex(v)
            @test _pointerref_load(v, i) === v[i]
        end
    end
end

# https://github.com/JuliaLang/julia/issues/61436
tofloat(x) = Core.Intrinsics.uitofp(Float64, x)
@test tofloat(UInt128(0)) == 0.0

# https://github.com/JuliaLang/julia/issues/61436
primitive type UIntN256 <: Unsigned 256 end
@test tofloat(reinterpret(UIntN256, (zeros(UInt8, 32)...,))) == 0.0

@testset "cpu_supports runtime fallback agrees with constant folding" begin
    CPUID = Base.BinaryPlatforms.CPUID
    @noinline runtime_cpu_supports(s::Symbol) = Core.Intrinsics.cpu_supports(s)
    function check(query::Symbol)
        folded = @eval () -> Core.Intrinsics.cpu_supports($(QuoteNode(query)))
        @test Base.invokelatest(folded) === runtime_cpu_supports(query)
    end
    for name in CPUID._codegen_feature_names()
        check(name)
    end
    # Feature lists, as the macro emits for CPU models; names of other architectures are skipped
    for cpu in ("generic", "x86-64-v3", "haswell", "sapphirerapids", "diamondrapids", "cortex-a78", "neoverse-v2")
        features = CPUID._cpu_model_features(cpu)
        features === nothing && continue
        query = Symbol(join(features, ','))
        check(query)
        @test runtime_cpu_supports(query) === all(runtime_cpu_supports, features)
    end
    # Features Julia deliberately keeps out of codegen always test false
    @static if Sys.ARCH === :x86_64
        for name in (:rdrnd, :rdseed, :xsaveopt, :avx512bf16, :avxneconvert, Symbol("avx10.1"), Symbol("avx10.2"))
            @test name in CPUID._codegen_feature_names()
            folded = @eval () -> Core.Intrinsics.cpu_supports($(QuoteNode(name)))
            @test !Base.invokelatest(folded)
            @test !runtime_cpu_supports(name)
        end
    end
    @test !runtime_cpu_supports(Symbol(""))
    @test !runtime_cpu_supports(Symbol("sse2,not_a_real_feature"))
    # Code for any target must use the runtime's hard-float calling convention (lp64d)
    @static if Sys.ARCH === :riscv64
        for cpu in ("generic", "generic-rv64")
            @test :d in CPUID._cpu_model_features(cpu)
        end
    end
end

@testset "Bool has one bit" begin
    outcome(f, args...) = try Base.invokelatest(f, args...) catch e; typeof(e) end
    # The runtime function and compiled code have to agree. `args` may start with a type.
    function check(op::Symbol, args...)
        T = args[1] isa Type ? args[1:1] : ()
        x = args[length(T)+1:end]
        vars = (:a, :b)[1:length(x)]
        compiled = @eval ($(vars...),) -> Core.Intrinsics.$op($(T...), $(vars...))
        runtime = getglobal(Core.Intrinsics, op)
        @test (op, args, outcome(runtime, args...)) === (op, args, outcome(compiled, x...))
    end
    for a in (false, true)
        for op in (:not_int, :neg_int, :ctpop_int, :ctlz_int, :cttz_int)
            check(op, a)
        end
        for op in (:add_int, :sub_int, :mul_int, :and_int, :or_int, :xor_int, :shl_int, :lshr_int,
                   :ashr_int, :eq_int, :ne_int, :slt_int, :ult_int, :sle_int, :ule_int, :flipsign_int,
                   :checked_sadd_int, :checked_uadd_int, :checked_ssub_int, :checked_usub_int,
                   :checked_smul_int, :checked_umul_int, :checked_sdiv_int, :checked_udiv_int,
                   :checked_srem_int, :checked_urem_int), b in (false, true)
            check(op, a, b)
        end
        for (op, T) in ((:sext_int, Int8), (:zext_int, Int8), (:sitofp, Float64), (:uitofp, Float64))
            check(op, T, a)
        end
    end
    for (op, x) in ((:trunc_int, 0x03), (:trunc_int, 2), (:fptosi, 0.7), (:fptoui, 0.7))
        check(op, Bool, x)
    end
    # `bitcast` also accepts the byte that a `Bool` is stored in, of which it only takes one bit
    for (T, x) in ((UInt8, true), (Int8, true), (UInt8, false), (Bool, 0x00), (Bool, 0x01), (Bool, 0x02), (Bool, Int8(-1)))
        check(:bitcast, T, x)
    end
    @test Core.bitcast(UInt8, true) === 0x01
    @test Core.bitcast(Bool, 0xff) === true
    # a type with more bits than a `Bool` has, but fewer than it is stored in
    T, u = TestUInt5, Core.Intrinsics.trunc_int(TestUInt5, 0x15)
    for (op, args, result) in ((:zext_int, (T, true), Core.Intrinsics.trunc_int(T, 0x01)),
                               (:trunc_int, (Bool, u), true),
                               (:trunc_int, (T, true), ErrorException),
                               (:zext_int, (Bool, u), ErrorException),
                               (:bitcast, (T, true), ErrorException),
                               (:bitcast, (Bool, u), ErrorException))
        check(op, args...)
        @test outcome(getglobal(Core.Intrinsics, op), args...) === result
        # Inference must not remove an unused call that throws.
        discard = @eval x -> (Core.Intrinsics.$op($(args[1]), x); :ok)
        @test outcome(discard, args[2]) === (result === ErrorException ? result : :ok)
    end
    # Its unused bits are no padding, unlike those of any other type.
    OneBit = @eval module $(gensym())
        primitive type Bool 1 end
    end
    @test !Base.datatype_haspadding(Bool)
    @test Base.datatype_haspadding(OneBit.Bool)
end

primitive type UnusedBits5 5 end
struct UnusedBitsField{T}; x::T; end
mutable struct UnusedBitsUnion{T}; x::Union{T,Nothing}; end
@testset "stores zero the unused bits" begin
    T = UnusedBits5
    x = Core.Intrinsics.trunc_int(T, 0x03)
    firstbyte(r) = GC.@preserve r unsafe_load(Ptr{UInt8}(pointer_from_objref(r)))
    dirty(r) = (GC.@preserve r unsafe_store!(Ptr{UInt8}(pointer_from_objref(r)), 0xe3); r)
    @noinline to_tuple!(to, from) = (to[] = (from[].x, 7); to)
    @noinline to_union!(to, from) = (to.x = from[].x; to)
    @noinline copy_union!(to, from) = (to.x = from.x; to)
    @noinline to_pointer!(to, from) = (GC.@preserve to unsafe_store!(Ptr{T}(pointer_from_objref(to)), from[].x); to)
    from = dirty(Ref(UnusedBitsField{T}(x)))
    @test firstbyte(to_tuple!(Ref((x, 0)), from)) === 0x03
    @test firstbyte(to_union!(UnusedBitsUnion{T}(nothing), from)) === 0x03
    @test firstbyte(copy_union!(UnusedBitsUnion{T}(nothing), dirty(UnusedBitsUnion{T}(x)))) === 0x03
    @test firstbyte(to_pointer!(Ref(x), from)) === 0x03
end

primitive type UnusedBits24 24 end # the padding is a whole byte
@testset "storing a returned tuple zeroes the padding of its elements" begin
    @noinline tuple2(r) = (r[], r[])
    @noinline store!(v, r) = (v[1] = tuple2(r); nothing)
    v = Memory{NTuple{2,UnusedBits24}}(undef, 1)
    GC.@preserve v begin
        p = Ptr{UInt32}(pointer(v))
        unsafe_store!(p, 0xffffffff, 1)
        unsafe_store!(p, 0xffffffff, 2)
        store!(v, Ref(Core.Intrinsics.trunc_int(UnusedBits24, 0x00123456)))
        @test (unsafe_load(p, 1), unsafe_load(p, 2)) === (0x00123456, 0x00123456)
    end
end

# Memory and C can hold a byte other than 0 or 1 for a `Bool`. Loads take the lowest bit, and
# stores and `ccall` arguments are always 0 or 1.
mutable struct BoolField; x::Bool; end
mutable struct BoolUnionField; x::Union{Bool,Nothing}; end
@testset "Bool with other bits set: $(repr(b))" for b in (0x02, 0x03, 0xfe, 0xff)
    setbyte!(r) = (GC.@preserve r unsafe_store!(Ptr{UInt8}(pointer_from_objref(r)), b); r)
    getbyte(r) = GC.@preserve r unsafe_load(Ptr{UInt8}(pointer_from_objref(r)))
    uses(x) = (UInt8(x), Int(x), x ? 1 : 2, !x, x === true, Core.bitcast(UInt8, x))
    @noinline load_field(r) = (x = r.x; x isa Bool ? uses(x) : nothing)
    @noinline load_index(t, i) = uses(t[i])
    @noinline copy_field!(to, from) = (x = from.x; x isa Bool && (to.x = x); to)
    byte = @cfunction(identity, UInt8, (UInt8,))
    @noinline from_c(b) = uses(ccall(byte, Bool, (UInt8,), b))
    @noinline to_c(r) = (x = r.x; x isa Bool ? ccall(byte, UInt8, (Bool,), x) : nothing)

    expected = uses(isodd(b))
    @test load_field(setbyte!(BoolField(false))) === expected
    @test load_field(setbyte!(BoolUnionField(false))) === expected
    @test load_index(reinterpret(NTuple{2,Bool}, [b, 0x00])[1], 1) === expected
    @test from_c(b) === expected
    @test to_c(setbyte!(BoolUnionField(false))) === b & 0x01
    @test getbyte(copy_field!(BoolField(iseven(b)), setbyte!(BoolUnionField(false)))) === b & 0x01
    vec = Ref(VecElement(false))
    GC.@preserve vec unsafe_store!(Ptr{UInt8}(pointer_from_objref(vec)), b)
    @noinline same(r, x) = r[] === x
    @test same(vec, VecElement(isodd(b)))
    @test !same(vec, VecElement(iseven(b)))
end

# `Bool` should work like any other type with one bit, except where this says otherwise
struct OneBitPadded{T}; a::T; b::Int; end
struct OneBitPacked{T}; a::T; b::UInt8; end
@testset "Bool compared to another type with one bit" begin
    OneBit = @eval module $(gensym())
        primitive type Bool 1 end
    end
    seq = :sequentially_consistent
    # a `T` whose first byte is `b`
    function dirty(T, b)
        r = Ref{T}()
        GC.@preserve r begin
            p = Ptr{UInt8}(pointer_from_objref(r))
            Libc.memset(p, 0, sizeof(T))
            unsafe_store!(p, b)
        end
        return r
    end
    firstbyte(r) = GC.@preserve r unsafe_load(Ptr{UInt8}(pointer_from_objref(r)))
    bits(x) = Core.Intrinsics.zext_int(UInt8, x)
    outcome(f, args...) = try Base.invokelatest(f, args...) catch err; typeof(err) end
    egal, replace!, id = Any[===, Core.Intrinsics.atomic_pointerreplace, objectid] # calls of these use the runtime
    @noinline compiled_egal(r, x) = r[] === x
    @noinline load(r) = bits(r[])
    @noinline copy!(to, from) = (to[] = from[]; to)
    byte = @cfunction(identity, UInt8, (UInt8,))
    to_c = Dict(T => @eval(r -> ccall($byte, UInt8, ($T,), r[])) for T in (Bool, OneBit.Bool))
    argtype(T) = String(match(r"\(i\d+", sprint(io -> code_llvm(io, identity, (T,); debuginfo=:none, raw=true))).match)
    same = [
        :bitsize => T -> Core.bitsizeof(T),
        :register => argtype,
        :load => T -> load(dirty(T, 0xfe)),
        :copy => T -> firstbyte(copy!(dirty(T, 0x00), dirty(T, 0x03))),
        :to_c => T -> to_c[T](dirty(T, 0x03)),
        :compiled_egal => T -> compiled_egal(dirty(T, 0x03), dirty(T, 0x01)[]),
        (Symbol(name, :_, W) => (T -> f(dirty(W{T}, 0x03), dirty(W{T}, 0x01)))
            for (name, f) in (:compiled_egal => (a, b) -> compiled_egal(a, b[]),)
            for W in (OneBitPadded, OneBitPacked))...,
        :egal => T -> egal(dirty(OneBitPadded{T}, 0x03)[], dirty(OneBitPadded{T}, 0x01)[]),
        :objectid => T -> id(dirty(OneBitPadded{T}, 0x03)[]) == id(dirty(OneBitPadded{T}, 0x01)[]),
        :replace => T -> begin
            r, x = dirty(T, 0x03), dirty(T, 0x01)[]
            res = GC.@preserve r replace!(Ptr{T}(pointer_from_objref(r)), x, x, seq, seq)
            (res.success, firstbyte(Ref(res)), firstbyte(r))
        end,
    ]
    @testset "$name" for (name, f) in same
        @test f(Bool) === f(OneBit.Bool)
    end
    # TODO: the runtime uses the memory of a struct as a whole if it has no other padding
    broken = [
        :egal => T -> egal(dirty(OneBitPacked{T}, 0x03)[], dirty(OneBitPacked{T}, 0x01)[]),
        :objectid => T -> id(dirty(OneBitPacked{T}, 0x03)[]) == id(dirty(OneBitPacked{T}, 0x01)[]),
    ]
    @testset "$name" for (name, f) in broken
        @test f(OneBit.Bool)
        @test_broken f(Bool)
    end
    different = [
        :sorting => T -> begin
            f, t = (Val{dirty(T, b)[]} for b in 0x00:0x01)
            Union{f,t}.a === Union{t,f}.a === f
        end,
        :haspadding => T -> Base.datatype_haspadding(T),
        :haspadding_struct => T -> Base.datatype_haspadding(OneBitPacked{T}),
        :vector => T -> Base.datatype_alignment(NTuple{4,VecElement{T}}),
        :bitcast => T -> outcome(Core.bitcast, UInt8, dirty(T, 0x01)[]),
        :reinterpret => T -> outcome(reinterpret, UInt16, (dirty(T, 0x01)[], dirty(T, 0x01)[])),
        :llvmcall => T -> outcome(@eval(x -> $bits(Base.llvmcall("ret i8 %0", $T, Tuple{$T}, x))), dirty(T, 0x01)[]),
    ]
    @testset "$name" for (name, f) in different
        @test f(Bool) !== f(OneBit.Bool)
    end
end
