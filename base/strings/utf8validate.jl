# This file is a part of Julia. License is MIT: https://julialang.org/license

# UTF-8 validation with byte shuffles, after J. Keiser and D. Lemire, "Validating
# UTF-8 In Less Than One Instruction Per Byte" (2021). The loops follow the
# validators of the simdutf library.

@static if Sys.ARCH === :x86_64 || Sys.ARCH === :aarch64

const _UTF8Block{N} = NTuple{N,VecElement{UInt8}}

let
    # Each table maps a nibble to a mask of the errors below. The three masks are
    # intersected for each pair of adjacent bytes. Bits 0 to 6 flag errors.
    # Bit 7 marks two consecutive continuation bytes.
    TOO_SHORT = 0x01      # a lead byte followed by a lead or ASCII byte
    TOO_LONG = 0x02       # an ASCII byte followed by a continuation byte
    OVERLONG_3 = 0x04     # 0xe0 followed by a byte below 0xa0
    TOO_LARGE = 0x08      # 0xf4 followed by a byte above 0x8f
    SURROGATE = 0x10      # 0xed followed by a byte above 0x9f
    OVERLONG_2 = 0x20     # 0xc0 or 0xc1
    TOO_LARGE_1000 = 0x40 # 0xf5 and above
    OVERLONG_4 = 0x40     # 0xf0 followed by a byte below 0x90
    TWO_CONTS = 0x80      # two continuation bytes; correct after a 3 or 4 byte lead
    CARRY = TOO_SHORT | TOO_LONG | TWO_CONTS
    # indexed by the high nibble of the previous byte
    prev_high = UInt8[fill(TOO_LONG, 8); fill(TWO_CONTS, 4); TOO_SHORT | OVERLONG_2; TOO_SHORT;
                      TOO_SHORT | OVERLONG_3 | SURROGATE;
                      TOO_SHORT | TOO_LARGE | TOO_LARGE_1000 | OVERLONG_4]
    # indexed by the low nibble of the previous byte
    prev_low = UInt8[CARRY | OVERLONG_3 | OVERLONG_2 | OVERLONG_4; CARRY | OVERLONG_2; CARRY; CARRY;
                     CARRY | TOO_LARGE; fill(CARRY | TOO_LARGE | TOO_LARGE_1000, 8);
                     CARRY | TOO_LARGE | TOO_LARGE_1000 | SURROGATE;
                     fill(CARRY | TOO_LARGE | TOO_LARGE_1000, 2)]
    # indexed by the high nibble of the current byte
    cur_high = UInt8[fill(TOO_SHORT, 8);
                     TOO_LONG | OVERLONG_2 | TWO_CONTS | OVERLONG_3 | TOO_LARGE_1000 | OVERLONG_4;
                     TOO_LONG | OVERLONG_2 | TWO_CONTS | OVERLONG_3 | TOO_LARGE;
                     fill(TOO_LONG | OVERLONG_2 | TWO_CONTS | SURROGATE | TOO_LARGE, 2);
                     fill(TOO_SHORT, 4)]

    ir_vec(xs) = "<" * join(("i8 $(Int(x))" for x in xs), ", ") * ">"
    # Vector length, CPU feature and table lookup of each version. Every
    # AArch64 CPU has the lookup.
    versions = Sys.ARCH === :x86_64 ?
        ((64, :avx512bw, "llvm.x86.avx512.pshuf.b.512"),
         (32, :avx2, "llvm.x86.avx2.pshuf.b"),
         (16, :ssse3, "llvm.x86.ssse3.pshuf.b.128")) :
        ((16, nothing, "llvm.aarch64.neon.tbl1.v16i8"),)
    for (N, feature, pshufb) in versions
        V = "<$N x i8>"
        T = _UTF8Block{N}
        splat(x) = ir_vec(fill(x, N))
        table(t) = ir_vec(repeat(t, N ÷ 16))
        # the block that starts `k` bytes before `%in`
        shifted(k) = "shufflevector $V %prev, $V %in, <$N x i32> <" *
                     join(("i32 $(N - k + i)" for i in 0:N-1), ", ") * ">"
        # Nonzero bytes mark errors in `%in`. `%prev` is the block before it.
        check_ir = """
        declare $V @$pshufb($V, $V)
        declare $V @llvm.usub.sat.v$(N)i8($V, $V)
        define $V @entry($V %in, $V %prev) #0 {
          %prev1 = $(shifted(1))
          %prev2 = $(shifted(2))
          %prev3 = $(shifted(3))
          %prev1_high = lshr $V %prev1, $(splat(4))
          %allowed1 = call $V @$pshufb($V $(table(prev_high)), $V %prev1_high)
          %prev1_low = and $V %prev1, $(splat(15))
          %allowed2 = call $V @$pshufb($V $(table(prev_low)), $V %prev1_low)
          %in_high = lshr $V %in, $(splat(4))
          %allowed3 = call $V @$pshufb($V $(table(cur_high)), $V %in_high)
          %allowed12 = and $V %allowed1, %allowed2
          %errors = and $V %allowed12, %allowed3
          ; The earlier lead bytes say whether two consecutive continuation
          ; bytes are expected here. The xor flags a mismatch.
          %lead3 = call $V @llvm.usub.sat.v$(N)i8($V %prev2, $V $(splat(0xe0 - 0x80)))
          %lead4 = call $V @llvm.usub.sat.v$(N)i8($V %prev3, $V $(splat(0xf0 - 0x80)))
          %lead34 = or $V %lead3, %lead4
          %needs_cont = and $V %lead34, $(splat(0x80))
          %result = xor $V %needs_cont, %errors
          ret $V %result
        }
        attributes #0 = { alwaysinline }
        """
        # Nonzero if the block ends inside a character: a lead byte of a 4 byte
        # character in the last three bytes, of 3 bytes in the last two, or any
        # lead byte at the end.
        incomplete_ir = """
        declare $V @llvm.usub.sat.v$(N)i8($V, $V)
        define $V @entry($V %in) #0 {
          %r = call $V @llvm.usub.sat.v$(N)i8($V %in, $V $(ir_vec([fill(0xff, N - 3); 0xef; 0xdf; 0xbf])))
          ret $V %r
        }
        attributes #0 = { alwaysinline }
        """
        any_ir(pred) = """
            %c = icmp $pred $V %0, zeroinitializer
            %b = bitcast <$N x i1> %c to i$N
            %r = icmp ne i$N %b, 0
            %z = zext i1 %r to i8
            ret i8 %z"""
        @eval begin
            @inline function _utf8_check(v::$T, prev::$T)
                # The feature check folds separately for each CPU target. A target
                # without this feature compiles only the assertion failure.
                $(feature === nothing ? nothing : :(@assert @cpu_supports x86_64 $feature))
                return llvmcall(($check_ir, "entry"), $T, Tuple{$T,$T}, v, prev)
            end
            @inline _utf8_incomplete(v::$T) = llvmcall(($incomplete_ir, "entry"), $T, Tuple{$T}, v)
            @inline _utf8_load(::Type{$T}, p::Ptr{UInt8}) =
                llvmcall($"%v = load $V, ptr %0, align 1\nret $V %v", $T, Tuple{Ptr{UInt8}}, p)
            @inline _utf8_or(a::$T, b::$T) =
                llvmcall($"%r = or $V %0, %1\nret $V %r", $T, Tuple{$T,$T}, a, b)
            @inline _utf8_any_nonascii(a::$T) = llvmcall($(any_ir("slt")), Bool, Tuple{$T}, a)
            @inline _utf8_any_nonzero(a::$T) = llvmcall($(any_ir("ne")), Bool, Tuple{$T}, a)
        end
        # bit `k` is set if byte `k` is not ASCII
        N < 64 && @eval @inline _utf8_nonascii_mask(a::$T) = llvmcall($"""
            %c = icmp slt $V %0, zeroinitializer
            %b = bitcast <$N x i1> %c to i$N
            %z = zext i$N %b to i64
            ret i64 %z""", UInt64, Tuple{$T}, a)
    end
    # Load the bytes selected by `mask`, with zeros for the others. Bytes that
    # are not selected are not accessed.
    maskload_ir = """
    declare <64 x i8> @llvm.masked.load.v64i8.p0(ptr, i32, <64 x i1>, <64 x i8>)
    define <64 x i8> @entry(ptr %p, i64 %mask) #0 {
      %m = bitcast i64 %mask to <64 x i1>
      %v = call <64 x i8> @llvm.masked.load.v64i8.p0(ptr %p, i32 1, <64 x i1> %m, <64 x i8> zeroinitializer)
      ret <64 x i8> %v
    }
    attributes #0 = { alwaysinline }
    """
    Sys.ARCH === :x86_64 && @eval @inline _utf8_maskload(p::Ptr{UInt8}, mask::UInt64) =
        llvmcall(($maskload_ir, "entry"), _UTF8Block{64}, Tuple{Ptr{UInt8},UInt64}, p, mask)
end

# A block is 64 bytes: one, two or four vectors.
@inline _utf8_load_block(::Type{_UTF8Block{N}}, p::Ptr{UInt8}) where {N} =
    ntuple(k -> _utf8_load(_UTF8Block{N}, p + (k - 1) * N), Val(64 ÷ N))
@inline _utf8_or(a::_UTF8Block) = a
@inline _utf8_or(a::T, b::T, c::T, d::T) where {T<:_UTF8Block} = _utf8_or(_utf8_or(a, b), _utf8_or(c, d))
@inline _utf8_nonascii_mask(a::T, b::T) where {T<:_UTF8Block{32}} =
    _utf8_nonascii_mask(a) | _utf8_nonascii_mask(b) << 32
@inline _utf8_nonascii_mask(a::T, b::T, c::T, d::T) where {T<:_UTF8Block{16}} =
    _utf8_nonascii_mask(a) | _utf8_nonascii_mask(b) << 16 |
    _utf8_nonascii_mask(c) << 32 | _utf8_nonascii_mask(d) << 48

@inline _utf8_check_vectors(err::T, prev::T) where {T<:_UTF8Block} = (err, prev)
@inline _utf8_check_vectors(err::T, prev::T, v::T, rest::T...) where {T<:_UTF8Block} =
    _utf8_check_vectors(_utf8_or(err, _utf8_check(v, prev)), v, rest...)

# Check one block. `prev` is the last vector of the last block that was not
# ASCII, and `incomplete` is nonzero if that block ended inside a character.
# An ASCII block skips the full check: it is only wrong after such an end.
# Returns the new `(err, prev, incomplete)` and whether the block was ASCII.
@inline function _utf8_check_block(block::NTuple{K,T}, err::T, prev::T, incomplete::T) where {K,T<:_UTF8Block}
    if !_utf8_any_nonascii(_utf8_or(block...))
        return _utf8_or(err, incomplete), prev, incomplete, true
    end
    err, prev = _utf8_check_vectors(err, prev, block...)
    return err, prev, _utf8_incomplete(prev), false
end

# 64-byte blocks of 16 or 32 byte vectors
@inline function _isvalid_utf8_blocks(p::Ptr{UInt8}, n::Int, ::Type{_UTF8Block{N}}) where {N}
    T = _UTF8Block{N}
    zerovec = ntuple(_ -> VecElement(0x00), Val(N))
    err = prev = incomplete = zerovec
    i = 0
    next_check = 1024
    # This leaves 1 to 64 bytes for the end.
    while i + 64 < n
        err, prev, incomplete, ascii = _utf8_check_block(_utf8_load_block(T, p + i), err, prev, incomplete)
        # Look for errors at the first block that is not ASCII, at most once
        # per 1024 bytes.
        if !ascii && i >= next_check
            _utf8_any_nonzero(err) && return false
            next_check = i + 1024
        end
        i += 64
    end
    if n >= 64 + N
        # Check the last 64 bytes of the input in place. Some were checked
        # before; they give the same result again.
        start = n - 64
        block = _utf8_load_block(T, p + start)
        if _utf8_nonascii_mask(block...) >> (i - start) != 0
            err, prev = _utf8_check_vectors(err, _utf8_load(T, p + start - N), block...)
            incomplete = _utf8_incomplete(prev)
        end
    elseif i < n
        # Pad the end with zeros.
        buf = Ref(ntuple(_ -> VecElement(0x00), Val(64)))
        GC.@preserve buf begin
            bp = Ptr{UInt8}(unsafe_convert(Ptr{_UTF8Block{64}}, buf))
            memcpy(bp, p + i, n - i)
            err, prev, incomplete, _ = _utf8_check_block(_utf8_load_block(T, bp), err, prev, incomplete)
        end
    end
    return !_utf8_any_nonzero(_utf8_or(err, incomplete))
end

@static if Sys.ARCH === :x86_64

# 64-byte vectors
@inline function _isvalid_utf8_blocks(p::Ptr{UInt8}, n::Int, ::Type{_UTF8Block{64}})
    T = _UTF8Block{64}
    zerovec = ntuple(_ -> VecElement(0x00), Val(64))
    err = prev = incomplete = zerovec
    i = 0
    # Move long inputs to a 64-byte boundary: check one block where the input
    # starts, then restart at the boundary inside it. The three bytes before
    # the boundary are all the state the next check needs.
    if n >= 2048
        misalignment = UInt(p) % Int % 64
        if 0 < misalignment <= 61
            err, _, _, _ = _utf8_check_block((_utf8_load(T, p),), err, prev, incomplete)
            i = 64 - misalignment
            prev = _utf8_maskload(p + i - 64, 0xe000000000000000)
            incomplete = _utf8_incomplete(prev)
        end
    end
    next_check = i + 1024
    while i + 64 <= n
        err, prev, incomplete, ascii = _utf8_check_block((_utf8_load(T, p + i),), err, prev, incomplete)
        # Look for errors at the first block that is not ASCII, at most once
        # per 1024 bytes.
        if !ascii && i >= next_check
            _utf8_any_nonzero(err) && return false
            next_check = i + 1024
        end
        i += 64
    end
    if i < n
        v = _utf8_maskload(p + i, typemax(UInt64) >> (64 - (n - i)))
        err, prev, incomplete, _ = _utf8_check_block((v,), err, prev, incomplete)
    end
    return !_utf8_any_nonzero(_utf8_or(err, incomplete))
end

# Each version returns `nothing` on a CPU target without the feature. The check is made
# here because the caller can be compiled for a different target than this code.
# 64-byte vectors are used on targets with AVX-512 BW and VBMI2. No VBMI2
# instruction is needed. The feature leaves out the first AVX-512 CPUs, which
# slow down for 64-byte vectors.
@noinline function _isvalid_utf8_avx512(p::Ptr{UInt8}, n::Int)
    ((@cpu_supports x86_64 avx512bw) && (@cpu_supports x86_64 avx512vbmi2)) || return nothing
    return _isvalid_utf8_blocks(p, n, _UTF8Block{64})
end
@noinline function _isvalid_utf8_avx2(p::Ptr{UInt8}, n::Int)
    (@cpu_supports x86_64 avx2) || return nothing
    return _isvalid_utf8_blocks(p, n, _UTF8Block{32})
end
@noinline function _isvalid_utf8_ssse3(p::Ptr{UInt8}, n::Int)
    (@cpu_supports x86_64 ssse3) || return nothing
    return _isvalid_utf8_blocks(p, n, _UTF8Block{16})
end

@inline function _isvalid_utf8_widest(p::Ptr{UInt8}, n::Int)
    valid = _isvalid_utf8_avx512(p, n)
    valid === nothing || return valid
    valid = _isvalid_utf8_avx2(p, n)
    valid === nothing || return valid
    return _isvalid_utf8_ssse3(p, n)
end

else # Sys.ARCH === :aarch64

_isvalid_utf8_neon(p::Ptr{UInt8}, n::Int) = _isvalid_utf8_blocks(p, n, _UTF8Block{16})
@inline _isvalid_utf8_widest(p::Ptr{UInt8}, n::Int) = _isvalid_utf8_neon(p, n)

end

# Storage whose bytes can be loaded through a pointer
const _UTF8Storage = Union{Vector{UInt8}, Memory{UInt8}, CodeUnits{UInt8,String},
                           CodeUnits{UInt8,SubString{String}}}

function _isvalid_utf8_simd(bytes::Union{_UTF8Storage, FastContiguousSubArray{UInt8,1,<:_UTF8Storage}},
                            first::Int, last::Int)
    n = last - first + 1
    n < 64 && return nothing
    GC.@preserve bytes begin
        p = pointer(bytes) + (first - firstindex(bytes))
        return _isvalid_utf8_widest(p, n)
    end
end

end # Sys.ARCH === :x86_64 || Sys.ARCH === :aarch64
