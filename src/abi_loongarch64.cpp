// This file is a part of Julia. License is MIT: https://julialang.org/license

//===----------------------------------------------------------------------===//
//
// The ABI implementation used for LoongArch 64-bit targets.
//
//===----------------------------------------------------------------------===//
//
// The Procedure Call Standard can be found here:
// https://loongson.github.io/LoongArch-Documentation/LoongArch-ABI-EN.html
//
// This implementation is adapted from Julia's RISC-V ABI code (src/abi_riscv.cpp)
// because the calling conventions are very similar.
//
//===----------------------------------------------------------------------===//

struct ABI_LoongArchLayout : AbiLayout {

    // This layout is only selected on loongarch64.
    static const size_t XLen = 8;
    // FLen follows the compiler float ABI used to build the runtime.
#if defined(__loongarch_double_float)
    static const size_t FLen = 8;
#elif defined(__loongarch_single_float)
    static const size_t FLen = 4;
#elif defined(__loongarch_soft_float)
    static const size_t FLen = 0;
#else
    static const size_t FLen = 8; // non-host fallback
#endif
    static const int NumArgGPRs = 8; // a0-a7
    static const int NumArgFPRs = 8; // fa0-fa7

    // Classify the return first because an sret pointer consumes a GPR.
    int avail_gprs, avail_fprs;
    bool ret_classified = false;

    // Cache for the preferred LLVM type, computed in use_sret or needPassByRef
    // and reused by preferred_llvm_type to avoid recomputation.
    Type *cached_llvmtype = NULL;

    ABI_LoongArchLayout() : avail_gprs(NumArgGPRs), avail_fprs(NumArgFPRs) {}

    enum RegPassKind { UNKNOWN = 0, INTEGER = 1, FLOAT = 2 };

    struct ElementType {
        RegPassKind type;
        jl_datatype_t *dt;
        ElementType() : type(RegPassKind::UNKNOWN), dt(NULL) {};
    };

    bool is_floattype(jl_datatype_t *dt) const
    {
        return dt == jl_float16_type || dt == jl_bfloat16_type ||
               dt == jl_float32_type || dt == jl_float64_type;
    }

    // Pointers do not satisfy the float-plus-integer aggregate rule in LoongArch psABI.
    bool is_pointertype(jl_datatype_t *dt) const
    {
        return jl_is_cpointer_type((jl_value_t*)dt) || jl_is_llvmpointer_type((jl_value_t*)dt);
    }

    Type *get_llvm_fptype(jl_datatype_t *dt, LLVMContext &ctx) const
    {
        assert(is_floattype(dt));
        if (dt == jl_bfloat16_type)
            return Type::getBFloatTy(ctx);
        switch (jl_datatype_size(dt)) {
        case 2: return Type::getHalfTy(ctx);
        case 4: return Type::getFloatTy(ctx);
        case 8: return Type::getDoubleTy(ctx);
        default: assert(0 && "abi_loongarch: unsupported floating point type"); return NULL;
        }
    }

    // For primitive types passed as integer (integers, bitstypes, pointers).
    Type *get_llvm_inttype(jl_datatype_t *dt, LLVMContext &ctx) const
    {
        assert(jl_is_primitivetype(dt));
        assert(!is_floattype(dt));
        if (dt == jl_bool_type)
            return Type::getInt8Ty(ctx);
        if (dt == jl_int32_type)
            return Type::getInt32Ty(ctx);
        if (dt == jl_int64_type)
            return Type::getInt64Ty(ctx);
        int nb = jl_datatype_size(dt);
        return Type::getIntNTy(ctx, nb * 8);
    }

    // Flatten at most two fields for the hardware floating-point convention.
    bool should_use_fp_conv(jl_datatype_t *dt, ElementType &ele1, ElementType &ele2) const JL_CANSAFEPOINT
    {
        if (jl_is_primitivetype(dt)) {
            size_t dsz = jl_datatype_size(dt);
            if (is_floattype(dt)) {
                if (dsz > FLen)
                    return false;
                if (ele1.type == RegPassKind::UNKNOWN) {
                    ele1.type = RegPassKind::FLOAT;
                    ele1.dt = dt;
                }
                else if (ele2.type == RegPassKind::UNKNOWN) {
                    ele2.type = RegPassKind::FLOAT;
                    ele2.dt = dt;
                }
                else {
                    // More than two fields use the integer convention.
                    return false;
                }
            }
            else {
                if (dsz > XLen || is_pointertype(dt))
                    return false;
                if (ele1.type == RegPassKind::UNKNOWN) {
                    ele1.type = RegPassKind::INTEGER;
                    ele1.dt = dt;
                }
                else if (ele1.type == RegPassKind::INTEGER) {
                    // Two integers are not eligible.
                    return false;
                }
                else if (ele2.type == RegPassKind::UNKNOWN) {
                    ele2.type = RegPassKind::INTEGER;
                    ele2.dt = dt;
                }
                else {
                    // More than two fields use the integer convention.
                    return false;
                }
            }
            return true;
        }
        // Vectors use the integer convention; a bare `VecElement` still flattens.
        if (is_vector_type(dt))
            return false;
        size_t nfields = jl_datatype_nfields(dt);
        for (size_t i = 0; i < nfields; i++) {
            if (jl_field_size(dt, i) == 0)
                continue;
            if (jl_field_isptr(dt, i))
                return false;
            jl_value_t *ft = jl_field_type(dt, i);
            // Inline unions are not flattened (#46787).
            if (!jl_is_datatype(ft))
                return false;
            if (!should_use_fp_conv((jl_datatype_t*)ft, ele1, ele2))
                return false;
        }
        return true;
    }

    Type *get_llvm_inttype_byxlen(size_t xlen, LLVMContext &ctx) const
    {
        if (xlen == 8) {
            return Type::getInt64Ty(ctx);
        }
        else {
            assert(0 && "abi_loongarch: only XLen=8 is supported");
            return NULL;
        }
    }

    Type *classify_arg(jl_datatype_t *ty, int &avail_gprs, int &avail_fprs, bool &onstack,
                       LLVMContext &ctx) const JL_CANSAFEPOINT
    {
        onstack = false;
        if (ty == jl_nothing_type) {
            return NULL;
        }

        ElementType ele1, ele2;
        if (should_use_fp_conv(ty, ele1, ele2)) {
            if (ele1.type == RegPassKind::FLOAT) {
                if (ele2.type == RegPassKind::FLOAT) {
                    if (avail_fprs >= 2) {
                        avail_fprs -= 2;
                        SmallVector<Type *, 2> eles;
                        eles.push_back(get_llvm_fptype(ele1.dt, ctx));
                        eles.push_back(get_llvm_fptype(ele2.dt, ctx));
                        return StructType::get(ctx, eles);
                    }
                }
                else if (ele2.type == RegPassKind::INTEGER) {
                    if (avail_fprs >= 1 && avail_gprs >= 1) {
                        avail_fprs -= 1;
                        avail_gprs -= 1;
                        SmallVector<Type *, 2> eles;
                        eles.push_back(get_llvm_fptype(ele1.dt, ctx));
                        eles.push_back(get_llvm_inttype(ele2.dt, ctx));
                        return StructType::get(ctx, eles);
                    }
                }
                else {
                    if (avail_fprs >= 1) {
                        avail_fprs -= 1;
                        return get_llvm_fptype(ele1.dt, ctx);
                    }
                }
            }
            else if (ele1.type == RegPassKind::INTEGER && ele2.type == RegPassKind::FLOAT) {
                if (avail_gprs >= 1 && avail_fprs >= 1) {
                    avail_gprs -= 1;
                    avail_fprs -= 1;
                    return StructType::get(get_llvm_inttype(ele1.dt, ctx),
                                           get_llvm_fptype(ele2.dt, ctx));
                }
            }
        }

        size_t dsz = jl_datatype_size(ty);

        if (dsz > 2 * XLen) {
            if (!jl_is_primitivetype(ty)) {
                onstack = true;
            }
            if (avail_gprs >= 1) {
                avail_gprs -= 1;
            }
            return NULL;
        }

        if (dsz > XLen) {
            size_t alignment = jl_datatype_align(ty);
            bool align_regs = alignment > XLen;
            if (avail_gprs >= 2) {
                avail_gprs -= 2;
            }
            else {
                avail_gprs = 0;
            }

            if (!jl_is_primitivetype(ty)) {
                if (align_regs) {
                    if (alignment == 16) {
                        return Type::getInt128Ty(ctx);
                    }
                    else {
                        return Type::getInt64Ty(ctx);
                    }
                }
                else {
                    return ArrayType::get(get_llvm_inttype_byxlen(XLen, ctx), 2);
                }
            }
            return NULL;
        }

        if (avail_gprs >= 1) {
            avail_gprs -= 1;
        }
        if (!jl_is_primitivetype(ty)) {
            return get_llvm_inttype_byxlen(XLen, ctx);
        }
        // Keep the FP type so LLVM can apply the integer convention when FPRs are exhausted.
        if (is_floattype(ty)) {
            return get_llvm_fptype(ty, ctx);
        }
        return get_llvm_inttype(ty, ctx);
    }

    bool use_sret(jl_datatype_t *ty, LLVMContext &ctx) override JL_CANSAFEPOINT
    {
        assert(!ret_classified && avail_gprs == NumArgGPRs && avail_fprs == NumArgFPRs &&
               "use_sret must be called exactly once, before any argument is classified");
        ret_classified = true;
        bool onstack = false;
        int gprs = 2;
        int fprs = FLen ? 2 : 0;
        this->cached_llvmtype = classify_arg(ty, gprs, fprs, onstack, ctx);
        if (onstack) {
            this->avail_gprs -= 1;
            return true;
        }
        else {
            return false;
        }
    }

    bool needPassByRef(jl_datatype_t *ty, AttrBuilder &ab, LLVMContext &ctx,
                       Type *Ty) override JL_CANSAFEPOINT
    {
        assert(ret_classified && "the return value must be classified before the arguments");
        bool onstack = false;
        // Variadic arguments never use the hardware floating-point convention.
        int no_fprs = 0;
        this->cached_llvmtype =
            classify_arg(ty, this->avail_gprs, this->varargs ? no_fprs : this->avail_fprs,
                         onstack, ctx);
        return onstack;
    }

    Type *preferred_llvm_type(jl_datatype_t *ty, bool isret,
                              LLVMContext &ctx) const override
    {
        return this->cached_llvmtype;
    }

};
