// This file is a part of Julia. License is MIT: https://julialang.org/license

#ifndef LLVM_PASS_HELPERS_H
#define LLVM_PASS_HELPERS_H

#include <optional>
#include <llvm/ADT/STLExtras.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Metadata.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/Type.h>
#include <llvm/IR/Value.h>
#include "analyzer_annotations.h"

struct JuliaPassContext;

// A namespace for Julia intrinsic descriptions.
namespace jl_intrinsics {
    // A description of an intrinsic that can be used to find existing
    // intrinsics and declare new intrinsics if necessary.
    struct IntrinsicDescription final {
        // The type of function that declares an intrinsic.
        typedef llvm::Function *(*DeclarationFunction)(llvm::Type *T_size) JL_NOTSAFEPOINT;

        // Creates an intrinsic description with a particular
        // name and declaration function.
        IntrinsicDescription(
            const llvm::StringRef &name,
            const DeclarationFunction &declare)
            : name(name), declare(declare)
        { }

        // The intrinsic's name.
        llvm::StringRef name;
        // A function that declares the intrinsic in a module.
        DeclarationFunction declare;
    };
}

// A data structure that can read Julia-specific intrinsics
// from modules or add them if they're not available yet.
// Mainly useful for building Julia-specific LLVM passes.
struct JuliaPassContext {

    // Types derived from 'jl_value_t'.
    llvm::PointerType *T_prjlvalue;

    // TBAA metadata nodes.
    llvm::MDNode *tbaa_gcframe;
    llvm::MDNode *tbaa_tag;

    // Intrinsics.
    llvm::Function *pgcstack_getter;
    llvm::Function *adoptthread_func;
    llvm::Function *gcroot_flush_func;
    llvm::Function *gc_preserve_begin_func;
    llvm::Function *gc_preserve_end_func;
    llvm::Function *pointer_from_objref_func;
    llvm::Function *pointer_to_objref_func;
    llvm::Function *objref_slot_p11_func;
    llvm::Function *objref_slot_p13_func;
    llvm::Function *gc_loaded_func;
    llvm::Function *alloc_obj_func;
    llvm::Function *alloc_memory_func;
    llvm::Function *typeof_func;
    llvm::Function *blackbox_func;
    llvm::Function *object_write_barrier_func;
    llvm::Function *field_write_barrier_p11_func;
    llvm::Function *field_write_barrier_p13_func;
    llvm::Function *pop_handler_noexcept_func;
    llvm::Function *call_func;
    llvm::Function *call2_func;
    llvm::Function *call3_func;
    llvm::Function *cancel_point_func;

    // Object barriers carry (parent, children...); field barriers carry
    // (parent, slot, child, ...) with additional (slot, child) pairs.
    static constexpr unsigned field_wb_slot_arg = 1;

    // Whether `callee` is either address-space variant of `julia.objref_slot`.
    bool isObjrefSlotFunc(const llvm::Value *callee) const {
        return callee && (callee == objref_slot_p11_func ||
                          callee == objref_slot_p13_func);
    }

    // Whether `callee` is either address-space variant of the field barrier.
    bool isFieldWriteBarrier(const llvm::Value *callee) const {
        return callee && (callee == field_write_barrier_p11_func ||
                          callee == field_write_barrier_p13_func);
    }

    // Whether `callee` is one of the write barrier intrinsics above.
    bool isWriteBarrierFunc(const llvm::Value *callee) const {
        return callee && (callee == object_write_barrier_func ||
                          isFieldWriteBarrier(callee));
    }

    // Skip the parent and, for field barriers, the interleaved slot operands.
    auto writeBarrierChildren(const llvm::CallInst *call) const {
        bool field = isFieldWriteBarrier(call->getCalledOperand());
        return llvm::make_filter_range(llvm::drop_begin(call->args()),
            [field](const llvm::Use &arg) {
                return !field || arg.getOperandNo() % 2 == 0;
            });
    }

    // Creates a pass context. Type and function pointers
    // are set to `nullptr`. Metadata nodes are initialized.
    JuliaPassContext();

    // Populates a pass context by inspecting a module.
    // Also sets the current module to the given module.
    void initAll(llvm::Module &M);

    // Initializes a pass context's functions only.
    // Also sets the current module to the given module.
    void initFunctions(llvm::Module &M);

    // Gets the LLVM context for this pass context.
    llvm::LLVMContext &getLLVMContext() const
    {
        return module->getContext();
    }

    // Gets a call to the `julia.get_pgcstack' intrinsic in the entry
    // point of the given function, if there exists such a call.
    // Otherwise, gets a function argument with the 'gcstack' attribute, if there exists such an argument.
    // Otherwise, `nullptr` is returned.
    llvm::Value *getPGCstack(llvm::Function &F) const;

    // Gets the intrinsic or well-known function that conforms to
    // the given description if it exists in the module. If not,
    // `nullptr` is returned.
    llvm::Function *getOrNull(
        const jl_intrinsics::IntrinsicDescription &desc) const;

    // Gets the intrinsic or well-known function that conforms to
    // the given description if it exists in the module. If not,
    // declares the intrinsic or well-known function and adds it
    // to the module.
    llvm::Function *getOrDeclare(
        const jl_intrinsics::IntrinsicDescription &desc);

    // If `call` is a `julia.gc_alloc_memory` of a constant size whose data will be inline,
    // returns the size of the whole object.
    std::optional<size_t> getInlineMemorySize(const llvm::CallInst *call) const;

private:
    llvm::Module *module;
};

namespace jl_intrinsics {
    // `julia.get_gc_frame_slot`: an intrinsic that creates a
    // pointer to a GC frame slot.
    extern const IntrinsicDescription getGCFrameSlot;

    // `julia.gc_alloc_bytes`: an intrinsic that allocates
    // the bytes for an object and initializes its tag field.
    // Unlike `julia.gc_alloc_obj`, it takes the ptls rather
    // than the current task, and the tag as an integer.
    // FinalLowerGC lowers it to the allocator for its size.
    extern const IntrinsicDescription GCAllocBytes;

    // `julia.new_gc_frame`: creates a GC frame, honoring any return alignment attribute.
    extern const IntrinsicDescription newGCFrame;

    // `julia.push_gc_frame`: an intrinsic that pushes a GC frame.
    extern const IntrinsicDescription pushGCFrame;

    // `julia.pop_gc_frame`: an intrinsic that pops a GC frame.
    extern const IntrinsicDescription popGCFrame;

    // `julia.queue_gc_root`: an intrinsic that queues a GC root.
    extern const IntrinsicDescription queueGCRoot;

    // Object barrier used when a transformation discards field locations.
    extern const IntrinsicDescription objectWriteBarrier;

    // `julia.safepoint`: an intrinsic that triggers a GC safepoint.
    extern const IntrinsicDescription safepoint;
}

// A namespace for well-known Julia runtime function descriptions.
namespace jl_well_known {
    // A description of a well-known function that can be used to
    // find existing declarations of that function and create new
    // declarations if necessary.
    //
    // Aliased to `jl_intrinsics::IntrinsicDescription` because
    // intrinsic descriptions are essentially the same thing.
    typedef jl_intrinsics::IntrinsicDescription WellKnownFunctionDescription;

    // `jl_gc_big_alloc`: allocates bytes.
    extern const WellKnownFunctionDescription GCBigAlloc;

    // `jl_gc_small_alloc`: allocates bytes.
    extern const WellKnownFunctionDescription GCSmallAlloc;

    // `jl_gc_queue_root`: queues a GC root.
    extern const WellKnownFunctionDescription GCQueueRoot;

    // `jl_gc_alloc_typed`: allocates bytes.
    extern const WellKnownFunctionDescription GCAllocTyped;

    // Reset-safe variants of the above (minus the narrowed memory effects):
    // used in functions that may carry a published cancellation reset
    // region, these unpublish/republish the current task's reset context
    // around the operation (see llvm-cancellation-lowering.cpp).
    extern const WellKnownFunctionDescription GCBigAllocResetSafe;
    extern const WellKnownFunctionDescription GCSmallAllocResetSafe;
    extern const WellKnownFunctionDescription GCQueueRootResetSafe;
    extern const WellKnownFunctionDescription GCAllocTypedResetSafe;

    // `jl_alloc_genericmemory_unchecked`: allocates a GenericMemory, leaving its length and
    // data uninitialized.
    extern const WellKnownFunctionDescription GCAllocGenericMemory;
}

void setName(llvm::Value *V, const llvm::Twine &Name, int debug_info);

#endif
