// This file is a part of Julia. License is MIT: https://julialang.org/license

// This pass lowers the julia.cancellation_point intrinsic to:
// 1. A stack buffer allocation for a jl_reset_ctx_t
// 2. Saves of the task's gcstack and eh into the buffer
// 3. A setjmp call on the buffer's mctx field
// 4. Assignment of the buffer address to task->reset_ctx (atomic release)
//
// It also walks the function to find stores/calls without julia.reset_safe
// metadata and inserts reset_ctx = NULL before them, and saves the values that
// a reset would otherwise mix up (see saveValues).
//
// Additionally, the pass runs on every function codegen marked with the
// julia.ipo_reset_safe attribute (its own IPO effects are reset_safe - the
// same condition under which call sites to it may be tagged - or it is a
// trampoline that calls such a function through the runtime), even when it
// contains no cancellation point itself: such a function may execute inside
// a caller's reset region that was kept open across a reset_safe call.
// Machinery the runtime inserts implicitly (runtime library calls, dynamic
// dispatch) is not part of the IPO contract that justified the tag - its
// frames (malloc, exception setup, the JIT) must never be abandoned by a
// delivered reset - so every such call (and every call not itself tagged
// reset_safe) eagerly drops the published reset context; the caller's next
// cancellation point re-establishes the region (delivery is
// level-triggered). Allocations and write barriers are the exception: the
// pass annotates each such site that may execute with a region published
// (julia.reset_region metadata), and FinalLowerGC lowers those sites to
// *_reset_safe runtime entry points that unpublish/republish the region
// themselves, so they need no per-site drop and the region even survives
// them. Functions that are not reset_safe need no instrumentation: no reset
// region can be open while they run.

#include "llvm-version.h"
#include "passes.h"

#include <llvm/ADT/DenseMap.h>
#include <llvm/ADT/MapVector.h>
#include <llvm/ADT/SetVector.h>
#include <llvm/ADT/SmallPtrSet.h>
#include <llvm/Analysis/ValueTracking.h>
#include <llvm/IR/CFG.h>
#include <llvm/IR/Dominators.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/IntrinsicInst.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Support/Debug.h>
#include <llvm/ADT/Statistic.h>
#include <llvm/TargetParser/Triple.h>
#include <llvm/Transforms/Utils/BasicBlockUtils.h>
#include <llvm/Transforms/Utils/SSAUpdater.h>

#include "llvm-codegen-shared.h"
#include "llvm-pass-helpers.h"
#include "julia.h"
#include "julia_internal.h"
#include "julia_threads.h"

#define DEBUG_TYPE "cancellation_lowering"

STATISTIC(CancellationPointsLowered, "Number of cancellation points lowered");
STATISTIC(ResetCtxClearsInserted, "Number of reset_ctx clears inserted");

using namespace llvm;

// Check if an instruction has the julia.reset_safe metadata
static bool hasResetSafeMetadata(Instruction *I) {
    return I->getMetadata("julia.reset_safe") != nullptr;
}

// Mark an instruction created by this pass as reset-safe, so the unsafe-point
// walk does not treat the pass's own reset_ctx bookkeeping as program state
// that a reset could tear.
static void setResetSafeMetadata(Instruction *I) {
    I->setMetadata("julia.reset_safe", MDNode::get(I->getContext(), {}));
}

// Machinery that codegen/the runtime inserts implicitly - calls into the
// runtime library (boxing, error throws, generic dispatch, exception-stack
// manipulation, ...) - is not part of the IPO contract that lets inference
// tag a statement reset_safe, and the runtime-internal frames implementing
// it (malloc, exception setup, the JIT) must never be abandoned by a
// delivered reset. Such calls eagerly drop the published reset context in
// every function, even where the covering source statement was proven
// reset-safe. (Interrupt-safe insertions - the GC safepoint, pure address
// computations - are exempted by the callers of this predicate, and
// allocations/write barriers are handled by the *_reset_safe runtime entry
// points selected in FinalLowerGC instead.)
static bool isImplicitRuntimeCall(CallInst *CI) {
    Function *Callee = CI->getCalledFunction();
    if (!Callee || Callee->isIntrinsic())
        return false;
    StringRef Name = Callee->getName();
    if (Name.starts_with("julia.call"))
        return true;
    // The setjmp calls emitted for exception handlers (and by this pass) are
    // pure register/buffer saves.
    if (Name == jl_setjmp_name)
        return false;
    // Runtime library helpers. This deliberately over-approximates (it also
    // matches explicit ccalls into libjulia): dropping the region around a
    // call that did not need it only delays delivery, never breaks it.
    return Name.starts_with("ijl_") || Name.starts_with("jl_");
}

namespace {

struct CancellationLowering : public JuliaPassContext {
    Value *pgcstack;
    Value *reset_ctx_ptr;  // Computed once in entry block, dominates all uses
    Value *ptls_field_ptr; // Pointer to task->ptls, computed alongside reset_ctx_ptr
    Value *eh_field_ptr;   // Pointer to task->eh, computed alongside reset_ctx_ptr

    CancellationLowering(Module &M) : pgcstack(nullptr), reset_ctx_ptr(nullptr), ptls_field_ptr(nullptr), eh_field_ptr(nullptr) {
        initFunctions(M);
    }

    bool runOnFunction(Function &F);

private:
    struct Point {
        LoadInst *Check; // of `reset_ctx`, in the block that branches on `region_live`
        CallInst *Setjmp;
        StoreInst *Publish;
        BasicBlock *ContBB;
    };
    struct SavedValue {
        bool IsOpen; // whether it may be computed while the region is published
        SmallVector<unsigned, 1> UsedBehind; // indices of points
        AllocaInst *Slot;
    };

    void insertClear(Instruction *InsertPt);
    bool isClear(const Instruction &I) const;
    void protectUsedMemory(ArrayRef<Point> Points);
    static SmallVector<unsigned, 1> usedBehind(const Instruction *I, ArrayRef<Point> Points);
    void rootPreserved(Function &F, const DominatorTree &DT, ArrayRef<Point> Points);
    Value *getObject(Value *V, unsigned Idx, DenseMap<std::pair<Value*, unsigned>, Instruction*> &Objects) const;
    void splitDerivedPointers(Function &F, ArrayRef<BasicBlock*> Blocks, ArrayRef<Point> Points);
    void saveValues(Function &F, ArrayRef<Point> Points);

    // Allocations that FinalLowerGC lowers to a reset-safe entry point. A Memory allocation
    // only qualifies if its size is known to fit inline; otherwise it becomes a call to
    // `jl_alloc_genericmemory_unchecked`, which is not reset-safe.
    bool isResetSafeAlloc(CallInst *CI) const {
        Value *Callee = CI->getCalledOperand();
        return (alloc_obj_func && Callee == alloc_obj_func) || getInlineMemorySize(CI);
    }
    bool isRuntimeMemoryAlloc(CallInst *CI) const {
        return alloc_memory_func && CI->getCalledOperand() == alloc_memory_func && !getInlineMemorySize(CI);
    }

    // Compute reset_ctx_ptr once in entry block
    // If insertAfter is provided, insert after that instruction
    // Otherwise insert at the beginning of the entry block (after allocas)
    void computeResetCtxPtr(Function &F, Instruction *insertAfter);
};

void CancellationLowering::computeResetCtxPtr(Function &F, Instruction *insertAfter) {
    if (!pgcstack)
        return;

    LLVMContext &LLVMCtx = F.getContext();
    Type *I8Ty = Type::getInt8Ty(LLVMCtx);
    Type *I64Ty = Type::getInt64Ty(LLVMCtx);

    IRBuilder<> Builder(LLVMCtx);
    if (insertAfter) {
        // Insert right after pgcstack call
        Builder.SetInsertPoint(insertAfter->getNextNode());
    } else {
        // pgcstack is an argument, insert at the start of entry block
        // but after any allocas
        BasicBlock &entry = F.getEntryBlock();
        BasicBlock::iterator insertPt = entry.begin();
        while (insertPt != entry.end() && isa<AllocaInst>(&*insertPt)) {
            ++insertPt;
        }
        Builder.SetInsertPoint(&entry, insertPt);
    }

    // Get the offset of gcstack in jl_task_t
    size_t gcstack_offset = offsetof(jl_task_t, gcstack);

    Value *task_ptr = Builder.CreateGEP(I8Ty, pgcstack,
                                        ConstantInt::get(I64Ty, -(int64_t)gcstack_offset),
                                        "current_task");

    // Get pointer to reset_ctx field in current task
    size_t reset_ctx_offset = offsetof(jl_task_t, reset_ctx);

    reset_ctx_ptr = Builder.CreateGEP(I8Ty, task_ptr,
                                       ConstantInt::get(I64Ty, reset_ctx_offset),
                                       "reset_ctx_ptr");

    ptls_field_ptr = Builder.CreateGEP(I8Ty, task_ptr,
                                       ConstantInt::get(I64Ty, offsetof(jl_task_t, ptls)),
                                       "ptls_field_ptr");

    eh_field_ptr = Builder.CreateGEP(I8Ty, task_ptr,
                                     ConstantInt::get(I64Ty, offsetof(jl_task_t, eh)),
                                     "eh_field_ptr");
}

void CancellationLowering::insertClear(Instruction *InsertPt)
{
    ++ResetCtxClearsInserted;
    IRBuilder<> Builder(InsertPt);
    StoreInst *store = Builder.CreateAlignedStore(ConstantPointerNull::get(Builder.getPtrTy()), reset_ctx_ptr,
                                                  Align(sizeof(void*)), /*isVolatile*/true);
    store->setOrdering(AtomicOrdering::Monotonic);
    setResetSafeMetadata(store);
    Builder.CreateFence(AtomicOrdering::SequentiallyConsistent, SyncScope::SingleThread);
}

// Whether the callee stores its result through this argument
static bool isResultArg(const CallBase *CB, const Use &U)
{
    if (!CB->isArgOperand(&U))
        return false;
    unsigned ArgNo = CB->getArgOperandNo(&U);
    return CB->paramHasAttr(ArgNo, Attribute::StructRet) || CB->getParamAttr(ArgNo, "julia.return_roots").isValid() ||
           CB->getParamAttr(ArgNo, "julia.return_union").isValid();
}

// Add the blocks from whose start one of those in Worklist can be reached without going through DefBB
static void addLiveInBlocks(SmallVectorImpl<const BasicBlock*> &Worklist, const BasicBlock *DefBB, SmallPtrSetImpl<const BasicBlock*> &LiveIn)
{
    while (!Worklist.empty()) {
        const BasicBlock *BB = Worklist.pop_back_val();
        if (BB != DefBB && LiveIn.insert(BB).second)
            Worklist.append(pred_begin(BB), pred_end(BB));
    }
}

// Whether the code from the start of BB on may use Memory before it gets to CB, which writes to it.
// Computing an address in it, a lifetime marker, and passing it for the result of a call are not
// uses.
static bool isLiveInto(const BasicBlock *BB, const AllocaInst *Memory, const CallBase *CB)
{
    const BasicBlock *DefBB = CB->getParent();
    SmallVector<const BasicBlock*, 8> Worklist;
    SmallPtrSet<const BasicBlock*, 16> LiveIn;
    SmallSetVector<const Value*, 4> Addresses;
    Addresses.insert(Memory);
    for (unsigned i = 0; i < Addresses.size(); i++) {
        for (const Use &U : Addresses[i]->uses()) {
            auto *UserI = cast<Instruction>(U.getUser());
            auto *UserCB = dyn_cast<CallBase>(UserI);
            if (isa<GetElementPtrInst, AddrSpaceCastInst, PHINode, SelectInst>(UserI)) {
                Addresses.insert(UserI);
            }
            else if (UserCB && (UserCB->isLifetimeStartOrEnd() || isResultArg(UserCB, U))) {
                continue;
            }
            else if (UserI == CB || (UserI->getParent() == DefBB && UserI->comesBefore(CB))) {
                LiveIn.insert(UserI->getParent());
                Worklist.append(pred_begin(DefBB), pred_end(DefBB));
            }
            else {
                Worklist.push_back(UserI->getParent());
            }
        }
    }
    addLiveInBlocks(Worklist, DefBB, LiveIn);
    return LiveIn.count(BB);
}

bool CancellationLowering::isClear(const Instruction &I) const
{
    auto *SI = dyn_cast<StoreInst>(&I);
    return SI && SI->getPointerOperand() == reset_ctx_ptr && isa<ConstantPointerNull>(SI->getValueOperand());
}

// End the region before a call that may write to memory which the code behind the last crossed
// point still uses. Any other write ends it anyway.
void CancellationLowering::protectUsedMemory(ArrayRef<Point> Points)
{
    auto overwritesUsedMemory = [](const CallBase *CB, const BasicBlock *ContBB) {
        return !CB->isLifetimeStartOrEnd() && !CB->onlyReadsMemory() && any_of(CB->args(), [&](const Use &U) {
            if (!U->getType()->isPointerTy() || CB->onlyReadsMemory(CB->getArgOperandNo(&U)))
                return false;
            SmallVector<const Value*, 4> Objects;
            getUnderlyingObjects(U, Objects, /*LI*/nullptr, /*MaxLookup*/0);
            return any_of(Objects, [&](const Value *Object) {
                auto *Memory = dyn_cast<AllocaInst>(Object);
                return Memory && isLiveInto(ContBB, Memory, CB);
            });
        });
    };
    SmallPtrSet<const Instruction*, 4> Checks;
    for (const Point &P : Points)
        Checks.insert(P.Check);
    for (const Point &P : Points) {
        SmallPtrSet<BasicBlock*, 16> Visited;
        SmallVector<BasicBlock*, 8> Worklist{P.ContBB};
        while (!Worklist.empty()) {
            BasicBlock *BB = Worklist.pop_back_val();
            if (!Visited.insert(BB).second)
                continue;
            auto End = find_if(*BB, [&](const Instruction &I) {
                auto *CB = dyn_cast<CallBase>(&I);
                return Checks.count(&I) || isClear(I) || (CB && overwritesUsedMemory(CB, P.ContBB));
            });
            if (End == BB->end())
                Worklist.append(succ_begin(BB), succ_end(BB));
            else if (isa<CallBase>(*End))
                insertClear(&*End);
        }
    }
}

// The points behind which I may be used before it is computed again
SmallVector<unsigned, 1> CancellationLowering::usedBehind(const Instruction *I, ArrayRef<Point> Points)
{
    SmallVector<const BasicBlock*, 8> Worklist;
    for (const Use &U : I->uses()) {
        auto *Phi = dyn_cast<PHINode>(U.getUser());
        Worklist.push_back(Phi ? Phi->getIncomingBlock(U) : cast<Instruction>(U.getUser())->getParent());
    }
    SmallPtrSet<const BasicBlock*, 16> LiveIn;
    addLiveInBlocks(Worklist, I->getParent(), LiveIn);
    SmallVector<unsigned, 1> Result;
    if (!LiveIn.empty())
        for (unsigned Idx = 0; Idx < Points.size(); Idx++)
            if (LiveIn.count(Points[Idx].ContBB))
                Result.push_back(Idx);
    return Result;
}

// LateLowerGC keeps the objects of a `gc_preserve_begin` alive wherever it dominates, but none of its
// `gc_preserve_end`s does. That is a use which the IR does not show. So if this may include the code
// behind a point, store the objects in allocas instead, which are GC roots. A reset finds these as they
// were at the point, since both the begin and the end are unsafe points, which end the region.
void CancellationLowering::rootPreserved(Function &F, const DominatorTree &DT, ArrayRef<Point> Points)
{
    if (!gc_preserve_begin_func)
        return;
    SmallVector<CallInst*, 4> Begins;
    for (User *U : gc_preserve_begin_func->users()) {
        auto *Begin = cast<CallInst>(U);
        if (Begin->getFunction() == &F && any_of(Points, [&](const Point &P) { return DT.dominates(Begin, P.Check); }))
            Begins.push_back(Begin);
    }
    DenseMap<std::pair<Value*, unsigned>, Instruction*> Objects;
    for (CallInst *Begin : Begins) {
        SmallVector<Instruction*, 4> Ends;
        for (User *U : Begin->users())
            Ends.push_back(cast<Instruction>(U));
        for (Value *V : Begin->args()) {
            // An alloca is only a root if it holds the object itself, not a pointer into it
            Value *Object = CountTrackedPointers(V->getType()).derived ? getObject(V, 0, Objects) : V;
            // The caller roots arguments
            if (isa<Constant, Argument>(Object) || !CountTrackedPointers(Object->getType()).count)
                continue;
            AllocaInst *Root = IRBuilder<>(&F.getEntryBlock().front()).CreateAlloca(Object->getType(), nullptr, Object->getName() + ".preserved");
            IRBuilder<>(Begin).CreateStore(Object, Root, /*isVolatile*/true);
            for (Instruction *End : Ends)
                IRBuilder<>(End).CreateStore(Constant::getNullValue(Object->getType()), Root, /*isVolatile*/true);
        }
        for (Instruction *End : Ends)
            End->eraseFromParent();
        Begin->eraseFromParent();
    }
}

// The object that LateLowerGC would keep alive for a derived pointer, or null if there is none. If V
// is a vector, this is for its element Idx.
Value *CancellationLowering::getObject(Value *V, unsigned Idx, DenseMap<std::pair<Value*, unsigned>, Instruction*> &Objects) const
{
    PointerType *T_object = JuliaType::get_prjlvalue_ty(V->getContext());
    while (V->getType() != T_object) {
        auto *CI = dyn_cast<CallInst>(V);
        Intrinsic::ID ID = CI ? CI->getIntrinsicID() : Intrinsic::not_intrinsic;
        if (isa<Constant, Argument>(V) || !CountTrackedPointers(V->getType()).count) {
            return ConstantPointerNull::get(T_object);
        }
        else if (V->getType()->getScalarType() == T_object) {
            return IRBuilder<>(&*cast<Instruction>(V)->getInsertionPointAfterDef().value()).CreateExtractElement(V, Idx);
        }
        else if (isa<AddrSpaceCastInst, GetElementPtrInst, FreezeInst>(V)) {
            V = cast<Instruction>(V)->getOperand(0);
        }
        else if (CI && (CI->getCalledOperand() == gc_loaded_func || isObjrefSlotFunc(CI->getCalledOperand()))) {
            V = CI->getArgOperand(0);
        }
        else if (isa<LoadInst>(V) || ID == Intrinsic::masked_load || ID == Intrinsic::masked_gather) {
            V = cast<Instruction>(V)->getOperand(0); // the address, which is in the object or in constant memory
        }
        else if (auto *Extract = dyn_cast<ExtractElementInst>(V)) {
            Value *Vector = Extract->getVectorOperand();
            if (auto *Element = dyn_cast<ConstantInt>(Extract->getIndexOperand())) {
                V = Vector;
                Idx = Element->getZExtValue();
                continue;
            }
            unsigned N = cast<FixedVectorType>(Vector->getType())->getNumElements();
            IRBuilder<> Builder(Extract);
            Value *Elements = PoisonValue::get(FixedVectorType::get(T_object, N));
            for (unsigned i = 0; i < N; i++)
                Elements = Builder.CreateInsertElement(Elements, getObject(Vector, i, Objects), i);
            return Builder.CreateExtractElement(Elements, Extract->getIndexOperand());
        }
        else if (ID == Intrinsic::vector_extract) {
            Idx += cast<ConstantInt>(CI->getArgOperand(1))->getZExtValue();
            V = CI->getArgOperand(0);
        }
        else if (ID == Intrinsic::vector_insert) {
            unsigned First = cast<ConstantInt>(CI->getArgOperand(2))->getZExtValue();
            unsigned N = cast<FixedVectorType>(CI->getArgOperand(1)->getType())->getNumElements();
            bool Inserted = Idx >= First && Idx - First < N;
            V = CI->getArgOperand(Inserted ? 1 : 0);
            Idx -= Inserted ? First : 0;
        }
        else if (auto *Insert = dyn_cast<InsertElementInst>(V)) {
            V = Insert->getOperand(cast<ConstantInt>(Insert->getOperand(2))->getZExtValue() == Idx ? 1 : 0);
        }
        else if (auto *Shuffle = dyn_cast<ShuffleVectorInst>(V)) {
            int From = Shuffle->getMaskValue(Idx);
            if (From < 0)
                return ConstantPointerNull::get(T_object);
            unsigned N = cast<FixedVectorType>(Shuffle->getOperand(0)->getType())->getNumElements();
            V = Shuffle->getOperand(From / N);
            Idx = From % N;
        }
        else if (isa<PHINode, SelectInst>(V)) {
            if (Instruction *Object = Objects.lookup({V, Idx}))
                return Object;
            Instruction *Object = cast<Instruction>(V)->clone();
            Objects[{V, Idx}] = Object;
            Object->mutateType(T_object);
            Object->insertBefore(cast<Instruction>(V)->getIterator());
            for (Use &U : Object->operands()) {
                if (U->getType() == V->getType())
                    U.set(getObject(U, Idx, Objects));
                else if (U->getType()->isVectorTy()) // the condition of a `select`
                    U.set(IRBuilder<>(Object).CreateExtractElement(U, Idx));
            }
            return Object;
        }
        else {
            llvm_unreachable("Unexpected generating operation for derived values");
        }
    }
    return V;
}

// LateLowerGC finds the object of a derived pointer by the instructions that compute the pointer. It
// would not find them behind a load from an alloca. So where a derived pointer is used behind a point,
// compute it again from its object, and from its address if the offset is not constant. Do so for each
// element of a vector.
void CancellationLowering::splitDerivedPointers(Function &F, ArrayRef<BasicBlock*> Blocks, ArrayRef<Point> Points)
{
    const DataLayout &DL = F.getDataLayout();
    SmallVector<Instruction*, 4> Derived;
    for (BasicBlock *BB : Blocks)
        for (Instruction &I : make_early_inc_range(*BB)) {
            Instruction *Pointer = &I;
            auto *LI = dyn_cast<LoadInst>(&I);
            if (LI && isDerivedLoadFromConstMemory(LI)) {
                // LateLowerGC would not recognize that memory by an address from an alloca. There is
                // no object to keep alive, so any pointer without one will do.
                Instruction *Raw = LI->clone();
                Raw->mutateType(PointerType::getUnqual(F.getContext()));
                Raw->insertBefore(LI->getIterator());
                Pointer = new AddrSpaceCastInst(Raw, LI->getType(), "", LI->getIterator());
                LI->replaceAllUsesWith(Pointer);
                LI->eraseFromParent();
            }
            if (CountTrackedPointers(Pointer->getType()).derived && !usedBehind(Pointer, Points).empty())
                Derived.push_back(Pointer);
        }
    auto computeInOtherBlocks = [](Instruction *I, function_ref<Value*(IRBuilder<>&)> Compute) {
        SmallDenseMap<BasicBlock*, Value*, 4> Copies;
        for (Use &U : make_early_inc_range(I->uses())) {
            auto *Phi = dyn_cast<PHINode>(U.getUser());
            BasicBlock *BB = Phi ? Phi->getIncomingBlock(U) : cast<Instruction>(U.getUser())->getParent();
            if (BB == I->getParent())
                continue;
            Value *&Copy = Copies[BB];
            if (!Copy) {
                IRBuilder<> Builder(BB, BB->getFirstInsertionPt());
                Copy = Compute(Builder);
            }
            U.set(Copy);
        }
    };
    PointerType *T_object = JuliaType::get_prjlvalue_ty(F.getContext());
    DenseMap<std::pair<Value*, unsigned>, Instruction*> Objects;
    for (unsigned i = 0; i < Derived.size(); i++) {
        Instruction *I = Derived[i];
        IRBuilder<> DefBuilder(&*I->getInsertionPointAfterDef().value());
        if (auto *VT = dyn_cast<FixedVectorType>(I->getType())) {
            SmallVector<Value*, 8> Elements;
            for (unsigned Idx = 0; Idx < VT->getNumElements(); Idx++) {
                Elements.push_back(DefBuilder.CreateExtractElement(I, Idx));
                Derived.push_back(cast<Instruction>(Elements.back()));
            }
            computeInOtherBlocks(I, [&](IRBuilder<> &Builder) {
                Value *Copy = PoisonValue::get(VT);
                for (unsigned Idx = 0; Idx < Elements.size(); Idx++)
                    Copy = Builder.CreateInsertElement(Copy, Elements[Idx], Idx);
                return Copy;
            });
            continue;
        }
        APInt Offset(DL.getIndexTypeSizeInBits(I->getType()), 0);
        Value *Object = I->stripAndAccumulateConstantOffsets(DL, Offset, /*AllowNonInbounds*/true);
        if (Object->getType() == T_object) {
            computeInOtherBlocks(I, [&](IRBuilder<> &Builder) {
                Value *Copy = Builder.CreateAddrSpaceCast(Object, I->getType());
                return Offset.isZero() ? Copy : Builder.CreatePtrAdd(Copy, Builder.getInt(Offset));
            });
            continue;
        }
        Object = getObject(I, 0, Objects);
        Value *Address = DefBuilder.CreateAddrSpaceCast(I, DefBuilder.getPtrTy(), I->getName() + ".address");
        if (!gc_loaded_func)
            gc_loaded_func = cast<Function>(F.getParent()->getOrInsertFunction("julia.gc_loaded",
                PointerType::get(F.getContext(), AddressSpace::Loaded), T_object, Address->getType()).getCallee());
        computeInOtherBlocks(I, [&](IRBuilder<> &Builder) {
            return Builder.CreateAddrSpaceCast(Builder.CreateCall(gc_loaded_func, {Object, Address}), I->getType());
        });
    }
}

// A reset brings back the registers of the last `setjmp`, but leaves the stack as it is. For a
// value that was computed after the first crossing of a point, the code behind the point would find
// an old or a new one, depending on whether LLVM keeps it in a register or in a spill slot. So make
// a reset go on from the last crossing: store the number of the point and all such values before the
// region is published there, and load them behind the point. Then only values that were computed
// before any point are live across the `setjmp`, and these are the same in both places: in a
// function that calls `setjmp`, LLVM neither shares spill slots between values nor coalesces
// registers. The accesses are volatile since LLVM does not know that the `setjmp` may return again
// after later stores.
//
// There is one slot for each value, which has to be up to date at every point behind which the value
// may be used before it is computed again. For that, store the value at those of these points that may
// be crossed first after it is computed: the slot stays up to date until it is computed again.
void CancellationLowering::saveValues(Function &F, ArrayRef<Point> Points)
{
    protectUsedMemory(Points);
    DominatorTree DT(F);
    // Afterwards the IR shows all uses, and any value that is used in another block can be stored
    rootPreserved(F, DT, Points);

    SmallVector<BasicBlock*, 8> Worklist;
    BasicBlock *CommonDom = Points[0].Check->getParent();
    for (const Point &P : Points) {
        Worklist.push_back(P.ContBB);
        CommonDom = DT.findNearestCommonDominator(CommonDom, P.Check->getParent());
    }
    SmallVector<BasicBlock*, 8> OpenWorklist = Worklist;
    SmallPtrSet<BasicBlock*, 16> Reachable; // from a point
    while (!Worklist.empty()) {
        BasicBlock *BB = Worklist.pop_back_val();
        if (Reachable.insert(BB).second)
            Worklist.append(succ_begin(BB), succ_end(BB));
    }
    // The blocks that may be entered with the region published, each with the instruction that
    // clears it, or else its terminator
    SmallDenseMap<BasicBlock*, Instruction*, 16> Open;
    while (!OpenWorklist.empty()) {
        BasicBlock *BB = OpenWorklist.pop_back_val();
        if (Open.count(BB))
            continue;
        auto Clear = find_if(*BB, [&](Instruction &I) { return isClear(I); });
        Open[BB] = Clear == BB->end() ? BB->getTerminator() : &*Clear;
        if (Clear == BB->end())
            OpenWorklist.append(succ_begin(BB), succ_end(BB));
    }

    // Values of other blocks are never computed again after a point was crossed, and they dominate the
    // block that the `setjmp`s of all points lead to
    SmallVector<BasicBlock*, 16> Blocks;
    for (BasicBlock &BB : F)
        if (Reachable.count(&BB) || !DT.dominates(&BB, CommonDom))
            Blocks.push_back(&BB);
    splitDerivedPointers(F, Blocks, Points);
    MapVector<Instruction*, SavedValue> Saved;
    for (BasicBlock *BB : Blocks) {
        Instruction *End = Open.lookup(BB);
        bool IsOpen = false;
        for (Instruction &I : reverse(*BB)) {
            IsOpen |= &I == End;
            SmallVector<unsigned, 1> UsedBehind = usedBehind(&I, Points);
            if (!UsedBehind.empty())
                Saved[&I] = {IsOpen, std::move(UsedBehind), nullptr};
        }
    }

    IRBuilder<> EntryBuilder(&F.getEntryBlock().front());
    SmallSetVector<const Point*, 4> StoredAt;
    for (auto &[V, S] : Saved) {
        S.Slot = EntryBuilder.CreateAlloca(V->getType(), nullptr, V->getName() + ".saved");
        SmallVector<BasicBlock*, 8> Worklist{V->getParent()};
        SmallPtrSet<BasicBlock*, 16> Visited;
        Visited.insert(V->getParent());
        while (!Worklist.empty()) {
            BasicBlock *BB = Worklist.pop_back_val();
            auto Idx = find_if(S.UsedBehind, [&](unsigned Idx) { return Points[Idx].Check->getParent() == BB; });
            if (Idx == S.UsedBehind.end()) {
                for (BasicBlock *Succ : successors(BB))
                    if (Visited.insert(Succ).second)
                        Worklist.push_back(Succ);
                continue;
            }
            // If the region has always ended before V is computed, but is found published here, a
            // point was crossed since, and the slot is up to date
            const Point &P = Points[*Idx];
            IRBuilder<> Builder(S.IsOpen ? BB->getTerminator() : P.Setjmp);
            Builder.CreateStore(V, S.Slot, /*isVolatile*/true);
            if (S.IsOpen)
                StoredAt.insert(&P);
        }
    }
    if (Points.size() > 1) {
        // The last crossed point may be another one than that of the `setjmp`
        IRBuilder<> Builder(BasicBlock::Create(F.getContext(), "cancel_landing", &F, Points[0].ContBB));
        BasicBlock *LandingBB = Builder.GetInsertBlock();
        Type *I32Ty = Builder.getInt32Ty();
        AllocaInst *LastPoint = EntryBuilder.CreateAlloca(I32Ty, nullptr, "cancel_last_point");
        PHINode *Result = Builder.CreatePHI(I32Ty, Points.size());
        SwitchInst *Switch = Builder.CreateSwitch(Builder.CreateLoad(I32Ty, LastPoint, /*isVolatile*/true),
                                                  Points[0].ContBB, Points.size() - 1);
        for (unsigned Idx = 0; Idx < Points.size(); Idx++) {
            const Point &P = Points[Idx];
            BasicBlock *EstablishBB = P.Setjmp->getParent();
            IRBuilder<>(P.Check->getParent()->getTerminator()).CreateStore(Builder.getInt32(Idx), LastPoint, /*isVolatile*/true);
            Result->addIncoming(P.Setjmp, EstablishBB);
            for (PHINode &Phi : P.ContBB->phis()) {
                Phi.replaceIncomingBlockWith(EstablishBB, LandingBB);
                Phi.setIncomingValueForBlock(LandingBB, Result);
            }
            EstablishBB->getTerminator()->replaceSuccessorWith(P.ContBB, LandingBB);
            if (Idx > 0)
                Switch->addCase(Builder.getInt32(Idx), P.ContBB);
        }
    }
    // A reset must not find only some of the values stored
    for (const Point *P : StoredAt) {
        insertClear(P->Check->getNextNode());
        BasicBlock *UpdateBB = SplitEdge(P->Check->getParent(), P->ContBB);
        UpdateBB->setName("cancel_update");
        P->Publish->clone()->insertBefore(UpdateBB->getTerminator()->getIterator());
    }
    for (auto &[V, S] : Saved) {
        SmallVector<PHINode*, 4> Phis;
        SSAUpdater Updater(&Phis);
        Updater.Initialize(V->getType(), V->getName());
        Updater.AddAvailableValue(V->getParent(), V);
        SmallVector<LoadInst*, 4> Loads;
        for (unsigned Idx : S.UsedBehind) {
            BasicBlock *ContBB = Points[Idx].ContBB;
            IRBuilder<> Builder(ContBB, ContBB->getFirstInsertionPt());
            Loads.push_back(Builder.CreateLoad(V->getType(), S.Slot, /*isVolatile*/true));
            Updater.AddAvailableValue(ContBB, Loads.back());
        }
        for (Use &U : make_early_inc_range(V->uses())) {
            Updater.RewriteUseAfterInsertions(U);
            assert(!isa<UndefValue>(U) && "used behind a point where it was not saved");
        }
        for (PHINode *Phi : Phis)
            for ([[maybe_unused]] Value *Incoming : Phi->incoming_values())
                assert(!isa<UndefValue>(Incoming) && "used behind a point where it was not saved");
        // Another point may be crossed before the next use
        for (LoadInst *Load : Loads)
            if (Load->use_empty())
                Load->eraseFromParent();
    }
}

bool CancellationLowering::runOnFunction(Function &F) {
    bool Changed = false;

    // Find pgcstack - either as a call to julia.get_pgcstack or as an argument with "gcstack" attribute
    pgcstack = nullptr;
    reset_ctx_ptr = nullptr;
    eh_field_ptr = nullptr;
    Instruction *pgcstack_inst = nullptr;  // Only set if pgcstack is from a call, not an argument
    if (pgcstack_getter || adoptthread_func) {
        for (auto &I : F.getEntryBlock()) {
            if (CallInst *callInst = dyn_cast<CallInst>(&I)) {
                Value *callee = callInst->getCalledOperand();
                if ((pgcstack_getter && callee == pgcstack_getter) ||
                    (adoptthread_func && callee == adoptthread_func)) {
                    pgcstack = callInst;
                    pgcstack_inst = callInst;
                    break;
                }
            }
        }
    }
    // If not found via call, check for argument with "gcstack" attribute
    if (!pgcstack) {
        for (auto &arg : F.args()) {
            AttributeSet attrs = F.getAttributes().getParamAttrs(arg.getArgNo());
            if (attrs.hasAttribute("gcstack")) {
                pgcstack = &arg;
                break;
            }
        }
    }

    // First, find all cancellation_point intrinsics (walking the users of
    // the declaration rather than every instruction of the function)
    SmallVector<CallInst*, 4> CancellationPoints;

    if (cancel_point_func) {
        auto isPoint = [&](User *U) {
            auto *CI = dyn_cast<CallInst>(U);
            return CI && CI->getFunction() == &F && CI->getCalledOperand() == cancel_point_func;
        };
        // saveValues relies on dominance, which says nothing about unreachable blocks
        if (any_of(cancel_point_func->users(), isPoint))
            Changed |= EliminateUnreachableBlocks(F);
        for (User *U : cancel_point_func->users())
            if (isPoint(U))
                CancellationPoints.push_back(cast<CallInst>(U));
    }

    // A function without cancellation points of its own still participates
    // when codegen marked it julia.ipo_reset_safe: it may run inside a
    // caller's reset region (kept open across a reset_safe call), so its
    // implicitly-inserted runtime machinery and untagged calls must eagerly
    // drop the region. Any other function can never run inside an open
    // region and needs no instrumentation. (Without access to the task
    // pointer nothing can be done either - but then the function cannot
    // contain the operations that need dropping.)
    bool instrumented = !CancellationPoints.empty();
    if (!instrumented && (!pgcstack || !F.hasFnAttribute("julia.ipo_reset_safe")))
        return Changed;

    // Sanitizer instrumentation runs AFTER this pass (see addSanitizerPasses
    // in pipeline.cpp) and rewrites stores into sanitizer runtime calls -
    // including this pass's own reset_ctx bookkeeping - inside code already
    // classified as reset-safe. A delivered reset could then abandon a
    // sanitizer runtime frame, whose bookkeeping cannot be repaired since
    // Julia bypasses the sanitizers' longjmp interceptors (see jl_longjmp in
    // julia.h). Under TSan, do not establish reset regions at all: lower
    // cancellation points to a plain safepoint + status check (delivery
    // degrades to level-triggered polling).
    bool no_publish = F.hasFnAttribute(Attribute::SanitizeThread);
    if (no_publish && !instrumented)
        return Changed;


    // Compute reset_ctx_ptr once in entry block (dominates all uses)
    // pgcstack_inst is set when pgcstack comes from a call; null when it's an argument
    if (instrumented)
        computeResetCtxPtr(F, pgcstack_inst);

    // Lower each cancellation point, remembering each region's publication
    // for the reachability computation below. All points of a function share
    // one region buffer: regions never nest within a frame - each point's
    // publication supersedes the previous one, and "the region" is always
    // "since the most recently crossed point" - so the buffer identifies the
    // frame, not the point.
    SmallVector<Point, 4> Points;
    AllocaInst *UContextBuf = nullptr;
    for (CallInst *CI : CancellationPoints) {
        ++CancellationPointsLowered;
        Changed = true;

        IRBuilder<> Builder(CI);
        LLVMContext &LLVMCtx = F.getContext();
        Type *I8Ty = Type::getInt8Ty(LLVMCtx);
        Type *I32Ty = Type::getInt32Ty(LLVMCtx);
        Type *I64Ty = Type::getInt64Ty(LLVMCtx);
        Type *PtrTy = PointerType::getUnqual(LLVMCtx);

        // Codegen materializes the current task before emitting the marker,
        // so a function containing a cancellation point always has a
        // pgcstack; silently folding the point away would swallow
        // cancellation.
        assert(reset_ctx_ptr && "julia.cancellation_point in a function without pgcstack");

        if (no_publish) {
            // A cancellation point remains a GC safepoint and a poll even
            // without a reset region.
            Value *ptls = Builder.CreateAlignedLoad(PtrTy, ptls_field_ptr, Align(sizeof(void*)), "ptls");
            Type *T_size = F.getParent()->getDataLayout().getIntPtrType(LLVMCtx);
            emit_gc_safepoint(Builder, T_size, ptls, nullptr, false);
            CI->replaceAllUsesWith(ConstantInt::get(I32Ty, 0));
            CI->eraseFromParent();
            continue;
        }

        // Allocate one jl_reset_ctx_t on the stack, shared by every point
        // of this function (see above).
        if (!UContextBuf) {
            const size_t UContextSize = sizeof(jl_reset_ctx_t);
            const size_t UContextAlign = alignof(jl_reset_ctx_t);
            // Create the alloca at the start of the function
            IRBuilder<> AllocaBuilder(&F.getEntryBlock().front());
            Type *UContextTy = ArrayType::get(I8Ty, UContextSize);
            UContextBuf = AllocaBuilder.CreateAlloca(UContextTy, nullptr, "cancel_ucontext");
            UContextBuf->setAlignment(Align(UContextAlign));
        }

        // If this frame's region is still published, the whole establishment
        // (and its safepoint) is skipped: the buffer already holds a valid
        // setjmp of an earlier point of this frame, and landing there is
        // equivalent to landing here: saveValues makes it go on from the last
        // crossed point. What was computed since is computed again - sound
        // because everything a surviving region spans is re-executable by
        // construction (that is what keeps a region open).
        // The equivalence also covers the governing token: codegen emits
        // the point's binding bookkeeping before the marker, and its rebind
        // stores are untagged - unsafe points whose pass-inserted clear
        // tears the region - so a region that is still live here was
        // established under the very token this point just verified as
        // bound (exception handlers restore the pair together, and finalizers
        // only run with the region unpublished).
        // The load is
        // exact ground truth - the region is still published if and only if
        // none of the clears that this pass inserts (before the unsafe
        // points, and by protectUsedMemory) ran since the last crossing of a
        // point - so this is robust against any CFG shape the
        // optimizer produced, and re-establishes precisely when needed
        // (function entry, after a region-tearing operation, after the
        // slow path's handle_cancellation! call). No consumption race: the
        // published context is only ever consumed by same-thread signal
        // delivery (control never returns here) or with this thread frozen.
        // Skipping the safepoint means a pure-compute polling loop only
        // polls at its establishing crossing - the historical behavior of
        // uninstrumented pure loops (which never poll); any loop doing real
        // work still polls through its allocations, or re-establishes (with
        // the safepoint) after the calls that tore its region - and unlike
        // an uninstrumented spin, this one stays cancellable, which is also
        // the escape hatch for a stop-the-world it delays.
        BasicBlock *ContBB = CI->getParent()->splitBasicBlock(CI, "cancel_pt_cont");
        BasicBlock *CheckBB = ContBB->getSinglePredecessor();
        BasicBlock *EstablishBB = BasicBlock::Create(LLVMCtx, "cancel_establish", &F, ContBB);
        CheckBB->getTerminator()->eraseFromParent();
        Builder.SetInsertPoint(CheckBB);
        LoadInst *prev = Builder.CreateAlignedLoad(PtrTy, reset_ctx_ptr, Align(sizeof(void*)), /*isVolatile*/true, "reset_ctx_prev");
        prev->setOrdering(AtomicOrdering::Monotonic);
        setResetSafeMetadata(prev);
        Value *already = Builder.CreateICmpEQ(prev, UContextBuf, "region_live");
        Builder.CreateCondBr(already, ContBB, EstablishBB);
        Builder.SetInsertPoint(EstablishBB);

        // N.B.: The buffer may only be published in `reset_ctx` while its
        // contents are valid; a cancellation signal arriving in between would
        // otherwise longjmp into garbage. Since `setjmp` below (re-)writes the
        // buffer (cancellation points in loops re-execute it), unpublish the
        // buffer first, then write it, then publish it. All reset_ctx stores
        // and the buffer writes are volatile: delivery observes them
        // asynchronously (a signal on the same thread, or a suspender), so
        // they must be emitted exactly where placed. The single-thread
        // (signal) fence keeps the buffer writes from being reordered above
        // the unpublish by any later pass.
        Value *null_ptr0 = ConstantPointerNull::get(cast<PointerType>(PtrTy));
        StoreInst *unpub = Builder.CreateAlignedStore(null_ptr0, reset_ctx_ptr, Align(sizeof(void*)), /*isVolatile*/true);
        unpub->setOrdering(AtomicOrdering::Monotonic);
        setResetSafeMetadata(unpub);
        Builder.CreateFence(AtomicOrdering::SequentiallyConsistent, SyncScope::SingleThread);

        // An establishing cancellation point is also a GC safepoint: it sits
        // on every entry into region-covered code (and on the re-arm path
        // after anything tore the region), so cancellation-instrumented code
        // cannot starve a stop-the-world request any worse than the same
        // code without instrumentation. This must be emitted while reset_ctx
        // is unpublished, so that a concurrently delivered cancellation
        // signal cannot longjmp us out of the safepoint wait.
        Value *ptls = Builder.CreateAlignedLoad(PtrTy, ptls_field_ptr, Align(sizeof(void*)), "ptls");
        Type *T_size = F.getParent()->getDataLayout().getIntPtrType(LLVMCtx);
        emit_gc_safepoint(Builder, T_size, ptls, nullptr, false);

        // Stamp the buffer's discriminator: a nonzero `sp` (the buffer's own
        // frame address) marks it as a reset-flavor context (see
        // jl_reset_ctx_t). Atomic monotonic since the delivery machinery
        // reads it from another thread.
        Value *sp_val = Builder.CreatePtrToInt(UContextBuf, T_size);
        StoreInst *sp_store = Builder.CreateAlignedStore(sp_val, UContextBuf, Align(alignof(jl_reset_ctx_t)), /*isVolatile*/true);
        sp_store->setOrdering(AtomicOrdering::Monotonic);
        setResetSafeMetadata(sp_store);

        // Record the task's GC-frame chain head and innermost exception
        // handler at establishment: a delivered reset may interrupt a
        // reset-safe callee that pushed frames of its own onto either chain,
        // all of which die with the abandoned stack region, so the delivery
        // restores both saved values before the longjmp. (pgcstack points
        // directly at the task's gcstack field.)
        Value *gcstack_val = Builder.CreateAlignedLoad(PtrTy, pgcstack, Align(sizeof(void*)), "saved_gcstack");
        Value *GCStackSlot = Builder.CreateGEP(I8Ty, UContextBuf,
                                               ConstantInt::get(I64Ty, offsetof(jl_reset_ctx_t, gcstack)),
                                               "cancel_gcstack_slot");
        StoreInst *gcstack_store = Builder.CreateAlignedStore(gcstack_val, GCStackSlot, Align(sizeof(void*)), /*isVolatile*/true);
        setResetSafeMetadata(gcstack_store);
        Value *eh_val = Builder.CreateAlignedLoad(PtrTy, eh_field_ptr, Align(sizeof(void*)), "saved_eh");
        Value *EhSlot = Builder.CreateGEP(I8Ty, UContextBuf,
                                          ConstantInt::get(I64Ty, offsetof(jl_reset_ctx_t, eh)),
                                          "cancel_eh_slot");
        StoreInst *eh_store = Builder.CreateAlignedStore(eh_val, EhSlot, Align(sizeof(void*)), /*isVolatile*/true);
        setResetSafeMetadata(eh_store);

        // Call setjmp on the mctx field.
        // Use the platform-specific setjmp function name defined in julia.h
        Value *MCtxPtr = Builder.CreateGEP(I8Ty, UContextBuf,
                                           ConstantInt::get(I64Ty, offsetof(jl_reset_ctx_t, mctx)),
                                           "cancel_mctx");
        // Match the target-specific signature codegen uses for jl_setjmp
        // (see setjmp_func in codegen.cpp): Windows' _setjmp variant takes
        // only the buffer argument.
        const Triple TT(F.getParent()->getTargetTriple());
        FunctionType *SetjmpTy;
        SmallVector<Value*, 2> SetjmpArgs;
        if (TT.isOSWindows()) {
            SetjmpTy = FunctionType::get(I32Ty, {PtrTy}, false);
            SetjmpArgs.push_back(MCtxPtr);
        }
        else {
            SetjmpTy = FunctionType::get(I32Ty, {PtrTy, I32Ty}, false);
            SetjmpArgs.push_back(MCtxPtr);
            SetjmpArgs.push_back(ConstantInt::get(I32Ty, 0));
        }
        FunctionCallee SetjmpFn = F.getParent()->getOrInsertFunction(jl_setjmp_name, SetjmpTy);

        CallInst *SetjmpCall = Builder.CreateCall(SetjmpFn, SetjmpArgs);
        SetjmpCall->addFnAttr(Attribute::ReturnsTwice);

        // Publish the now-valid buffer address to reset_ctx (release, so that
        // the buffer contents are visible before the pointer; the setjmp call
        // itself keeps the store from moving up).
        StoreInst *store = Builder.CreateAlignedStore(UContextBuf, reset_ctx_ptr, Align(sizeof(void*)), /*isVolatile*/true);
        store->setOrdering(AtomicOrdering::Release);
        setResetSafeMetadata(store);
        Points.push_back({prev, SetjmpCall, store, ContBB});
        Builder.CreateBr(ContBB);

        // Replace uses and remove the intrinsic. (The marker's value is
        // unused by codegen; keep a PHI for IR sanity should that change.)
        if (!CI->use_empty()) {
            IRBuilder<> PhiBuilder(&ContBB->front());
            PHINode *phi = PhiBuilder.CreatePHI(I32Ty, 2);
            phi->addIncoming(ConstantInt::get(I32Ty, 0), CheckBB);
            phi->addIncoming(SetjmpCall, EstablishBB);
            CI->replaceAllUsesWith(phi);
        }
        CI->eraseFromParent();
    }

    // When regions are not published (sanitizer builds), there is nothing
    // to maintain either.
    if (no_publish)
        return Changed;

    // A region can only be open at an instruction reachable from one of the
    // publications (or anywhere, when the function may inherit an open
    // region from its caller across a reset_safe call - it carries the
    // julia.ipo_reset_safe attribute). Instructions outside that set need
    // neither clears nor teardown nor site annotations.
    bool inherits_region = F.hasFnAttribute("julia.ipo_reset_safe");
    SmallPtrSet<BasicBlock*, 16> MayBeOpenAtEntry;
    if (!inherits_region) {
        SmallVector<BasicBlock*, 8> Worklist;
        for (Point &P : Points)
            for (BasicBlock *Succ : successors(P.Publish->getParent()))
                Worklist.push_back(Succ);
        while (!Worklist.empty()) {
            BasicBlock *B = Worklist.pop_back_val();
            if (MayBeOpenAtEntry.insert(B).second)
                for (BasicBlock *Succ : successors(B))
                    Worklist.push_back(Succ);
        }
    }
    auto blockMayOpenAtEntry = [&](BasicBlock *B) {
        return inherits_region || MayBeOpenAtEntry.count(B);
    };
    auto isPublishStore = [&](Instruction *I) {
        auto *SI = dyn_cast<StoreInst>(I);
        return SI && SI->getPointerOperand() == reset_ctx_ptr &&
               !isa<ConstantPointerNull>(SI->getValueOperand());
    };

    // Now walk the function to find unsafe points and insert reset_ctx =
    // NULL before them. In an instrumented function (one with cancellation
    // points) every store/atomic/call without reset_safe metadata is an
    // unsafe point; in any other function only implicitly-inserted runtime
    // machinery is (its explicit operations are covered by the IPO contract
    // of whatever reset_safe call the region was kept open across).
    SmallVector<Instruction*, 16> UnsafePoints;

    // We need to skip instructions that are part of our setup (pgcstack, task, reset_ctx_ptr)
    // since they occur before reset_ctx_ptr is available (for the
    // non-instrumented walk, reset_ctx_ptr is computed lazily below, right
    // after the pgcstack instruction - so skip until we pass that instead)
    Instruction *reset_ctx_ptr_inst = dyn_cast_or_null<Instruction>(reset_ctx_ptr);
    Instruction *setup_sentinel = reset_ctx_ptr_inst ? reset_ctx_ptr_inst : pgcstack_inst;

    for (auto &BB : F) {
        bool past_setup = (&BB != &F.getEntryBlock()) || setup_sentinel == nullptr;
        bool may_open = blockMayOpenAtEntry(&BB);
        for (auto &I : BB) {
            // In the entry block, skip instructions until after the setup point
            if (!past_setup) {
                if (&I == setup_sentinel) {
                    past_setup = true;
                }
                continue;
            }
            if (isPublishStore(&I)) {
                may_open = true;
                continue;
            }
            if (!may_open)
                continue;

            // Stores, atomics, and volatile loads are unsafe points only in
            // instrumented functions (those with cancellation points of
            // their own). In a merely-reset_safe function, its explicit
            // operations are covered by the IPO contract that let the caller
            // keep the region open - only calls can smuggle in machinery
            // that is not.
            //
            // Check for stores (the reset_ctx stores we just created carry
            // the reset_safe metadata). Atomic stores are unsafe points like
            // plain ones: a reset delivered around e.g. a lock-release store
            // would leave the lock owned forever.
            if (auto *SI = dyn_cast<StoreInst>(&I)) {
                if (instrumented && !hasResetSafeMetadata(SI))
                    UnsafePoints.push_back(SI);
            }
            // Atomic read-modify-write operations publish state a reset
            // could tear (e.g. a cmpxchg acquiring a user spin lock).
            else if (isa<AtomicCmpXchgInst>(&I) || isa<AtomicRMWInst>(&I)) {
                if (instrumented && !hasResetSafeMetadata(&I))
                    UnsafePoints.push_back(&I);
            }
            // Volatile loads can have side effects (MMIO, read-to-clear
            // hardware registers): a reset delivered after such a load has
            // taken effect would silently abandon it. The pass's own
            // bookkeeping loads are non-volatile and thus exempt.
            else if (auto *LI = dyn_cast<LoadInst>(&I)) {
                if (instrumented && LI->isVolatile() && !hasResetSafeMetadata(LI))
                    UnsafePoints.push_back(LI);
            }
            // Check for calls (but not debug intrinsics, lifetime markers, etc.)
            else if (auto *CI = dyn_cast<CallInst>(&I)) {
                // Skip debug intrinsics and other harmless intrinsics
                if (isa<DbgInfoIntrinsic>(CI))
                    continue;
                if (CI->isLifetimeStartOrEnd())
                    continue;

                // Check for reset_safe metadata (in both walks: an untagged
                // call in a merely-reset_safe function may invoke code whose
                // own effects are weaker than the statement-level refinement
                // that proved this function reset_safe, e.g. after constant
                // propagation - only tagged callees are known to participate
                // in a spanned region). Even a tagged call is an unsafe point
                // when it is implicitly-inserted runtime machinery (the tag
                // describes the source statement's IPO contract, not the
                // runtime frames implementing it).
                if (!hasResetSafeMetadata(CI) || isImplicitRuntimeCall(CI) || isRuntimeMemoryAlloc(CI)) {
                    // Also skip intrinsic calls that are known safe
                    Function *Callee = CI->getCalledFunction();
                    if (Callee && Callee->isIntrinsic()) {
                        Intrinsic::ID ID = Callee->getIntrinsicID();
                        if (ID == Intrinsic::lifetime_start ||
                            ID == Intrinsic::lifetime_end ||
                            ID == Intrinsic::dbg_declare ||
                            ID == Intrinsic::dbg_value ||
                            ID == Intrinsic::dbg_label ||
                            ID == Intrinsic::assume ||
                            ID == Intrinsic::expect ||
                            ID == Intrinsic::prefetch) {
                            continue;
                        }
                        // Pure computation (llvm.maximum, llvm.fma, ...): nothing to tear
                        if (CI->doesNotAccessMemory() && !CI->mayHaveSideEffects() && CI->willReturn())
                            continue;
                    }
                    // Skip the setjmp and safepoint calls we just created
                    if (Callee && (Callee->getName() == jl_setjmp_name ||
                                   Callee->getName() == "julia.safepoint"))
                        continue;
                    // Known-safe julia runtime intrinsics: they neither observe
                    // nor publish state a reset could tear. The address
                    // conversions commonly appear as ccall argument-conversion
                    // glue (unsafe_convert of a mutable object), and
                    // `julia.objref_slot` for loads of references. They
                    // must not invalidate a reset region published across an
                    // adjacent reset-safe foreign call.
                    if (Callee && (Callee == pointer_from_objref_func ||
                                   Callee == pointer_to_objref_func ||
                                   isObjrefSlotFunc(Callee) || Callee == gc_loaded_func))
                        continue;
                    // Reads the type tag of an object, for example for `isa`
                    if (Callee && Callee == typeof_func)
                        continue;
                    // Allocations and write barriers are safe to span:
                    // FinalLowerGC (stock and MMTk) lowers annotated sites
                    // to the *_reset_safe runtime entry points, which
                    // unpublish the region around the operation and
                    // republish it on the way out (so the region even
                    // survives the operation).
                    if (isResetSafeAlloc(CI) || isWriteBarrierFunc(Callee))
                        continue;
                    UnsafePoints.push_back(CI);
                }
            }
        }
    }

    // For the non-instrumented walk, only materialize the task/reset_ctx
    // address computation once we know there is something to drop.
    if (!UnsafePoints.empty() && !reset_ctx_ptr)
        computeResetCtxPtr(F, pgcstack_inst);

    // Insert reset_ctx = NULL before each unsafe point. The clear is
    // volatile and separated from the unsafe operation by a single-thread
    // (signal) fence: no later pass may move the operation above the clear -
    // a delivery observing the still-published region after the operation
    // executed would longjmp over its effects.
    for (Instruction *I : UnsafePoints) {
        if (!reset_ctx_ptr)
            continue;

        insertClear(I);
        Changed = true;
    }

    // Insert reset_ctx = NULL before all return instructions
    // This is necessary because the cancel_ucontext buffer is stack-allocated,
    // and becomes invalid when the function returns. (Only functions that
    // establish regions of their own need this: a non-instrumented function
    // returning inside a caller's region must leave it published.)
    if (instrumented && reset_ctx_ptr) {
        LLVMContext &LLVMCtx = F.getContext();
        Type *PtrTy = PointerType::getUnqual(LLVMCtx);
        Value *null_ptr = ConstantPointerNull::get(cast<PointerType>(PtrTy));

        for (auto &BB : F) {
            auto *RI = dyn_cast<ReturnInst>(BB.getTerminator());
            if (!RI)
                continue;
            // No teardown where no region can be open at the return
            bool may_open = blockMayOpenAtEntry(&BB);
            if (!may_open) {
                for (auto &I : BB) {
                    if (isPublishStore(&I)) {
                        may_open = true;
                        break;
                    }
                }
            }
            if (!may_open)
                continue;
            // LLVM requires a musttail call to be immediately followed
            // (modulo an optional bitcast) by the return, so no teardown may
            // be inserted between them: it goes in front of the call
            // instead. This is done unconditionally - metadata is not a
            // reliable proxy for whether the unsafe-point walk already
            // cleared before the call (exempt calls, e.g.
            // julia.pointer_from_objref, get no clear), and a duplicate
            // clear is harmless.
            Instruction *InsertPt = RI;
            if (CallInst *MTC = BB.getTerminatingMustTailCall())
                InsertPt = MTC;
            IRBuilder<> Builder(InsertPt);
            StoreInst *store = Builder.CreateAlignedStore(null_ptr, reset_ctx_ptr, Align(sizeof(void*)), /*isVolatile*/true);
            store->setOrdering(AtomicOrdering::Monotonic);
            setResetSafeMetadata(store);
            ++ResetCtxClearsInserted;
        }
    }

    if (!Points.empty())
        saveValues(F, Points);

    // Annotate the allocation and write-barrier sites that may execute while
    // a reset region is published: FinalLowerGC lowers exactly these to the
    // *_reset_safe runtime entry points, which unpublish/republish the
    // region themselves (no per-site drop is needed, and the region survives
    // the operation). Carrying an open region is a per-site property, not a
    // function-level one, so track the clears and publishes inserted above
    // through each block: a site escapes annotation only when every path to
    // it has already cleared the region, or when no publication reaches it
    // at all. Block entry state comes from the reachability computed above
    // (everything, for a function that may inherit an open region from its
    // caller); an unneeded annotation only costs the entry point's (cheap)
    // region handling.
    for (auto &BB : F) {
        bool region_open = blockMayOpenAtEntry(&BB);
        for (auto &I : BB) {
            if (auto *SI = dyn_cast<StoreInst>(&I)) {
                if (reset_ctx_ptr && SI->getPointerOperand() == reset_ctx_ptr)
                    region_open = !isa<ConstantPointerNull>(SI->getValueOperand());
            }
            else if (auto *CI = dyn_cast<CallInst>(&I)) {
                Function *Callee = CI->getCalledFunction();
                if (!Callee)
                    continue;
                if (region_open && (isResetSafeAlloc(CI) || isWriteBarrierFunc(Callee))) {
                    CI->setMetadata("julia.reset_region", MDNode::get(F.getContext(), {}));
                    Changed = true;
                }
            }
        }
    }

    return Changed;
}

} // anonymous namespace

PreservedAnalyses CancellationLoweringPass::run(Function &F, FunctionAnalysisManager &AM) {
    CancellationLowering CL(*F.getParent());
    if (CL.runOnFunction(F)) {
#ifdef JL_VERIFY_PASSES
        assert(!verifyLLVMIR(F));
#endif
        return PreservedAnalyses::none();
    }
    return PreservedAnalyses::all();
}
