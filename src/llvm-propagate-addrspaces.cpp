// This file is a part of Julia. License is MIT: https://julialang.org/license

#include "llvm-version.h"

#include <llvm-c/Core.h>
#include <llvm-c/Types.h>

#include <llvm/ADT/SetVector.h>
#include <llvm/ADT/SmallPtrSet.h>
#include <llvm/ADT/Statistic.h>
#include <llvm/Analysis/CFG.h>
#include <llvm/Analysis/LoopAccessAnalysis.h>
#include <llvm/Analysis/LoopInfo.h>
#include <llvm/IR/Value.h>
#include <llvm/IR/ValueMap.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Dominators.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/IntrinsicInst.h>
#include <llvm/IR/InstVisitor.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Pass.h>
#include <llvm/Support/Debug.h>
#include <llvm/Transforms/Utils/BasicBlockUtils.h>
#include <llvm/Transforms/Utils/Local.h>

#include <set>

#include "passes.h"
#include "llvm-codegen-shared.h"

#define DEBUG_TYPE "propagate_julia_addrspaces"

using namespace llvm;

STATISTIC(UnifiedLoops,
          "Number of loops whose untracked accesses were moved to a GC address space");

/* This pass performs propagation of addrspace information that is legal from
   the frontend definition, but illegal by general IR semantics. In particular,
   this includes:
      - Changing the address space of a load/store if the base pointer is
        in an untracked address space
      - Commuting GEPs and addrspace casts

    This is most useful for removing superfluous casts that can inhibit LLVM
    optimizations.
*/

namespace {
struct PropagateJuliaAddrspacesVisitor : public InstVisitor<PropagateJuliaAddrspacesVisitor> {
    DenseMap<Value *, Value *> LiftingMap;
    SmallPtrSet<Value *, 4> Visited;
    SmallVector<Instruction *, 0> ToDelete;
    SmallVector<std::pair<Instruction *, Instruction *>, 0> ToInsert;

public:
    Value *LiftPointer(Module *M, Value *V, Instruction *InsertPt=nullptr);
    void visitMemop(Instruction &I, Type *T, unsigned OpIndex);
    void visitLoadInst(LoadInst &LI);
    void visitStoreInst(StoreInst &SI);
    void visitAtomicCmpXchgInst(AtomicCmpXchgInst &SI);
    void visitAtomicRMWInst(AtomicRMWInst &SI);
    void visitMemSetInst(MemSetInst &MI);
    void visitMemTransferInst(MemTransferInst &MTI);

private:
    void PoisonValues(SmallVectorImpl<Value *> &Worklist);
};
}  // anonymous namespace

static unsigned getValueAddrSpace(Value *V) {
    return V->getType()->getPointerAddressSpace();
}

static bool isSpecialAS(unsigned AS) {
    return AddressSpace::FirstSpecial <= AS && AS <= AddressSpace::LastSpecial;
}

void PropagateJuliaAddrspacesVisitor::PoisonValues(SmallVectorImpl<Value *> &Worklist) {
    while (!Worklist.empty()) {
        Value *CurrentV = Worklist.back();
        Worklist.pop_back();
        // Constant data (undef, poison, null, ...) is uniqued per context and
        // its users span unrelated functions.
        if (isa<ConstantData>(CurrentV))
            continue;
        for (Value *User : CurrentV->users()) {
            if (Visited.count(User))
                continue;
            Visited.insert(User);
            Worklist.push_back(User);
        }
    }
}

Value *PropagateJuliaAddrspacesVisitor::LiftPointer(Module *M, Value *V, Instruction *InsertPt) {
    SmallVector<Value *, 4> Stack;
    SmallVector<Value *, 0> Worklist;
    std::set<Value *> LocalVisited;
    // We need to ensure all non-null leaves agree on an address space in
    // order to lift them. This affects GPU backends where allocas might live
    // in a different AS than global consts for example
    unsigned LiftAS = UINT_MAX;
    auto mergeLeafAS = [&](Value *Leaf) -> bool {
        while (!LiftingMap.count(Leaf)) {
            if (auto *BCI = dyn_cast<BitCastInst>(Leaf))
                Leaf = BCI->getOperand(0);
            else if (auto *ACI = dyn_cast<AddrSpaceCastInst>(Leaf))
                Leaf = ACI->getOperand(0);
            else
                break;
        }
        if (isa<ConstantPointerNull>(Leaf))
            return true; // null can be lifted into any address space
        auto It = LiftingMap.find(Leaf);
        if (It != LiftingMap.end())
            Leaf = It->second;
        unsigned AS = getValueAddrSpace(Leaf);
        if (isSpecialAS(AS))
            return false;
        if (LiftAS == UINT_MAX)
            LiftAS = AS;
        return LiftAS == AS;
    };
    Worklist.push_back(V);
    // Follow pointer casts back, see if we're based on a pointer in
    // an untracked address space, in which case we're allowed to drop
    // intermediate addrspace casts.
    while (!Worklist.empty()) {
        Value *CurrentV = Worklist.back();
        Worklist.pop_back();
        if (LocalVisited.count(CurrentV)) {
            continue;
        }
        while (true) {
            if (auto *BCI = dyn_cast<BitCastInst>(CurrentV))
                CurrentV = BCI->getOperand(0);
            else if (auto *ACI = dyn_cast<AddrSpaceCastInst>(CurrentV)) {
                CurrentV = ACI->getOperand(0);
                if (!isSpecialAS(getValueAddrSpace(ACI))) {
                    if (!mergeLeafAS(CurrentV))
                        return nullptr;
                    break;
                }
            }
            else if (auto *GEP = dyn_cast<GetElementPtrInst>(CurrentV)) {
                if (LiftingMap.count(GEP)) {
                    if (!mergeLeafAS(GEP))
                        return nullptr;
                    break;
                } else if (Visited.count(GEP)) {
                    return nullptr;
                }
                Stack.push_back(GEP);
                LocalVisited.insert(GEP);
                CurrentV = GEP->getOperand(0);
            } else if (auto *Phi = dyn_cast<PHINode>(CurrentV)) {
                if (LiftingMap.count(Phi)) {
                    if (!mergeLeafAS(Phi))
                        return nullptr;
                    break;
                }
                for (Value *Incoming : Phi->incoming_values()) {
                    Worklist.push_back(Incoming);
                }
                Stack.push_back(Phi);
                LocalVisited.insert(Phi);
                break;
            } else if (auto *Select = dyn_cast<SelectInst>(CurrentV)) {
                if (LiftingMap.count(Select)) {
                    if (!mergeLeafAS(Select))
                        return nullptr;
                    break;
                } else if (Visited.count(Select)) {
                    return nullptr;
                }
                // Push one of the branches onto the worklist, continue with the other one
                // directly
                Worklist.push_back(Select->getOperand(2));
                Stack.push_back(Select);
                LocalVisited.insert(Select);
                CurrentV = Select->getOperand(1);
            } else if (isa<ConstantPointerNull>(CurrentV)) {
                // It's always legal to lift null pointers into any address space
                break;
            } else {
                // Ok, we've reached a leaf - check if it is eligible for lifting
                if (!CurrentV->getType()->isPtrOrPtrVectorTy() ||
                    isSpecialAS(getValueAddrSpace(CurrentV))) {
                    if (Visited.count(CurrentV))
                        return nullptr;
                    // If not, poison all (recursive) users of this value, to prevent
                    // looking at them again in future iterations.
                    Worklist.clear();
                    Worklist.push_back(CurrentV);
                    Visited.insert(CurrentV);
                    PoisonValues(Worklist);
                    return nullptr;
                }
                if (!mergeLeafAS(CurrentV))
                    return nullptr;
                break;
            }
        }
    }

    if (LiftAS == UINT_MAX) {
        // Use alloca AS if there are no non-null leaves
        LiftAS = M->getDataLayout().getAllocaAddrSpace();
    }

    // Go through and insert lifted versions of all instructions on the list.
    SmallVector<Value *, 0> ToRevisit;
    for (Value *V : Stack) {
        if (LiftingMap.count(V))
            continue;
        if (isa<GetElementPtrInst>(V) || isa<PHINode>(V) || isa<SelectInst>(V)) {
            Instruction *InstV = cast<Instruction>(V);
            Instruction *NewV = InstV->clone();
            ToInsert.push_back(std::make_pair(NewV, InstV));
            Type *NewRetTy = PointerType::get(InstV->getContext(), LiftAS);
            NewV->mutateType(NewRetTy);
            LiftingMap[InstV] = NewV;
            ToRevisit.push_back(NewV);
        }
    }
    auto CollapseCastsAndLift = [&](Value *CurrentV, Instruction *InsertPt) -> Value * {
        PointerType *TargetType = PointerType::get(CurrentV->getContext(), LiftAS);
        while (!LiftingMap.count(CurrentV)) {
            if (isa<BitCastInst>(CurrentV))
                CurrentV = cast<BitCastInst>(CurrentV)->getOperand(0);
            else if (isa<AddrSpaceCastInst>(CurrentV))
                CurrentV = cast<AddrSpaceCastInst>(CurrentV)->getOperand(0);
            else
                break;
        }
        if (isa<ConstantPointerNull>(CurrentV)) {
            return ConstantPointerNull::get(TargetType);
        }
        if (LiftingMap.count(CurrentV))
            CurrentV = LiftingMap[CurrentV];
        assert(CurrentV->getType() == TargetType);
        return CurrentV;
    };

    // Now go through and update the operands
    for (Value *V : ToRevisit) {
        if (GetElementPtrInst *NewGEP = dyn_cast<GetElementPtrInst>(V)) {
            NewGEP->setOperand(GetElementPtrInst::getPointerOperandIndex(),
                CollapseCastsAndLift(NewGEP->getOperand(GetElementPtrInst::getPointerOperandIndex()),
                NewGEP));
        } else if (PHINode *NewPhi = dyn_cast<PHINode>(V)) {
            for (size_t i = 0; i < NewPhi->getNumIncomingValues(); ++i) {
                NewPhi->setIncomingValue(i, CollapseCastsAndLift(NewPhi->getIncomingValue(i),
                    NewPhi->getIncomingBlock(i)->getTerminator()));
            }
        } else if (SelectInst *NewSelect = dyn_cast<SelectInst>(V)) {
            NewSelect->setOperand(1, CollapseCastsAndLift(NewSelect->getOperand(1), NewSelect));
            NewSelect->setOperand(2, CollapseCastsAndLift(NewSelect->getOperand(2), NewSelect));
        } else {
            assert(false && "Shouldn't have reached here");
        }
    }

    return CollapseCastsAndLift(V, InsertPt);
}

void PropagateJuliaAddrspacesVisitor::visitMemop(Instruction &I, Type *T, unsigned OpIndex) {
    Value *Original = I.getOperand(OpIndex);
    unsigned AS = Original->getType()->getPointerAddressSpace();
    if (!isSpecialAS(AS))
        return;
    Value *Replacement = LiftPointer(I.getModule(), Original, &I);
    if (!Replacement)
        return;
    I.setOperand(OpIndex, Replacement);
}

void PropagateJuliaAddrspacesVisitor::visitLoadInst(LoadInst &LI) {
    visitMemop(LI, LI.getType(), LoadInst::getPointerOperandIndex());
}

void PropagateJuliaAddrspacesVisitor::visitStoreInst(StoreInst &SI) {
    visitMemop(SI, SI.getValueOperand()->getType(), StoreInst::getPointerOperandIndex());
}

void PropagateJuliaAddrspacesVisitor::visitAtomicCmpXchgInst(AtomicCmpXchgInst &SI) {
    visitMemop(SI, SI.getNewValOperand()->getType(), AtomicCmpXchgInst::getPointerOperandIndex());
}

void PropagateJuliaAddrspacesVisitor::visitAtomicRMWInst(AtomicRMWInst &SI) {
    visitMemop(SI, SI.getType(), AtomicRMWInst::getPointerOperandIndex());
}

void PropagateJuliaAddrspacesVisitor::visitMemSetInst(MemSetInst &MI) {
    unsigned AS = MI.getDestAddressSpace();
    if (!isSpecialAS(AS))
        return;
    Value *Replacement = LiftPointer(MI.getModule(), MI.getRawDest());
    if (!Replacement)
        return;
    Function *TheFn = Intrinsic::getOrInsertDeclaration(MI.getModule(), MI.getIntrinsicID(),
        {Replacement->getType(), MI.getLength()->getType()});
    MI.setCalledFunction(TheFn);
    MI.setArgOperand(0, Replacement);
}

void PropagateJuliaAddrspacesVisitor::visitMemTransferInst(MemTransferInst &MTI) {
    unsigned DestAS = MTI.getDestAddressSpace();
    unsigned SrcAS = MTI.getSourceAddressSpace();
    if (!isSpecialAS(DestAS) && !isSpecialAS(SrcAS))
        return;
    Value *Dest = MTI.getRawDest();
    if (isSpecialAS(DestAS)) {
        Value *Replacement = LiftPointer(MTI.getModule(), Dest, &MTI);
        if (Replacement)
            Dest = Replacement;
    }
    Value *Src = MTI.getRawSource();
    if (isSpecialAS(SrcAS)) {
        Value *Replacement = LiftPointer(MTI.getModule(), Src, &MTI);
        if (Replacement)
            Src = Replacement;
    }
    if (Dest == MTI.getRawDest() && Src == MTI.getRawSource())
        return;
    Function *TheFn = Intrinsic::getOrInsertDeclaration(MTI.getModule(), MTI.getIntrinsicID(),
        {Dest->getType(), Src->getType(),
         MTI.getOperand(2)->getType()});
    MTI.setCalledFunction(TheFn);
    MTI.setArgOperand(0, Dest);
    MTI.setArgOperand(1, Src);
}

static bool propagateJuliaAddrspaces(Function &F) {
    PropagateJuliaAddrspacesVisitor visitor;
    visitor.visit(F);
    for (auto it : visitor.ToInsert)
        it.first->insertBefore(it.second->getIterator());
    for (Instruction *I : visitor.ToDelete)
        I->eraseFromParent();
    visitor.ToInsert.clear();
    visitor.ToDelete.clear();
    visitor.LiftingMap.clear();
    visitor.Visited.clear();
    return true;
}
PreservedAnalyses PropagateJuliaAddrspacesPass::run(Function &F, FunctionAnalysisManager &AM) {
    bool modified = propagateJuliaAddrspaces(F);

#ifdef JL_VERIFY_PASSES
    assert(!verifyLLVMIR(F));
#endif
    if (modified) {
        return PreservedAnalyses::allInSet<CFGAnalyses>();
    } else {
        return PreservedAnalyses::all();
    }
}

/* UnifyLoopAddrspaces lets LLVM vectorize loops that access untracked memory (e.g. through
   a `Ptr`) as well as the data of an object. This may take a check at run time that the two
   do not overlap, but LLVM only compares pointers in the same address space, so the pass
   casts the untracked ones to that of the data.

   The pointer to the data has to keep its address space, since the comparison is a use of
   the object, which has to be alive for it. The cast of an untracked pointer is legal, as
   long as no object is loaded through it: LateLowerGCFrame may assume that such an object
   is rooted by the one that the address belongs to.
*/

// If `L` can't be vectorized for lack of a check that untracked memory and the data of an
// object don't overlap, get the address space of that data, or else `Generic`.
static unsigned findUncheckedData(Loop &L, LoopAccessInfoManager &LAIs) JL_NOTSAFEPOINT
{
    // LoopAccessAnalysis keeps the pointers if it gives up because of their address spaces
    const RuntimePointerChecking &Checks = *LAIs.getInfo(L).getRuntimePointerChecking();
    unsigned NumPointers = Checks.Pointers.size();
    for (unsigned i = 0; i < NumPointers; i++) {
        unsigned AS = getValueAddrSpace(Checks.Pointers[i].PointerValue);
        if (AS != AddressSpace::Loaded && AS != AddressSpace::Derived)
            continue;
        for (unsigned j = 0; j < NumPointers; j++) {
            if (getValueAddrSpace(Checks.Pointers[j].PointerValue) ==
                    AddressSpace::Generic &&
                Checks.needsChecking(i, j))
                return AS;
        }
    }
    return AddressSpace::Generic;
}

static bool unifyLoopAddrspaces(Loop &L, LoopAccessInfoManager &LAIs) JL_NOTSAFEPOINT
{
    SmallVector<Instruction *, 8> Accesses;
    SmallSetVector<Value *, 16> Pointers;
    bool HasData = false;
    for (BasicBlock *BB : L.blocks()) {
        for (Instruction &I : *BB) {
            Value *Ptr = getLoadStorePointerOperand(&I);
            if (!Ptr)
                continue;
            if (getValueAddrSpace(Ptr) != AddressSpace::Generic) {
                HasData = true;
                continue;
            }
            if (CountTrackedPointers(getLoadStoreType(&I)).count != 0)
                return false;
            Accesses.push_back(&I);
            Pointers.insert(Ptr);
        }
    }
    if (!HasData || Accesses.empty())
        return false;
    // Find the pointers that the addresses are computed from. This includes GEPs outside of
    // the loop, since ScalarEvolution can't relate the results of different casts.
    SmallVector<Value *, 8> Bases;
    SmallVector<Instruction *, 16> Computed;
    for (unsigned i = 0; i < Pointers.size(); i++) {
        auto *I = dyn_cast<Instruction>(Pointers[i]);
        bool InLoop = I && L.contains(I);
        if (I && (isa<GetElementPtrInst>(I) || (InLoop && isa<PHINode, SelectInst>(I)))) {
            Computed.push_back(I);
            for (Value *Op : I->operands()) {
                if (Op->getType()->isPointerTy())
                    Pointers.insert(Op);
            }
        }
        else if (InLoop) {
            return false;
        }
        else {
            Bases.push_back(Pointers[i]);
        }
    }
    unsigned AS = findUncheckedData(L, LAIs);
    if (AS == AddressSpace::Generic)
        return false;

    // Cast the bases, and compute the other pointers from these casts
    Type *CastTy = PointerType::get(L.getHeader()->getContext(), AS);
    BasicBlock &Entry = L.getHeader()->getParent()->getEntryBlock();
    SmallDenseMap<Value *, Instruction *> Casts;
    for (Value *Base : Bases) {
        auto *I = dyn_cast<Instruction>(Base);
        auto InsertPt = I ? *I->getInsertionPointAfterDef() : Entry.getFirstInsertionPt();
        Casts[Base] = new AddrSpaceCastInst(Base, CastTy, "", InsertPt);
    }
    for (Instruction *I : Computed) {
        Instruction *Cast = I->clone();
        Cast->mutateType(CastTy);
        Cast->insertBefore(I->getIterator());
        Cast->takeName(I);
        Casts[I] = Cast;
    }
    for (Instruction *I : Computed) {
        for (Use &Op : Casts[I]->operands()) {
            if (Instruction *Cast = Casts.lookup(Op))
                Op = Cast;
        }
    }
    for (Instruction *I : Accesses) {
        unsigned OpIndex = isa<LoadInst>(I) ? LoadInst::getPointerOperandIndex() :
                                              StoreInst::getPointerOperandIndex();
        I->setOperand(OpIndex, Casts[I->getOperand(OpIndex)]);
    }
    SmallVector<WeakTrackingVH, 16> Unused(Computed.begin(), Computed.end());
    RecursivelyDeleteTriviallyDeadInstructionsPermissive(Unused);
    DeleteDeadPHIs(L.getHeader());
    UnifiedLoops++;
    return true;
}

PreservedAnalyses UnifyLoopAddrspacesPass::run(Function &F, FunctionAnalysisManager &AM)
{
    LoopInfo &LI = AM.getResult<LoopAnalysis>(F);
    if (LI.empty())
        return PreservedAnalyses::all();
    LoopAccessInfoManager &LAIs = AM.getResult<LoopAccessAnalysis>(F);
    bool Changed = false;
    for (Loop *L : LI.getLoopsInPreorder()) {
        if (L->isInnermost())
            Changed |= unifyLoopAddrspaces(*L, LAIs);
    }
    if (!Changed) {
        // LoopVectorize simplifies the loops before it asks for this again
        PreservedAnalyses PA = PreservedAnalyses::all();
        PA.abandon<LoopAccessAnalysis>();
        return PA;
    }
#ifdef JL_VERIFY_PASSES
    assert(!verifyLLVMIR(F));
#endif
    PreservedAnalyses PA;
    PA.preserveSet<CFGAnalyses>();
    return PA;
}
