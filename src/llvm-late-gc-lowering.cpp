// This file is a part of Julia. License is MIT: https://julialang.org/license

#include "llvm-gc-interface-passes.h"
#include "llvm/ADT/DenseMap.h"
#include "llvm/Analysis/ValueTracking.h"
#include "llvm/IR/InlineAsm.h"
#include "llvm/IR/InstIterator.h"
#include "llvm/IR/Intrinsics.h"
#include "llvm/Support/Casting.h"

#define DEBUG_TYPE "late_lower_gcroot"

static unsigned getValueAddrSpace(Value *V) {
    return V->getType()->getPointerAddressSpace();
}

static bool isTrackedValue(Value *V) {
    PointerType *PT = dyn_cast<PointerType>(V->getType()->getScalarType());
    return PT && PT->getAddressSpace() == AddressSpace::Tracked;
}

static bool isSpecialPtr(Type *Ty) {
    PointerType *PTy = dyn_cast<PointerType>(Ty);
    if (!PTy)
        return false;
    unsigned AS = PTy->getAddressSpace();
    return AddressSpace::FirstSpecial <= AS && AS <= AddressSpace::LastSpecial;
}

// return how many Special pointers are in T (count > 0),
// and if there is anything else in T (all == false)
CountTrackedPointers::CountTrackedPointers(Type *T, bool ignore_loaded) {
    if (isa<PointerType>(T)) {
        if (isSpecialPtr(T)) {
            if (ignore_loaded && T->getPointerAddressSpace() == AddressSpace::Loaded)
                return;
            count++;
            if (T->getPointerAddressSpace() != AddressSpace::Tracked)
                derived = true;
        }
    } else if (isa<StructType>(T) || isa<ArrayType>(T) || isa<VectorType>(T)) {
        for (Type *ElT : T->subtypes()) {
            auto sub = CountTrackedPointers(ElT, ignore_loaded);
            count += sub.count;
            all &= sub.all;
            derived |= sub.derived;
        }
        if (isa<ArrayType>(T))
            count *= cast<ArrayType>(T)->getNumElements();
        else if (isa<VectorType>(T)) {
            ElementCount EC = cast<VectorType>(T)->getElementCount();
            count *= EC.getKnownMinValue();
        }
    }
    if (count == 0)
        all = false;
}

static bool hasLoadedTy(Type *T) {
    if (isa<PointerType>(T)) {
        if (T->getPointerAddressSpace() == AddressSpace::Loaded)
            return true;
    } else if (isa<StructType>(T) || isa<ArrayType>(T) || isa<VectorType>(T)) {
        for (Type *ElT : T->subtypes()) {
            if (hasLoadedTy(ElT))
                return true;
        }
    }
    return false;
}


static unsigned getCompositeNumElements(Type *T) {
    if (auto *ST = dyn_cast<StructType>(T))
        return ST->getNumElements();
    else if (auto *AT = dyn_cast<ArrayType>(T))
        return AT->getNumElements();
    else {
        ElementCount EC = cast<VectorType>(T)->getElementCount();
        return EC.getKnownMinValue();
    }
}

// Walk through a Type, and record the element path to every tracked value inside
static void TrackCompositeType(Type *T, SmallVector<unsigned, 0> &Idxs, SmallVector<SmallVector<unsigned, 0>, 0> &Numberings) {
    if (isa<PointerType>(T)) {
        if (isSpecialPtr(T))
            Numberings.push_back(Idxs);
    }
    else if (isa<StructType>(T) || isa<ArrayType>(T) || isa<VectorType>(T)) {
        unsigned Idx, NumEl = getCompositeNumElements(T);
        for (Idx = 0; Idx < NumEl; Idx++) {
            Idxs.push_back(Idx);
            Type *ElT = GetElementPtrInst::getTypeAtIndex(T, Idx);
            TrackCompositeType(ElT, Idxs, Numberings);
            Idxs.pop_back();
        }
    }
}

SmallVector<SmallVector<unsigned, 0>, 0> TrackCompositeType(Type *T) {
    SmallVector<unsigned, 0> Idxs;
    SmallVector<SmallVector<unsigned, 0>, 0> Numberings;
    TrackCompositeType(T, Idxs, Numberings);
    return Numberings;
}


// Walk through simple expressions until we hit something that requires root numbering
// If the input value is a scalar (pointer), we may return a composite value as base
// in which case the second member of the pair is the index of the value in the vector.
static std::pair<Value*,int> FindBaseValue(const State &S, Value *V, bool UseCache = true) {
    Value *CurrentV = V;
    int fld_idx = -1;
    while (true) {
        if (UseCache) {
            if (CurrentV->getType()->isPointerTy()) {
                auto it = S.AllPtrNumbering.find(CurrentV);
                if (it != S.AllPtrNumbering.end())
                    return std::make_pair(CurrentV, fld_idx);
            } else {
                auto it = S.AllCompositeNumbering.find(CurrentV);
                if (it != S.AllCompositeNumbering.end())
                    return std::make_pair(CurrentV, fld_idx);
            }
        }
        // Note that this is true:
        //   assert(fld_idx == -1 ? CurrentV->getType()->isPointerTy() : CurrentV->getType()->isVectorPointerTy());
        if (isa<BitCastInst>(CurrentV))
            CurrentV = cast<BitCastInst>(CurrentV)->getOperand(0);
        else if (isa<AddrSpaceCastInst>(CurrentV)) {
            Value *NewV = cast<AddrSpaceCastInst>(CurrentV)->getOperand(0);
            if (getValueAddrSpace(NewV) == 0)
                break;
            CurrentV = NewV;
        } else if (auto *Freeze = dyn_cast<FreezeInst>(CurrentV)) {
            CurrentV = Freeze->getOperand(0); // Can be formed by optimizations, treat as a no-op
        } else if (auto *GEP = dyn_cast<GetElementPtrInst>(CurrentV)) {
            CurrentV = GEP->getOperand(0);
            // GEP can make vectors from a single base pointer
            if (fld_idx != -1 && !isa<VectorType>(CurrentV->getType())) {
                fld_idx = -1;
            }
        }
        else if (auto EEI = dyn_cast<ExtractElementInst>(CurrentV)) {
            assert(CurrentV->getType()->isPointerTy() && fld_idx == -1);
            if (auto IdxOp = dyn_cast<ConstantInt>(EEI->getIndexOperand())) {
                fld_idx = IdxOp->getLimitedValue(INT_MAX);
                CurrentV = EEI->getVectorOperand();
            }
            else
                break;
        }
        else if (auto LI = dyn_cast<LoadInst>(CurrentV)) {
            if (hasLoadedTy(LI->getType())) {
                // This is the old (now deprecated) implementation for loaded.
                // New code should use the gc_loaded intrinsic to ensure that
                // the load is paired with the correct Tracked value.
                CurrentV = LI->getPointerOperand();
                fld_idx = -1;
                if (!isSpecialPtr(CurrentV->getType())) {
                    // This could really be anything, but it's not loaded
                    // from a tracked pointer, so it doesn't matter what
                    // it is--just pick something simple.
                    CurrentV = ConstantPointerNull::get(PointerType::get(V->getContext(), 0));
                }
                continue;
            }
            // In general a load terminates a walk
            break;
        }
        else if (auto LI = dyn_cast<AtomicCmpXchgInst>(CurrentV)) {
            // In general a load terminates a walk
            (void)LI;
            break;
        }
        else if (auto LI = dyn_cast<AtomicRMWInst>(CurrentV)) {
            // In general a load terminates a walk
            (void)LI;
            break;
        }
        else if (auto *II = dyn_cast<IntrinsicInst>(CurrentV)) {
            if (II->getIntrinsicID() == Intrinsic::masked_load ||
                II->getIntrinsicID() == Intrinsic::masked_gather) {
                // Some intrinsics behave like LoadInst followed by a SelectInst
                // This should never happen in a derived addrspace (since those cannot be stored to memory)
                // so we don't need to lift these operations, but we do need to check if it's loaded and continue walking the base pointer
                if (auto VTy = dyn_cast<VectorType>(II->getType())) {
                    if (hasLoadedTy(VTy->getElementType())) {
                        // LLVM 22 dropped the alignment operand from masked.load/gather,
                        // shifting mask and passthrough down by one.
                        Value *Mask = II->getArgOperand(1);
                        Value *Passthrough = II->getArgOperand(2);
                        if (!isa<Constant>(Mask) || !cast<Constant>(Mask)->isAllOnesValue()) {
                            // undef until DefinePointers made it null
                            assert(isa<Constant>(Passthrough) && cast<Constant>(Passthrough)->isNullValue() && "unimplemented");
                            (void)Passthrough;
                        }
                        CurrentV = II->getOperand(0);
                        if (II->getIntrinsicID() == Intrinsic::masked_load) {
                            fld_idx = -1;
                            if (!isSpecialPtr(CurrentV->getType())) {
                                CurrentV = ConstantPointerNull::get(PointerType::get(V->getContext(), 0));
                            }
                        } else {
                            if (auto VTy2 = dyn_cast<VectorType>(CurrentV->getType())) {
                                if (!isSpecialPtr(VTy2->getElementType())) {
                                    CurrentV = ConstantPointerNull::get(PointerType::get(V->getContext(), 0));
                                    fld_idx = -1;
                                }
                            }
                        }
                        continue;
                    }
                }
                // In general a load terminates a walk
                break;
            }
            else if (II->getIntrinsicID() == Intrinsic::vector_extract) {
                if (auto VTy = dyn_cast<VectorType>(II->getType())) {
                    if (hasLoadedTy(VTy->getElementType())) {
                        Value *Idx = II->getOperand(1);
                        if (!isa<ConstantInt>(Idx)) {
                            assert(isa<UndefValue>(Idx) && "unimplemented");
                            (void)Idx;
                        }
                        CurrentV = II->getOperand(0);
                        fld_idx = -1;
                        continue;
                    }
                }
                break;
            } else {
                // Unknown Intrinsic
                break;
            }
        }
        else if (auto CI = dyn_cast<CallInst>(CurrentV)) {
            auto callee = CI->getCalledFunction();
            if (callee && callee->getName() == "julia.gc_loaded") {
                CurrentV = CI->getArgOperand(0);
                continue;
            }
            // Unknown Call
            break;
        }
        else {
            // Unknown Instruction
            break;
        }
    }
    assert(isa<LoadInst>(CurrentV) || isa<CallInst>(CurrentV) ||
           isa<AtomicCmpXchgInst>(CurrentV) || isa<AtomicRMWInst>(CurrentV) ||
           isa<Argument>(CurrentV) || isa<SelectInst>(CurrentV) ||
           isa<PHINode>(CurrentV) || isa<AddrSpaceCastInst>(CurrentV) ||
           isa<Constant>(CurrentV) || isa<AllocaInst>(CurrentV) ||
           isa<InsertValueInst>(CurrentV) ||
           isa<ExtractValueInst>(CurrentV) ||
           isa<InsertElementInst>(CurrentV) ||
           isa<ExtractElementInst>(CurrentV) ||
           isa<ShuffleVectorInst>(CurrentV));
    return std::make_pair(CurrentV, fld_idx);
}

Value *LateLowerGCFrame::MaybeExtractScalar(State &S, std::pair<Value*,int> ValExpr, Instruction *InsertBefore) {
    Value *V = ValExpr.first;
    if (isa<PointerType>(V->getType())) {
        assert(ValExpr.second == -1);
        if (!isTrackedValue(V)) {
            int BaseNumber = NumberBase(S, V);
            if (BaseNumber >= 0)
                V = GetPtrForNumber(S, BaseNumber, InsertBefore);
            else
                V = ConstantPointerNull::get(cast<PointerType>(T_prjlvalue));
        }
    }
    else if (ValExpr.second != -1) {
        auto Tracked = TrackCompositeType(V->getType());
        auto Idxs = ArrayRef<unsigned>(Tracked[ValExpr.second]);
        auto IdxsNotVec = Idxs.slice(0, Idxs.size() - 1);
        Type *FinalT = ExtractValueInst::getIndexedType(V->getType(), IdxsNotVec);
        bool IsVector = isa<VectorType>(FinalT);
        PointerType *T = cast<PointerType>(
            GetElementPtrInst::getTypeAtIndex(FinalT, Idxs.back()));
        if (T->getAddressSpace() != AddressSpace::Tracked) {
            // if V isn't tracked, get the shadow def
            auto Numbers = NumberAllBase(S, V);
            int BaseNumber = Numbers[ValExpr.second];
            if (BaseNumber >= 0)
                V = GetPtrForNumber(S, BaseNumber, InsertBefore);
            else
                V = ConstantPointerNull::get(cast<PointerType>(T_prjlvalue));
            return V;
        }
        IRBuilder<InstSimplifyFolder> foldbuilder(InsertBefore->getContext(), InstSimplifyFolder(InsertBefore->getModule()->getDataLayout()));
        foldbuilder.SetInsertPoint(InsertBefore);
        if (Idxs.size() > IsVector)
            V = foldbuilder.CreateExtractValue(V, IsVector ? IdxsNotVec : Idxs);
        if (IsVector)
            V = foldbuilder.CreateExtractElement(V, ConstantInt::get(Type::getInt32Ty(V->getContext()), Idxs.back()));
    }
    return V;
}

SmallVector<Value*, 0> LateLowerGCFrame::MaybeExtractVector(State &S, Value *BaseVec, Instruction *InsertBefore) {
    auto Numbers = NumberAllBase(S, BaseVec);
    SmallVector<Value*, 0> V{Numbers.size()};
    Value *V_rnull = ConstantPointerNull::get(cast<PointerType>(T_prjlvalue));
    for (unsigned i = 0; i < V.size(); ++i) {
        if (Numbers[i] >= 0) // ignores undef and poison values
            V[i] = GetPtrForNumber(S, Numbers[i], InsertBefore);
        else
            V[i] = V_rnull;
    }
    return V;
}

Value *LateLowerGCFrame::GetPtrForNumber(State &S, unsigned Num, Instruction *InsertBefore)
{
    Value *Val = S.ReversePtrNumbering[Num];
    unsigned Idx = -1;
    if (!isa<PointerType>(Val->getType())) {
        const SmallVector<int, 0> &AllNums = S.AllCompositeNumbering[Val];
        for (Idx = 0; Idx < AllNums.size(); ++Idx) {
            if ((unsigned)AllNums[Idx] == Num)
                break;
        }
        assert(Idx < AllNums.size());
    }
    return MaybeExtractScalar(S, std::make_pair(Val, Idx), InsertBefore);
}

void LateLowerGCFrame::LiftSelect(State &S, SelectInst *SI) {
    if (isa<PointerType>(SI->getType()) ?
            S.AllPtrNumbering.count(SI) :
            S.AllCompositeNumbering.count(SI)) {
        // already visited here--nothing to do
        return;
    }
    assert(!isTrackedValue(SI));
    SmallVector<int, 0> Numbers;
    unsigned NumRoots = 1;
    Type *STy = SI->getType();
    if (!isa<PointerType>(STy))
        Numbers.resize(CountTrackedPointers(STy).count, -1);
    // find the base root for the arguments
    Value *TrueBase = MaybeExtractScalar(S, FindBaseValue(S, SI->getTrueValue(), false), SI);
    Value *FalseBase = MaybeExtractScalar(S, FindBaseValue(S, SI->getFalseValue(), false), SI);
    SmallVector<Value*, 0> TrueBases;
    SmallVector<Value*, 0> FalseBases;
    if (!isa<PointerType>(TrueBase->getType())) {
        TrueBases = MaybeExtractVector(S, TrueBase, SI);
        assert(TrueBases.size() == Numbers.size());
        NumRoots = TrueBases.size();
    }
    if (!isa<PointerType>(FalseBase->getType())) {
        FalseBases = MaybeExtractVector(S, FalseBase, SI);
        assert(FalseBases.size() == Numbers.size());
        NumRoots = FalseBases.size();
    }
    if (isa<PointerType>(SI->getType()) ?
            S.AllPtrNumbering.count(SI) :
            S.AllCompositeNumbering.count(SI)) {
        // MaybeExtractScalar or MaybeExtractVector handled this for us (recursively, though a PHINode)
        return;
    }
    // need to handle each element (may just be one scalar)
    for (unsigned i = 0; i < NumRoots; ++i) {
        Value *TrueElem;
        if (isa<PointerType>(TrueBase->getType()))
            TrueElem = TrueBase;
        else
            TrueElem = TrueBases[i];
        Value *FalseElem;
        if (isa<PointerType>(FalseBase->getType()))
            FalseElem = FalseBase;
        else
            FalseElem = FalseBases[i];
        Value *Cond = SI->getCondition();
        if (isa<VectorType>(Cond->getType())) {
            Cond = ExtractElementInst::Create(Cond,
                    ConstantInt::get(Type::getInt32Ty(Cond->getContext()), i),
                    "", SI->getIterator());
        }
        assert(FalseElem->getType() == TrueElem->getType());
        SelectInst *SelectBase = SelectInst::Create(Cond, TrueElem, FalseElem, "gclift", SI->getIterator());
        int Number = ++S.MaxPtrNumber;
        S.AllPtrNumbering[SelectBase] = Number;
        S.ReversePtrNumbering[Number] = SelectBase;
        if (isa<PointerType>(SI->getType()))
            S.AllPtrNumbering[SI] = Number;
        else
            Numbers[i] = Number;
    }
    if (auto VTy = dyn_cast<FixedVectorType>(SI->getType())) {
        if (NumRoots != Numbers.size()) {
            // broadcast the scalar root number to fill the vector
            assert(NumRoots == 1);
            int Number = Numbers[0];
            Numbers.resize(0);
            ElementCount EC = VTy->getElementCount();
            Numbers.resize(EC.getKnownMinValue(), Number);
        }
    }
    if (!isa<PointerType>(SI->getType()))
        S.AllCompositeNumbering[SI] = Numbers;
}

void LateLowerGCFrame::LiftExtractElement(State &S, ExtractElementInst *EEI) {
    if (S.AllPtrNumbering.count(EEI))
        return; // already visited here--nothing to do
    assert(!isTrackedValue(EEI) && !isa<ConstantInt>(EEI->getIndexOperand()));
    Value *Base = MaybeExtractScalar(S, FindBaseValue(S, EEI->getVectorOperand(), false), EEI);
    if (S.AllPtrNumbering.count(EEI))
        return; // handled recursively for us
    if (isa<PointerType>(Base->getType())) {
        S.AllPtrNumbering[EEI] = Number(S, Base);
        return;
    }
    SmallVector<Value*, 0> Bases = MaybeExtractVector(S, Base, EEI);
    IRBuilder<> builder(EEI);
    Value *BaseVec = PoisonValue::get(FixedVectorType::get(T_prjlvalue, Bases.size()));
    for (unsigned i = 0; i < Bases.size(); ++i) {
        assert(Bases[i]->getType() == T_prjlvalue);
        BaseVec = builder.CreateInsertElement(BaseVec, Bases[i], i);
    }
    Value *lift = builder.CreateExtractElement(BaseVec, EEI->getIndexOperand(), "gclift");
    S.AllPtrNumbering[EEI] = Number(S, lift);
}

void LateLowerGCFrame::LiftPhi(State &S, PHINode *Phi) {
    if (isa<PointerType>(Phi->getType()) ?
            S.AllPtrNumbering.count(Phi) :
            S.AllCompositeNumbering.count(Phi))
        return;
    // need to handle each element (may just be one scalar)
    SmallVector<PHINode *, 2> lifted;
    SmallVector<int, 0> Numbers;
    unsigned NumRoots = 1;
    Type *PTy = Phi->getType();
    if (!isa<PointerType>(PTy)) {
        NumRoots = CountTrackedPointers(PTy).count;
        Numbers.resize(NumRoots);
    }
    for (unsigned i = 0; i < NumRoots; ++i) {
        PHINode *lift = PHINode::Create(T_prjlvalue, Phi->getNumIncomingValues(), "gclift", Phi->getIterator());
        int Number = ++S.MaxPtrNumber;
        S.AllPtrNumbering[lift] = Number;
        S.ReversePtrNumbering[Number] = lift;
        if (isa<PointerType>(PTy))
            S.AllPtrNumbering[Phi] = Number;
        else
            Numbers[i] = Number;
        lifted.push_back(lift);
    }
    if (!isa<PointerType>(Phi->getType()))
        S.AllCompositeNumbering[Phi] = Numbers;
    SmallVector<DenseMap<Value*, Value*>, 4> CastedRoots(NumRoots);
    for (unsigned i = 0; i < Phi->getNumIncomingValues(); ++i) {
        Value *Incoming = Phi->getIncomingValue(i);
        BasicBlock *IncomingBB = Phi->getIncomingBlock(i);
        Instruction *Terminator = IncomingBB->getTerminator();
        Value *Base = MaybeExtractScalar(S, FindBaseValue(S, Incoming, false), Terminator);
        SmallVector<Value*, 0> IncomingBases;
        if (!isa<PointerType>(Base->getType())) {
            IncomingBases = MaybeExtractVector(S, Base, Terminator);
            assert(IncomingBases.size() == NumRoots);
        }
        for (unsigned i = 0; i < NumRoots; ++i) {
            PHINode *lift = lifted[i];
            Value *BaseElem;
            if (isa<PointerType>(Base->getType()))
                BaseElem = Base;
            else
                BaseElem = IncomingBases[i];
            assert(BaseElem->getType() == T_prjlvalue);
            lift->addIncoming(BaseElem, IncomingBB);
        }
    }
}

int LateLowerGCFrame::NumberBase(State &S, Value *CurrentV)
{
    auto it = S.AllPtrNumbering.find(CurrentV);
    if (it != S.AllPtrNumbering.end())
        return it->second;
    int Number;
    if (isa<Constant>(CurrentV)) {
        // Perm rooted
        Number = -2;
    } else if (isa<Argument>(CurrentV) || isa<AllocaInst>(CurrentV) ||
            (isa<AddrSpaceCastInst>(CurrentV) && !isTrackedValue(CurrentV))) {
        // We know this is rooted in the parent
        // future note: we could choose to exclude argument of type CalleeRooted here
        Number = -1;
    } else if (!isSpecialPtr(CurrentV->getType())) {
        // Externally rooted somehow hopefully (otherwise there's a bug in the
        // input IR)
        Number = -1;
    } else if (isa<LoadInst>(CurrentV) &&
            isDerivedLoadFromConstMemory(cast<LoadInst>(CurrentV))) {
        // Perm rooted
        Number = -2;
    } else if (isa<SelectInst>(CurrentV) && !isTrackedValue(CurrentV)) {
        LiftSelect(S, cast<SelectInst>(CurrentV));
        Number = S.AllPtrNumbering[CurrentV];
        return Number;
    } else if (isa<PHINode>(CurrentV) && !isTrackedValue(CurrentV)) {
        LiftPhi(S, cast<PHINode>(CurrentV));
        Number = S.AllPtrNumbering[CurrentV];
        return Number;
    } else if (isa<ExtractElementInst>(CurrentV) && !isTrackedValue(CurrentV)) {
        LiftExtractElement(S, cast<ExtractElementInst>(CurrentV));
        Number = S.AllPtrNumbering[CurrentV];
        return Number;
    } else if (isa<ExtractValueInst>(CurrentV)) {
        auto Numbers = NumberAllBase(S, CurrentV);
        assert(Numbers.size() == 1);
        Number = Numbers[0];
    } else {
        assert((CurrentV->getType()->isPointerTy() && isTrackedValue(CurrentV)));
        Number = ++S.MaxPtrNumber;
        S.ReversePtrNumbering[Number] = CurrentV;
    }
    S.AllPtrNumbering[CurrentV] = Number;
    return Number;
}

int LateLowerGCFrame::Number(State &S, Value *V) {
    assert(isSpecialPtr(V->getType()));
    auto CurrentV = FindBaseValue(S, V);
    int Number;
    if (CurrentV.second == -1) {
        Number = NumberBase(S, CurrentV.first);
    } else {
        auto Numbers = NumberAllBase(S, CurrentV.first);
        Number = Numbers[CurrentV.second];
    }
    if (V != CurrentV.first)
        S.AllPtrNumbering[V] = Number;
    return Number;
}

// assign pointer numbers to a def instruction
SmallVector<int, 0> LateLowerGCFrame::NumberAllBase(State &S, Value *CurrentV) {
    if (isa<PointerType>(CurrentV->getType())) {
        auto it = S.AllPtrNumbering.find(CurrentV);
        if (it != S.AllPtrNumbering.end())
            return SmallVector<int, 0>({it->second});
    } else {
        auto it = S.AllCompositeNumbering.find(CurrentV);
        if (it != S.AllCompositeNumbering.end())
            return it->second;
    }

    SmallVector<int, 0> Numbers;
    auto tracked = CountTrackedPointers(CurrentV->getType());
    if (tracked.count == 0)
        return Numbers;
    if (isa<Constant>(CurrentV) || isa<AllocaInst>(CurrentV) || isa<Argument>(CurrentV) ||
            (isa<AddrSpaceCastInst>(CurrentV) && !isTrackedValue(CurrentV))) {
        Numbers.resize(tracked.count, -1);
    }
    else if (auto *SVI = dyn_cast<ShuffleVectorInst>(CurrentV)) {
        SmallVector<int, 0> Numbers1 = NumberAll(S, SVI->getOperand(0));
        SmallVector<int, 0> Numbers2 = NumberAll(S, SVI->getOperand(1));
        auto Mask = SVI->getShuffleMask();
        for (auto idx : Mask) {
            if (idx == -1) {
                Numbers.push_back(-1);
            } else if ((unsigned)idx < Numbers1.size()) {
                Numbers.push_back(Numbers1[idx]);
            } else {
                Numbers.push_back(Numbers2[idx - Numbers1.size()]);
            }
        }
    } else if (auto *IEI = dyn_cast<InsertElementInst>(CurrentV)) {
        // TODO: handle non-constant: LiftInsertElement(S, IEI)
        unsigned idx = cast<ConstantInt>(IEI->getOperand(2))->getZExtValue();
        Numbers = NumberAll(S, IEI->getOperand(0));
        int ElNumber = Number(S, IEI->getOperand(1));
        Numbers[idx] = ElNumber;
    // C++17
    // } else if (auto *II = dyn_cast<IntrinsicInst>(CurrentV); II && II->getIntrinsicID() == Intrinsic::vector_insert) {
    } else if (isa<IntrinsicInst>(CurrentV) && cast<IntrinsicInst>(CurrentV)->getIntrinsicID() == Intrinsic::vector_insert) {
        auto *II = dyn_cast<IntrinsicInst>(CurrentV);
        // Vector insert is a bit like a shuffle so use the same approach
        SmallVector<int, 0> Numbers1 = NumberAll(S, II->getOperand(0));
        SmallVector<int, 0> Numbers2 = NumberAll(S, II->getOperand(1));
        unsigned first_idx = cast<ConstantInt>(II->getOperand(2))->getZExtValue();
        for (unsigned i = 0; i < Numbers1.size(); ++i) {
            if (i < first_idx)
                Numbers.push_back(Numbers1[i]);
            else if (i - first_idx < Numbers2.size())
                Numbers.push_back(Numbers2[i - first_idx]);
            else
                Numbers.push_back(Numbers1[i]);
        }
    } else if (auto *IVI = dyn_cast<InsertValueInst>(CurrentV)) {
        Numbers = NumberAll(S, IVI->getAggregateOperand());
        auto Tracked = TrackCompositeType(IVI->getType());
        assert(Tracked.size() == Numbers.size());
        SmallVector<int, 0> InsertNumbers = NumberAll(S, IVI->getInsertedValueOperand());
        auto Idxs = IVI->getIndices();
        unsigned j = 0;
        for (unsigned i = 0; i < Tracked.size(); ++i) {
            auto Elem = ArrayRef<unsigned>(Tracked[i]);
            if (Elem.size() < Idxs.size())
                continue;
            if (Idxs.equals(Elem.slice(0, Idxs.size()))) // Tracked.startswith(Idxs)
                Numbers[i] = InsertNumbers[j++];
        }
        assert(j == InsertNumbers.size());
    } else if (auto *EVI = dyn_cast<ExtractValueInst>(CurrentV)) {
        auto BaseNumbers = NumberAll(S, EVI->getAggregateOperand());
        auto Tracked = TrackCompositeType(EVI->getAggregateOperand()->getType());
        assert(Tracked.size() == BaseNumbers.size());
        auto Idxs = EVI->getIndices();
        for (unsigned i = 0; i < Tracked.size(); ++i) {
            auto Elem = ArrayRef<unsigned>(Tracked[i]);
            if (Elem.size() < Idxs.size())
                continue;
            if (Idxs.equals(Elem.slice(0, Idxs.size()))) // Tracked.startswith(Idxs)
                Numbers.push_back(BaseNumbers[i]);
        }
        assert(CountTrackedPointers(EVI->getType()).count == Numbers.size());
    } else if (tracked.derived) {
        if (isa<SelectInst>(CurrentV)) {
            LiftSelect(S, cast<SelectInst>(CurrentV));
        } else if (isa<PHINode>(CurrentV)) {
            LiftPhi(S, cast<PHINode>(CurrentV));
        // } else if (isa<ExtractElementInst>(CurrentV)) { // TODO: lifting for non constant index
        } else {
            CurrentV->print(errs());
            llvm_unreachable("Unexpected generating operation for derived values");
        }
        if (isa<PointerType>(CurrentV->getType())) {
            auto Number = S.AllPtrNumbering[CurrentV];
            Numbers.resize(1, Number);
        } else {
            Numbers = S.AllCompositeNumbering[CurrentV];
        }
    } else {
        assert((isa<LoadInst>(CurrentV) || isa<CallInst>(CurrentV) || isa<PHINode>(CurrentV) || isa<SelectInst>(CurrentV) ||
                isa<AtomicCmpXchgInst>(CurrentV) || isa<AtomicRMWInst>(CurrentV) ||
                (isa<AddrSpaceCastInst>(CurrentV) && getValueAddrSpace(cast<AddrSpaceCastInst>(CurrentV)->getOperand(0)) == 0))
                && "unexpected def expression");
        // This is simple, we can just number them sequentially
        for (unsigned i = 0; i < tracked.count; ++i) {
            int Num = ++S.MaxPtrNumber;
            Numbers.push_back(Num);
            S.ReversePtrNumbering[Num] = CurrentV;
        }
    }
    if (isa<PointerType>(CurrentV->getType())) {
        assert(Numbers.size() == 1);
        S.AllPtrNumbering[CurrentV] = Numbers[0];
    } else {
        S.AllCompositeNumbering[CurrentV] = Numbers;
    }
    return Numbers;
}

// gets the pointer number for every gc tracked value inside V
SmallVector<int, 0> LateLowerGCFrame::NumberAll(State &S, Value *V) {
    if (isa<PointerType>(V->getType())) {
        auto it = S.AllPtrNumbering.find(V);
        if (it != S.AllPtrNumbering.end())
            return SmallVector<int, 0>({it->second});
    } else {
        auto it = S.AllCompositeNumbering.find(V);
        if (it != S.AllCompositeNumbering.end())
            return it->second;
    }
    SmallVector<int, 0> Numbers;
    auto tracked = CountTrackedPointers(V->getType());
    if (tracked.count == 0)
        return Numbers;
    auto CurrentV = FindBaseValue(S, V);
    int Number = -1;
    if (isa<PointerType>(CurrentV.first->getType())) {
        // Base turned out to be a single pointer--number it
        assert(CurrentV.second == -1);
        Number = NumberBase(S, CurrentV.first);
        Numbers.resize(tracked.count, Number);
    } else {
        // Base turned out to be an aggregate--get all numbers for it, then sub-select
        Numbers = NumberAllBase(S, CurrentV.first);
        if (CurrentV.second != -1) {
            Number = Numbers[CurrentV.second]; // only needed a subset of the values
            Numbers.resize(tracked.count, Number);
        }
        else {
            assert(!isa<PointerType>(V->getType()));
        }
    }
    if (CurrentV.first != V) {
        if (isa<PointerType>(V->getType())) {
            S.AllPtrNumbering[V] = Number;
        } else {
            S.AllCompositeNumbering[V] = Numbers;
        }
    }
    return Numbers;
}


static bool HasBitSet(const LargeSparseBitVector &BV, unsigned Bit) {
    return BV.test(Bit);
}

static bool HasBitSet(const BitVector &BV, unsigned Bit) {
    return Bit < BV.size() && BV[Bit];
}

static void NoteDef(State &S, BBState &BBS, int Num) {
    assert(Num >= 0);
    assert(!BBS.Defs.test(Num) && "SSA Violation or misnumbering?");
    BBS.Defs.set(Num);
    BBS.UpExposedUses.reset(Num);
    // This value could potentially be live at any following safe point
    // if it ends up live out, so add it to the LiveIfLiveOut lists for all
    // following safepoints.
    if (BBS.HasSafepoint)
        for (int Safepoint = BBS.FirstSafepoint; Safepoint >= BBS.LastSafepoint; --Safepoint)
            S.LiveIfLiveOut[Safepoint].push_back(Num);
}

bool LateLowerGCFrame::MaybeNoteDef(State &S, BBState &BBS, Value *Def,
                                    SmallVector<int, 1> &&RefinedPtr) {
    Type *RT = Def->getType();
    if (isa<PointerType>(RT)) {
        if (!isSpecialPtr(RT))
            return false;
        assert(isTrackedValue(Def) && "Returned value of GC interest, but not tracked?");
        int Num = Number(S, Def);
        NoteDef(S, BBS, Num);
        if (!RefinedPtr.empty())
            S.Refinements[Num] = std::move(RefinedPtr);
        return true;
    }
    else {
        SmallVector<int, 0> Nums = NumberAll(S, Def);
        for (int Num : Nums) {
            NoteDef(S, BBS, Num);
            if (!RefinedPtr.empty())
                S.Refinements[Num] = RefinedPtr;
        }
        return !Nums.empty();
    }
}

static int NoteSafepoint(State &S, BBState &BBS, CallInst *CI, SmallVectorImpl<int> &CalleeRoots) {
    assert(BBS.FirstSafepoint == -1 || BBS.FirstSafepoint == S.MaxSafepointNumber);
    int Number = ++S.MaxSafepointNumber;
    S.SafepointNumbering.push_back(CI);
    // Note which pointers are upward exposed live here. They need to be
    // considered live at this safepoint even when they have a def earlier
    // in this BB (i.e. even when they don't participate in the dataflow
    // computation)
    S.LiveSets.push_back(BBS.UpExposedUses);
    S.LiveIfLiveOut.push_back(SmallVector<int, 0>{});
    S.CalleeRoots.push_back(std::move(CalleeRoots));
    BBS.HasSafepoint = true;
    if (BBS.LastSafepoint == -1)
        BBS.LastSafepoint = Number;
    BBS.FirstSafepoint = Number;
    return Number;
}

void LateLowerGCFrame::NoteUse(State &S, BBState &BBS, Value *V, LargeSparseBitVector &Uses, Function &F) {
    // Short circuit to avoid having to deal with vectors of constants, etc.
//#ifndef NDEBUG
//    if (isa<PointerType>(V->getType())) {
//        if (isSpecialPtr(V->getType()))
//            if (isa<UndefValue>(V) && !isa<PoisonValue>(V))
//                F.dump();
//    }
//#endif
    if (isa<Constant>(V))
        return;
    if (isa<PointerType>(V->getType())) {
        if (isSpecialPtr(V->getType())) {
            int Num = Number(S, V);
            if (Num < 0)
                return;
            Uses.set(Num);
        }
    } else {
        SmallVector<int, 0> Nums = NumberAll(S, V);
        for (int Num : Nums) {
            if (Num < 0)
                continue;
            Uses.set(Num);
        }
    }
}

void LateLowerGCFrame::NoteOperandUses(State &S, BBState &BBS, Instruction &UI) {
    for (Use &U : UI.operands()) {
        NoteUse(S, BBS, U, *UI.getFunction());
    }
}

template <typename VisitInst, typename callback>
void RecursivelyVisit(callback f, Value *V) {
    for (Use &VU : V->uses()) {
        User *TheUser = VU.getUser();
        if (isa<VisitInst>(TheUser))
            f(VU);
        if (isa<CallInst>(TheUser) || isa<LoadInst>(TheUser) ||
            isa<SelectInst>(TheUser) || isa<PHINode>(TheUser) || // TODO: should these be removed from this list?
            isa<StoreInst>(TheUser) || isa<PtrToIntInst>(TheUser) ||
            isa<ICmpInst>(TheUser) || isa<InsertElementInst>(TheUser)|| // ICmpEQ/ICmpNE can be used with ptr types
            isa<AtomicCmpXchgInst>(TheUser) || isa<AtomicRMWInst>(TheUser))
            continue;
        if (isa<GetElementPtrInst>(TheUser) || isa<BitCastInst>(TheUser) || isa<AddrSpaceCastInst>(TheUser)) {
            RecursivelyVisit<VisitInst, callback>(f, TheUser);
            continue;
        }
        llvm_dump(V);
        llvm_dump(TheUser);
        errs() << "Unexpected instruction\n";
        abort();
    }
}

static void dumpBitVectorValues(State &S, LargeSparseBitVector &BV, ModuleSlotTracker &MST) {
    bool first = true;
    for (auto Idx : BV) {
        if (!first)
            dbgs() << ", ";
        first = false;
        S.ReversePtrNumbering[Idx]->printAsOperand(dbgs(), false, MST);
    }
}

static void dumpBBState(const BasicBlock &BB, State &S, ModuleSlotTracker &MST)
{
    dbgs() << "Liveness analysis for BB " << BB.getName();
    dbgs() << "\n\tDefs: ";
    dumpBitVectorValues(S, S.BBStates[&BB].Defs, MST);
    dbgs() << "\n\tPhiOuts: ";
    dumpBitVectorValues(S, S.BBStates[&BB].PhiOuts, MST);
    dbgs() << "\n\tUpExposedUses: ";
    dumpBitVectorValues(S, S.BBStates[&BB].UpExposedUses, MST);
    dbgs() << "\n\tLiveIn: ";
    dumpBitVectorValues(S, S.BBStates[&BB].LiveIn, MST);
    dbgs() << "\n\tLiveOut: ";
    dumpBitVectorValues(S, S.BBStates[&BB].LiveOut, MST);
    dbgs() << "\n";
}

JL_USED_FUNC static void dumpBBState(const BasicBlock &BB, State &S)
{
    ModuleSlotTracker MST(BB.getParent()->getParent());
    dumpBBState(BB, S, MST);
}


/* Debugging utility to dump liveness information */
JL_USED_FUNC static void dumpLivenessState(Function &F, State &S) {
    ModuleSlotTracker MST(F.getParent());
    for (auto &BB : F) {
        return dumpBBState(BB, S, MST);
    }
}

typedef llvm::SmallPtrSet<PHINode*, 1> PhiSet;

static bool isLoadFromConstGV(LoadInst *LI, bool &task_local, PhiSet *seen = nullptr);
static bool isLoadFromConstGV(Value *v, bool &task_local, PhiSet *seen = nullptr)
{
    v = v->stripInBoundsOffsets();
    if (auto LI = dyn_cast<LoadInst>(v))
        return isLoadFromConstGV(LI, task_local, seen);
    if (auto gv = dyn_cast<GlobalVariable>(v))
        return isConstGV(gv);
    // null pointer
    if (isa<ConstantData>(v))
        return true;
    // literal pointers
    if (auto CE = dyn_cast<ConstantExpr>(v))
        return (CE->getOpcode() == Instruction::IntToPtr &&
                isa<ConstantData>(CE->getOperand(0)));
    if (auto SL = dyn_cast<SelectInst>(v))
        return (isLoadFromConstGV(SL->getTrueValue(), task_local, seen) &&
                isLoadFromConstGV(SL->getFalseValue(), task_local, seen));
    if (auto Phi = dyn_cast<PHINode>(v)) {
        PhiSet ThisSet(&Phi, &Phi);
        if (!seen)
            seen = &ThisSet;
        else if (seen->count(Phi))
            return true;
        else
            seen->insert(Phi);
        auto n = Phi->getNumIncomingValues();
        for (unsigned i = 0; i < n; ++i) {
            if (!isLoadFromConstGV(Phi->getIncomingValue(i), task_local, seen)) {
                return false;
            }
        }
        return true;
    }
    if (auto call = dyn_cast<CallInst>(v)) {
        auto callee = call->getCalledFunction();
        if (callee && callee->getName() == "julia.typeof") {
            return true;
        }
        if (callee && callee->getName() == "julia.get_pgcstack") {
            task_local = true;
            return true;
        }
        if (callee && callee->getName() == "julia.gc_loaded") {
            return isLoadFromConstGV(call->getArgOperand(0), task_local, seen) &&
                   isLoadFromConstGV(call->getArgOperand(1), task_local, seen);
        }
    }
    if (isa<Argument>(v)) {
        task_local = true;
        return true;
    }
    return false;
}

// Check if this can be traced through constant loads to a constant global
// or otherwise globally rooted value.
// Almost all `tbaa_const` loads satisfies this with the exception of
// task local constants which are constant as far as the code is concerned but aren't
// global constants. For task local constant `task_local` will be true when this function
// returns.
//
// The white list implemented here and above in `isLoadFromConstGV(Value*)` should
// cover all the cases we and LLVM generates.
static bool isLoadFromConstGV(LoadInst *LI, bool &task_local, PhiSet *seen)
{
    // We only emit single slot GV in codegen
    // but LLVM global merging can change the pointer operands to GEPs/bitcasts
    auto load_base = LI->getPointerOperand()->stripInBoundsOffsets();
    assert(load_base); // Static analyzer
    auto gv = dyn_cast<GlobalVariable>(load_base);
    if (isLoadFromRootedRegion(LI)) {
        if (gv)
            return true;
        return isLoadFromConstGV(load_base, task_local, seen);
    }
    if (gv)
        return isConstGV(gv);
    return false;
}

static uint64_t getLoadValueAlign(LoadInst *LI)
{
    MDNode *md = LI->getMetadata(LLVMContext::MD_align);
    if (!md)
        return 1;
    return mdconst::extract<ConstantInt>(md->getOperand(0))->getLimitedValue();
}

SmallVector<int, 1> LateLowerGCFrame::GetPHIRefinements(PHINode *Phi, State &S)
{
    // The returned vector can violate the domination property of the Refinements map.
    // However, we can't know for sure if this is valid here since incoming values
    // that does not dominate the PHI node may be externally rooted (i.e. can be refined to -1)
    // We only know that after scanning the whole function so we'll record the possibly invalid
    // edges here and fix them up at the end of `LocalScan`. (See `FixUpRefinements` below).
    auto nIncoming = Phi->getNumIncomingValues();
    SmallVector<int, 1> RefinedPtr(nIncoming);
    for (unsigned i = 0; i < nIncoming; ++i)
        RefinedPtr[i] = Number(S, Phi->getIncomingValue(i));
    return RefinedPtr;
}

JL_USED_FUNC static void DumpRefinements(State *S)
{
    for (auto &kv: S->Refinements) {
        int Num = kv.first;
        if (Num < 0)
            continue;
        dbgs() << "Refinements for " << Num << "  --  ";
        auto V = S->ReversePtrNumbering[Num];
        llvm_dump(V);
        for (auto refine: kv.second) {
            if (refine < 0) {
                dbgs() << "  " << (int)refine;
                continue;
            }
            dbgs() << "  " << (int)refine << ": ";
            auto R = S->ReversePtrNumbering[refine];
            llvm_dump(R);
        }
    }
}

void LateLowerGCFrame::FixUpRefinements(ArrayRef<int> PHINumbers, State &S)
{
    // Now we have all the possible refinement information, we can remove ones for the invalid

    // * First find all values that must be externally rooted.
    //   Values may either be obviously externally rooted (e.g. arguments) - (this is indicated by a
    //   value of -1 or -2 in the refinement map), or may be externally rooted by refinement to other
    //   values. Thus a value is not externally rooted if it either:
    //   either:
    //     - Has no refinements (all obviously externally rooted values are annotated by -1/-2 in the
    //       refinement map).
    //     - Recursively reaches a not-externally rooted value through its refinements
    //
    //   We compute this set by first assuming all values are externally rooted and then iteratively
    //   removing the ones that are not.
    BitVector extern_rooted(S.MaxPtrNumber + 1, true);
    BitVector perm_rooted(S.MaxPtrNumber + 1, true);

    //   * First clear all values that are not derived from anything.
    //     This only needs to be done once.
    for (int i = 0; i <= S.MaxPtrNumber; i++) {
        auto it = S.Refinements.find(i);
        if (it == S.Refinements.end() || it->second.empty()) {
            extern_rooted[i] = false;
            perm_rooted[i] = false;
        }
    }
    //   * Then remove values reachable from those values recursively
    bool changed;
    do {
        changed = false;
        for (auto &kv: S.Refinements) {
            int Num = kv.first;
            // Already cleared.
            if (!HasBitSet(extern_rooted, Num))
                continue;
            for (auto refine: kv.second) {
                if (refine == -2) {
                    continue;
                }
                else if (refine == -1) {
                    if (HasBitSet(perm_rooted, Num)) {
                        changed = true;
                        perm_rooted[Num] = false;
                    }
                    continue;
                }
                else if (!HasBitSet(extern_rooted, refine)) {
                    changed = true;
                    extern_rooted[Num] = false;
                    perm_rooted[Num] = false;
                    break;
                }
                else if (!HasBitSet(perm_rooted, refine)) {
                    if (HasBitSet(perm_rooted, Num)) {
                        changed = true;
                        perm_rooted[Num] = false;
                    }
                }
            }
        }
    } while (changed);
    //   * Now the `extern_rooted` and `perm_rooted` map is accurate,
    //     normalize all externally rooted values.
    for (auto &kv: S.Refinements) {
        int Num = kv.first;
        if (HasBitSet(perm_rooted, Num)) {
            // For permanently rooted values, set their refinements simply to `{-2}`
            kv.second.resize(1);
            kv.second[0] = -2;
            continue;
        }
        else if (HasBitSet(extern_rooted, Num)) {
            // For externally rooted values, set their refinements simply to `{-1}`
            kv.second.resize(1);
            kv.second[0] = -1;
            continue;
        }
        for (auto &refine: kv.second) {
            // For other values,
            // remove all externally rooted values from their refinements (replace with -1)
            // No need to handle -2 specially since it won't make a difference.
            if (HasBitSet(extern_rooted, refine)) {
                refine = -1;
            }
        }
    }
    // Scan all phi node refinements and remove all invalid ones.
    // As a generalization to what we did to externally rooted values above,
    // we can also relax non-dominating (invalid) refinements to the refinements of those values
    // If all of those values dominate the phi node then the phi node can be refined to
    // those values instead.
    // While we recursively relax the refinement, we need to keep track of the values we've
    // visited in order to not scan them again.
    BitVector visited(S.MaxPtrNumber + 1, false);
    for (auto Num: PHINumbers) {
        // Not sure if `Num` can be `-1`
        if (Num < 0 || HasBitSet(extern_rooted, Num))
            continue;
        // N.B.: We reset the bit vector below on every iteration
        visited[Num] = true;
        auto Phi = cast<PHINode>(S.ReversePtrNumbering[Num]);
        auto &RefinedPtr = S.Refinements[Num];
        unsigned j = 0; // new length
        for (unsigned i = 0; i < RefinedPtr.size(); i++) {
            auto refine = RefinedPtr[i];
            if (refine < 0 || visited[refine])
                continue;
            visited[refine] = true;
            if (i != j)
                RefinedPtr[j] = refine;
            j++;
            if (auto inst = dyn_cast<Instruction>(S.ReversePtrNumbering[refine])) {
                if (!S.DT)
                    S.DT = &GetDT();
                if (S.DT->dominates(inst, Phi))
                    continue;
                // Decrement `j` so we'll overwrite/ignore it.
                j--;
                // Non-dominating refinement
                auto it = S.Refinements.find(refine);
                if (it != S.Refinements.end() && !it->second.empty()) {
                    // Found a replacement, replace current element.
                    auto &NewRefinedPtr = it->second;
                    unsigned n = NewRefinedPtr.size();
                    // First fill in the gap between `i` and `j`
                    unsigned k = 0;
                    for (; k < n && i >= j + k; k++)
                        RefinedPtr[i - k] = NewRefinedPtr[k];
                    i = i - k;
                    if (k < n)
                        RefinedPtr.append(it->second.begin() + k, it->second.end());
                    continue;
                }
                // Invalid - Remove All refinements
                RefinedPtr.resize(0);
                break;
            }
        }
        if (!RefinedPtr.empty()) {
            // `j == 0` here means that everything is externally rooted.
            // This should have been handled by the first loop above.
            assert(j != 0 && j <= RefinedPtr.size());
            RefinedPtr.resize(j);
        } else {
            S.Refinements.erase(Num);
        }
        visited.reset();
    }
}

// Look through selects and phis to find all possible alloca bases of a pointer.
// Returns an empty set if a non-alloca base is encountered. The bases may differ
// in size and type (e.g. after SimplifyCFG sinks stores to different allocas into
// a common successor), so callers must handle each base on its own.
static SmallSetVector<AllocaInst *, 1> FindAllocaBases(Value *V) {
    SmallSetVector<AllocaInst *, 1> allocas;
    if (AllocaInst *AI = dyn_cast<AllocaInst>(V)) {
        allocas.insert(AI); // Found it directly
    }
    else {
        SmallVector<Value *, 8> worklist;
        SmallPtrSet<Value *, 8> visited;
        worklist.push_back(V);
        visited.insert(V);
        while (!worklist.empty()) {
            Value *W = worklist.pop_back_val();
            if (AllocaInst *Alloca = dyn_cast<AllocaInst>(W->stripInBoundsOffsets())) {
                allocas.insert(Alloca); // Found a candidate
            }
            else if (PHINode *Phi = dyn_cast<PHINode>(W)) {
                for (Value *Incoming : Phi->incoming_values()) {
                    if (visited.insert(Incoming).second)
                        worklist.push_back(Incoming);
                }
            }
            else if (SelectInst *SI = dyn_cast<SelectInst>(W)) {
                if (visited.insert(SI->getTrueValue()).second)
                    worklist.push_back(SI->getTrueValue());
                if (visited.insert(SI->getFalseValue()).second)
                    worklist.push_back(SI->getFalseValue());
            }
            else {
                allocas.clear();
                return allocas;
            }
        }
    }
    return allocas;
}

State LateLowerGCFrame::LocalScan(Function &F) {
    State S(F);
    SmallVector<int, 8> PHINumbers;
    for (BasicBlock &BB : F) {
        BBState &BBS = S.BBStates[&BB];
        // Avoid tracking safepoints until we reach the first instruction the defines a value.
        for (auto it = BB.rbegin(); it != BB.rend(); ++it) {
            Instruction &I = *it;
            if (CallInst *CI = dyn_cast<CallInst>(&I)) {
                if (isa<IntrinsicInst>(CI)) {
                    // Most intrinsics are not gc uses/defs, however some have
                    // memory operands and could thus be GC uses. To be conservative,
                    // we only skip processing for those that we know we emit often
                    // and cannot possibly be GC uses.
                    IntrinsicInst *II = cast<IntrinsicInst>(CI);
                    if (isa<DbgInfoIntrinsic>(CI) ||
                        II->getIntrinsicID() == Intrinsic::lifetime_start ||
                        II->getIntrinsicID() == Intrinsic::lifetime_end) {
                        continue;
                    }
                    if (II->getIntrinsicID() == Intrinsic::masked_load ||
                        II->getIntrinsicID() == Intrinsic::masked_gather) {
                        if (auto VTy = dyn_cast<VectorType>(II->getType())) {
                            if (hasLoadedTy(VTy->getElementType())) {
                                // These are not real defs
                                continue;
                            }
                        }
                    }
                    if (II->getIntrinsicID() == Intrinsic::vector_extract || II->getIntrinsicID() == Intrinsic::vector_insert) {
                        // These are not real defs
                        continue;
                    }
                }
                auto callee = CI->getCalledFunction();
                if (callee && callee == typeof_func) {
                    MaybeNoteDef(S, BBS, CI, SmallVector<int, 1>{-2});
                }
                else if (callee && callee->getName() == "julia.gc_loaded") {
                    continue;
                }
                else {
                    if (MaybeNoteDef(S, BBS, CI))
                        BBS.FirstSafepointAfterFirstDef = BBS.FirstSafepoint;
                }
                bool HasDefBefore = false;
                // Loop over all arguments to find those with "julia.return_roots" attribute
                AttributeList Attrs = CI->getAttributes();
                for (unsigned i = 0; i < CI->arg_size(); ++i) {
                    Attribute RetRootsAttr = Attrs.getParamAttr(i, "julia.return_roots");
                    if (RetRootsAttr.isValid()) {
                        size_t return_roots = atol(RetRootsAttr.getValueAsString().data());
                        assert(return_roots);
                        HasDefBefore = true;
                        auto gc_allocas = FindAllocaBases(CI->getArgOperand(i)->stripInBoundsOffsets());
                        // We know that with the right optimizations we can forward a sret directly from an argument
                        // This hasn't been seen without adding IPO effects to julia functions but it's possible we need to handle that too
                        if (gc_allocas.size() == 0) {
                            llvm_dump(&F);
                            abort();
                        }
                        for (AllocaInst *SRet_gc : gc_allocas) {
                            Type *ElT = SRet_gc->getAllocatedType();
                            if (!(SRet_gc->isStaticAlloca() && isa<PointerType>(ElT) && ElT->getPointerAddressSpace() == AddressSpace::Tracked)) {
                                // this is a umax operation since we sometimes see the calls cloned, although we don't see these reused for different sizes
                                auto &live_roots = S.ArrayAllocas[SRet_gc];
                                if (live_roots < return_roots)
                                    live_roots = return_roots;
                            }
                        }
                    }
                }
                NoteOperandUses(S, BBS, I);
                // Calls tagged "julia.safepoint" by codegen are Julia calls
                // whose memory effects were narrowed from inferred effects.
                // They can still reach a GC safepoint, so never let those
                // effects skip rooting here.
                bool MarkedSafepoint = CI->hasFnAttr("julia.safepoint");
                if (!CI->canReturnTwice()) {
                    if (callee) {
                        if (callee == gc_preserve_begin_func) {
                            SmallVector<int, 0> args;
                            for (Use &U : CI->args()) {
                                Value *V = U;
                                if (isa<Constant>(V))
                                    continue;
                                if (isa<PointerType>(V->getType())) {
                                    if (isSpecialPtr(V->getType())) {
                                        int Num = Number(S, V);
                                        if (Num >= 0)
                                            args.push_back(Num);
                                    }
                                } else {
                                    SmallVector<int, 0> Nums = NumberAll(S, V);
                                    for (int Num : Nums) {
                                        if (Num < 0)
                                            continue;
                                        args.push_back(Num);
                                    }
                                }
                            }
                            S.GCPreserves[CI] = args;
                            continue;
                        }
                        // Known functions emitted in codegen that are not safepoints
                        if (callee == pointer_from_objref_func || callee == pointer_to_objref_func ||
                            callee == gc_preserve_begin_func ||
                            callee == gc_preserve_end_func || callee == typeof_func ||
                            callee == blackbox_func ||
                            callee == pgcstack_getter || callee->getName() == XSTR(jl_egal__unboxed) ||
                            callee->getName() == XSTR(jl_lock_value) || callee->getName() == XSTR(jl_unlock_value) ||
                            callee->getName() == XSTR(jl_lock_field) || callee->getName() == XSTR(jl_unlock_field) ||
                            isWriteBarrierFunc(callee) || callee == gc_loaded_func || callee == pop_handler_noexcept_func ||
                            callee->getName() == "memcmp") {
                            continue;
                        }
                        if (!MarkedSafepoint &&
                            (callee->getMemoryEffects().onlyReadsMemory() ||
                             callee->getMemoryEffects().onlyAccessesArgPointees())) {
                            continue;
                        }
                    }
                    if (isa<IntrinsicInst>(CI))
                        // Intrinsics are never safepoints.
                        continue;
                    auto effects = CI->getMemoryEffects();
                    if (!MarkedSafepoint &&
                        (effects.onlyAccessesArgPointees() || effects.onlyReadsMemory()))
                        // Readonly functions and functions that cannot change GC state (which is inaccessiblemem) are not safepoints
                        continue;
                }
                SmallVector<int, 0> CalleeRoots;
                for (Use &U : CI->args()) {
                    // Find all callee rooted arguments.
                    // Record them instead of simply remove them from live values here
                    // since they can be useful during refinement
                    // (e.g. to remove roots of objects that are refined to these)
                    Value *V = U;
                    if (isa<Constant>(V) || !isa<PointerType>(V->getType()) ||
                        getValueAddrSpace(V) != AddressSpace::CalleeRooted)
                        continue;
                    V = V->stripPointerCasts();
                    if (!isTrackedValue(V))
                        continue;
                    auto Num = Number(S, V);
                    if (Num < 0)
                        continue;
                    CalleeRoots.push_back(Num);
                }
                int SafepointNumber = NoteSafepoint(S, BBS, CI, CalleeRoots);
                if (CI->canReturnTwice()) {
                    S.ReturnsTwice.push_back(SafepointNumber);
                    HasDefBefore = true;
                }
                if (HasDefBefore) // With sret, the Def happens before the instruction instead of after
                    BBS.FirstSafepointAfterFirstDef = SafepointNumber;
                continue;
            }
            if (LoadInst *LI = dyn_cast<LoadInst>(&I)) {
                // If this is a load from a rooted region, we know that
                // this object will always be rooted as long as the
                // object we're loading from is, so we can refine uses
                // of this object to uses of the object we're loading
                // from.
                SmallVector<int, 1> RefinedPtr{};
                Type *Ty = LI->getType()->getScalarType();
                bool refined_globally = false;
                bool task_local = false;
                if (isLoadFromRootedRegion(LI) && isSpecialPtr(LI->getPointerOperand()->getType())) {
                    RefinedPtr.push_back(Number(S, LI->getPointerOperand()));
                }
                else if (isLoadFromConstGV(LI, task_local)) {
                    // If this is a const load from a global,
                    // we know that the object is a constant as well and doesn't need rooting.
                    // If this is a task local constant, we don't need to root it within the
                    // task but we do need to issue write barriers for when the current task dies.
                    RefinedPtr.push_back(task_local ? -1 : -2);
                    refined_globally = true;
                }
                if (!hasLoadedTy(Ty) && !isDerivedLoadFromConstMemory(LI))
                    if (MaybeNoteDef(S, BBS, LI, std::move(RefinedPtr)))
                        if (!refined_globally)
                            BBS.FirstSafepointAfterFirstDef = BBS.FirstSafepoint;
                NoteOperandUses(S, BBS, I);
            } else if (auto *LI = dyn_cast<AtomicCmpXchgInst>(&I)) {
                Type *Ty = LI->getNewValOperand()->getType()->getScalarType();
                if (!Ty->isPointerTy() || Ty->getPointerAddressSpace() != AddressSpace::Loaded) {
                    if (MaybeNoteDef(S, BBS, LI))
                        BBS.FirstSafepointAfterFirstDef = BBS.FirstSafepoint;
                }
                NoteOperandUses(S, BBS, I);
                // TODO: do we need MaybeTrackStore(S, LI);
            } else if (auto *LI = dyn_cast<AtomicRMWInst>(&I)) {
                Type *Ty = LI->getType()->getScalarType();
                if (!Ty->isPointerTy() || Ty->getPointerAddressSpace() != AddressSpace::Loaded) {
                    if (MaybeNoteDef(S, BBS, LI))
                        BBS.FirstSafepointAfterFirstDef = BBS.FirstSafepoint;
                }
                NoteOperandUses(S, BBS, I);
                // TODO: do we need MaybeTrackStore(S, LI);
            } else if (SelectInst *SI = dyn_cast<SelectInst>(&I)) {
                auto tracked = CountTrackedPointers(SI->getType());
                if (tracked.count && !tracked.derived) {
                    // record the select definition of these values
                    SmallVector<int, 2> RefinedPtr;
                    if (isa<PointerType>(SI->getType())) {
                        // TODO: Refinements for vector select
                        RefinedPtr = {
                            Number(S, SI->getTrueValue()),
                            Number(S, SI->getFalseValue())
                        };
                    }
                    MaybeNoteDef(S, BBS, SI, std::move(RefinedPtr));
                    NoteOperandUses(S, BBS, I);
                } else if (tracked.count) {
                    // We need to insert extra selects for the GC roots
                    LiftSelect(S, SI);
                }
            } else if (PHINode *Phi = dyn_cast<PHINode>(&I)) {
                auto tracked = CountTrackedPointers(Phi->getType());
                if (tracked.count && !tracked.derived) {
                    // record the phi definition of these values
                    SmallVector<int, 1> PHIRefinements;
                    if (isa<PointerType>(Phi->getType()))
                        // TODO: Vector refinements
                        PHIRefinements = GetPHIRefinements(Phi, S);
                    MaybeNoteDef(S, BBS, Phi, std::move(PHIRefinements));
                    if (isa<PointerType>(Phi->getType())) {
                        PHINumbers.push_back(Number(S, Phi));
                    } else {
                        SmallVector<int, 0> Nums = NumberAll(S, Phi);
                        for (int Num : Nums)
                            PHINumbers.push_back(Num);
                    }
                    unsigned nIncoming = Phi->getNumIncomingValues();
                    for (unsigned i = 0; i < nIncoming; ++i) {
                        BBState &IncomingBBS = S.BBStates[Phi->getIncomingBlock(i)];
                        NoteUse(S, IncomingBBS, Phi->getIncomingValue(i), IncomingBBS.PhiOuts, F);
                    }
                } else if (tracked.count) {
                    // We need to insert extra phis for the GC roots
                    LiftPhi(S, Phi);
                }
            } else if (StoreInst *SI = dyn_cast<StoreInst>(&I)) {
                NoteOperandUses(S, BBS, I);
                if (MaybeTrackStore(S, SI))
                    BBS.FirstSafepointAfterFirstDef = BBS.FirstSafepoint;
            } else if (isa<ReturnInst>(&I) || isa<ICmpInst>(&I)) {
                NoteOperandUses(S, BBS, I);
            } else if (auto *ASCI = dyn_cast<AddrSpaceCastInst>(&I)) {
                if (isTrackedValue(ASCI)) {
                    SmallVector<int, 1> RefinedPtr{};
                    bool task_local = false;
                    auto origin = ASCI->getPointerOperand()->stripPointerCasts();
                    // This may be a choice between several constants: a `Bool` is boxed as one, and
                    // LLVM moves casts behind a select or phi. An argument counts as task local,
                    // but an untracked one may be any object, so trust that only for loads.
                    if (isLoadFromConstGV(origin, task_local) &&
                            (!task_local || isa<LoadInst>(origin))) {
                        RefinedPtr.push_back(task_local ? -1 : -2);
                    }
                    MaybeNoteDef(S, BBS, ASCI, std::move(RefinedPtr));
                }
            } else if (auto *EEI = dyn_cast<ExtractElementInst>(&I)) {
                if (isTrackedValue(EEI) && !isa<ConstantInt>(EEI->getIndexOperand())) {
                    SmallVector<int, 0> Nums = NumberAll(S, EEI->getVectorOperand());
                    SmallVector<int, 1> RefinedPtr(Nums.begin(), Nums.end());
                    if (MaybeNoteDef(S, BBS, EEI, std::move(RefinedPtr)))
                        BBS.FirstSafepointAfterFirstDef = BBS.FirstSafepoint;
                    NoteOperandUses(S, BBS, I);
                }
            } else if (auto *AI = dyn_cast<AllocaInst>(&I)) {
                Type *ElT = AI->getAllocatedType();
                if (AI->isStaticAlloca() && isa<PointerType>(ElT) && ElT->getPointerAddressSpace() == AddressSpace::Tracked) {
                    S.ArrayAllocas[AI] = cast<ConstantInt>(AI->getArraySize())->getZExtValue();
                }
            }
        }
        // Pre-seed the dataflow variables;
        BBS.LiveIn = BBS.UpExposedUses;
    }
    FixUpRefinements(PHINumbers, S);
    return S;
}



//static unsigned TrackWithShadow(Value *Src, Type *STy, bool isptr, Value *Dst, IRBuilder<> &irbuilder) {
//    auto Ptrs = ExtractTrackedValues(Src, STy, isptr, irbuilder);
//    for (unsigned i = 0; i < Ptrs.size(); ++i) {
//        Value *Elem = Ptrs[i];
//        Value *Slot = irbuilder.CreateConstInBoundsGEP1_32(irbuilder.getInt8Ty(), Dst, i * sizeof(void*));
//        StoreInst *shadowStore = irbuilder.CreateAlignedStore(Elem, Slot, Align(sizeof(void*)));
//        shadowStore->setOrdering(AtomicOrdering::NotAtomic);
//        // TODO: shadowStore->setMetadata(LLVMContext::MD_tbaa, tbaa_gcframe);
//    }
//    return Ptrs.size();
//}

bool LateLowerGCFrame::MaybeTrackStore(State &S, StoreInst *I) {
    Value *PtrBase = I->getPointerOperand()->stripInBoundsOffsets();
    auto tracked = CountTrackedPointers(I->getValueOperand()->getType());
    if (!tracked.count)
        return false; // nothing to track is being stored
    // Find all alloca bases, looking through selects and phis.
    // LLVM's SROA/InstCombine can merge conditional alloca stores into a
    // select/phi over alloca pointers (see #60985).
    auto Allocas = FindAllocaBases(PtrBase);
    if (Allocas.empty())
        return false; // assume it is rooted--TODO: should we be more conservative?
    bool needsTrackedStore = false;
    bool Tracked = false;
    for (AllocaInst *AI : Allocas) {
        Type *STy = AI->getAllocatedType();
        if (!AI->isStaticAlloca() || (isa<PointerType>(STy) && STy->getPointerAddressSpace() == AddressSpace::Tracked) || S.ArrayAllocas.count(AI))
            continue; // already numbered this
        auto allocaTracked = CountTrackedPointers(STy);
        if (allocaTracked.count) {
            assert(!allocaTracked.derived);
            if (allocaTracked.all) {
                // track the Alloca directly
                S.ArrayAllocas[AI] = allocaTracked.count * cast<ConstantInt>(AI->getArraySize())->getZExtValue();
                Tracked = true;
                continue;
            }
        }
        needsTrackedStore = true;
    }
    if (needsTrackedStore) {
        // track the Store with a Shadow
        //auto &Shadow = S.ShadowAllocas[AI];
        //if (!Shadow)
        //    Shadow = new AllocaInst(ArrayType::get(T_prjlvalue, tracked.count), 0, "", MI);
        //AI = Shadow;
        //Value *Src = I->getValueOperand();
        //unsigned count = TrackWithShadow(Src, Src->getType(), false, AI, MI, TODO which slots are we actually clobbering?);
        //assert(count == tracked.count); (void)count;
        S.TrackedStores.push_back(std::make_pair(I, tracked.count));
        Tracked = true;
    }
    return Tracked;
}

/*
 * DataFlow equations:
 * LiveIn[BB] = UpExposedUses[BB] ∪ (LiveOut[BB] - Defs[BB])
 * LiveOut[BB] =  PhiUses[BB] ∪ ∪_{Succ} LiveIn[Succ]
 *
 * We'll perform textbook iterative dataflow to compute this. There are better
 * algorithms. If this starts becoming a problem, we should use one of them.
 */
void LateLowerGCFrame::ComputeLiveness(State &S) {
    bool Converged = false;
    /* Liveness is a reverse problem, so post-order is a good way to perform this iteration. */
    LargeSparseBitVector NewLive;
    while (!Converged) {
        bool AnyChanged = false;
        for (BasicBlock *BB : post_order(S.F)) {
            // This could all be done more efficiently, by only updating what
            // changed - Let's get it working first though.
            BBState &BBS = S.BBStates[BB];
            NewLive = BBS.PhiOuts;
            for (BasicBlock *Succ : successors(BB)) {
                NewLive |= S.BBStates[Succ].LiveIn;
            }
            if (NewLive != BBS.LiveOut) {
                AnyChanged = true;
                BBS.LiveOut = NewLive;
            }
            NewLive.intersectWithComplement(BBS.Defs);
            NewLive |= BBS.UpExposedUses;
            if (NewLive != BBS.LiveIn) {
                AnyChanged = true;
                std::swap(BBS.LiveIn, NewLive);
            }
        }
        Converged = !AnyChanged;
    }
    ComputeLiveSets(S);
}

// For debugging
JL_USED_FUNC static void dumpSafepointsForBBName(Function &F, State &S, const char *BBName) {
    for (Instruction *&it : S.SafepointNumbering) {
        if (it->getParent()->getName() == BBName) {
            int idx = &it - S.SafepointNumbering.begin();
            dbgs() << "Live at " << idx << "\n";
            LargeSparseBitVector &LS = S.LiveSets[idx];
            for (auto Idx : LS) {
                dbgs() << "\t";
                S.ReversePtrNumbering[Idx]->printAsOperand(dbgs());
                dbgs() << "\n";
            }
        }
    }
}

static bool IsIndirectlyRooted(const State &S, LargeSparseBitVector &Visited, LargeSparseBitVector &IndirectlyRootedLS, const LargeSparseBitVector &LS, int RefPtr) {
    if (HasBitSet(IndirectlyRootedLS, RefPtr))
        return true;
    if (HasBitSet(Visited, RefPtr))
        return false;
    const auto it = S.Refinements.find(RefPtr);
    if (it == S.Refinements.end()) {
        Visited.set(RefPtr);
        return false;
    }
    const auto &RefinedPtr = it->second;
    assert(!RefinedPtr.empty());
    bool rooted = true;
    for (auto NRefPtr: RefinedPtr) {
        if (NRefPtr < 0 || IsIndirectlyRooted(S, Visited, IndirectlyRootedLS, LS, NRefPtr)) {
            continue;
        }
        // Not indirectly rooted, but in LS - can be used to establish a root
        if (HasBitSet(LS, NRefPtr))
            continue;
        rooted = false;
        break;
    }
    if (rooted)
        IndirectlyRootedLS.set(RefPtr);
    Visited.set(RefPtr);
    return rooted;
}

void LateLowerGCFrame::RefineLiveSet(LargeSparseBitVector &LS, State &S, ArrayRef<int> CalleeRoots)
{
    // It is possible that a value is not directly rooted by the refinements in the live set, but rather
    // indirectly by following the edges of the refinement graph to all the values that root it.
    // For example, suppose we have:
    // LS: 1 4 5
    // Refinements: 1 -> {2,3}
    //              2 -> 4
    //              3 -> 5
    // Even though {2,3} is not in the LiveSet, we can still refine, because we can follow the edges to
    // the roots {4, 5} which are in the live set. The two bit vectors here cache the lookup for efficiency.
    LargeSparseBitVector Visited;
    LargeSparseBitVector IndirectlyRootedLS;
    for (auto Num: CalleeRoots) {
        // For callee rooted values, they are all kept alive at the safepoint.
        // Make sure they are marked (even though they probably are already)
        // so that other values can be refined to them.
        IndirectlyRootedLS.set(Num);
        // Now unmark all values that are rooted by the callee after
        // refining other values to them.
        LS.reset(Num);
    }

    // Now remove all values from the LiveSet that's kept alive by other objects
    // This loop only mutate `LS` which isn't read from in the loop body so
    // a single pass is enough.
    auto it = LS.begin();
    while (it != LS.end()) {
        int Idx = *it;
        bool rooted = IsIndirectlyRooted(S, Visited, IndirectlyRootedLS, LS, Idx);
        ++it;
        if (rooted) {
            LS.reset(Idx);
        }
    }
}

// Add the values of each `gc_preserve_begin` to the live sets of the safepoints in its region, i.e.
// of those that it dominates and that can be reached from it without passing one of its
// `gc_preserve_end`s.
//
// Some paths may leave the region through an `end` and others without one (e.g. by a `break` out of
// `GC.@preserve`). The region goes on where they join, but the values may have been freed on a path
// with an `end`, and must not be put back into the GC frame. As for ordinary uses, a value has to be
// live wherever a safepoint that needs it can still be reached, so also after such an `end`.
void LateLowerGCFrame::AddPreservedValues(State &S) {
    for (const auto &it : S.GCPreserves) {
        Instruction *Begin = it.first;
        const auto &Values = it.second;
        if (Values.empty())
            continue;
        BasicBlock *BeginBB = Begin->getParent();
        // The first `end` in each block
        SmallDenseMap<BasicBlock *, Instruction *, 4> Ends;
        for (User *U : Begin->users()) {
            auto *I = cast<Instruction>(U);
            Instruction *&End = Ends[I->getParent()];
            if (!End || I->comesBefore(End))
                End = I;
        }
        // Add the values at the safepoints of a block after `From` and before `To`, if not null.
        // Return whether there are any.
        auto AddValues = [&](BasicBlock *BB, Instruction *From, Instruction *To) {
            const BBState &BBS = S.BBStates[BB];
            if (!BBS.HasSafepoint)
                return false;
            // The safepoints are numbered from the end of the block to its start
            const auto *First = S.SafepointNumbering.begin() + BBS.LastSafepoint;
            const auto *Last = S.SafepointNumbering.begin() + BBS.FirstSafepoint + 1;
            if (To)
                First = std::partition_point(First, Last, [To](Instruction *Safepoint) {
                    return To->comesBefore(Safepoint);
                });
            const auto *Safepoint = First;
            for (; Safepoint != Last && (!From || From->comesBefore(*Safepoint)); ++Safepoint) {
                for (int Num : Values)
                    S.LiveSets[Safepoint - S.SafepointNumbering.begin()].set(Num);
            }
            return Safepoint != First;
        };
        // The blocks that are entered in the region. Only look at those that the `begin`
        // dominates: the values may not exist in others.
        SmallSetVector<BasicBlock *, 8> Region;
        auto VisitRegion = [&](BasicBlock *BB, Instruction *From) {
            Instruction *End = Ends.lookup(BB);
            if (!End) {
                if (!S.DT)
                    S.DT = &GetDT();
                for (BasicBlock *Succ : successors(BB)) {
                    if (S.DT->properlyDominates(BeginBB, Succ))
                        Region.insert(Succ);
                }
            }
            return AddValues(BB, From, End);
        };
        // The blocks that a value has to be live at the start of, for a safepoint in the region
        SmallSetVector<BasicBlock *, 8> LiveIn;
        VisitRegion(BeginBB, Begin);
        for (size_t i = 0; i < Region.size(); i++) {
            if (VisitRegion(Region[i], nullptr))
                LiveIn.insert(Region[i]);
        }
        for (size_t i = 0; i < LiveIn.size(); i++) {
            for (BasicBlock *Pred : predecessors(LiveIn[i])) {
                Instruction *From = Pred == BeginBB ? Begin : nullptr;
                AddValues(Pred, From, nullptr);
                if (!From)
                    LiveIn.insert(Pred);
            }
        }
    }
}

void LateLowerGCFrame::ComputeLiveSets(State &S) {
    // Iterate over all safe points. Add to live sets all those variables that
    // are now live across their parent block.
    for (Instruction *&Safepoint : S.SafepointNumbering) {
        int idx = &Safepoint - S.SafepointNumbering.begin();
        BasicBlock *BB = Safepoint->getParent();
        BBState &BBS = S.BBStates[BB];
        LargeSparseBitVector LiveAcross = BBS.LiveIn;
        LiveAcross &= BBS.LiveOut;
        LargeSparseBitVector &LS = S.LiveSets[idx];
        LS |= LiveAcross;
        for (int Live : S.LiveIfLiveOut[idx]) {
            if (HasBitSet(BBS.LiveOut, Live))
                LS.set(Live);
        }
        RefineLiveSet(LS, S, S.CalleeRoots[idx]);
    }
    AddPreservedValues(S);
    // Compute the interference graph
    S.Neighbors.resize(S.MaxPtrNumber+1);
    for (Instruction *&Safepoint : S.SafepointNumbering) {
        int idx = &Safepoint - S.SafepointNumbering.begin();
        const LargeSparseBitVector &LS = S.LiveSets[idx];
        for (int idx : LS) {
            S.Neighbors[idx] |= LS;
        }
    }
}

/* For chordal interference graphs, this class gives the vertices in a (reverse
 * - depending on definition) perfect elimination ordering, in such a way that
 * greedy coloring gives an optimal coloring. Since our roots are in SSA form,
 * the interference should be chordal.
 */
namespace {
struct PEOIterator {
    struct Element {
        unsigned weight;
        unsigned pos;
    };
    SmallVector<Element, 0> Elements;
    SmallVector<SmallVector<int, 0>> Levels;
    const SmallVector<LargeSparseBitVector, 0> &Neighbors;
    PEOIterator(const SmallVector<LargeSparseBitVector, 0> &Neighbors) : Neighbors(Neighbors) {
        // Initialize State
        SmallVector<int, 0> FirstLevel;
        for (unsigned i = 0; i < Neighbors.size(); ++i) {
            FirstLevel.push_back(i);
            Element E{0, i};
            Elements.push_back(E);
        }
        Levels.push_back(FirstLevel);
    }
    int next() {
        // Find the element in the highest bucket
        int NextElement = -1;
        while (NextElement == -1 && !Levels.empty()) {
            SmallVector<int, 0> &LastLevel = Levels.back();
            while (NextElement == -1 && !LastLevel.empty()) {
                NextElement = LastLevel.back();
                LastLevel.pop_back();
            }
            if (LastLevel.empty())
                Levels.pop_back();
        }
        if (NextElement == -1)
            return NextElement;
        // Make sure not to try to reuse this later.
        Elements[NextElement].weight = (unsigned)-1;
        // Raise neighbors
        for (int Neighbor : Neighbors[NextElement]) {
            if (Neighbor == NextElement)
                continue;
            Element &NElement = Elements[Neighbor];
            // Already processed. Don't re-enqueue
            if (NElement.weight == (unsigned)-1)
                continue;
            // Kill old queue position
            Levels[NElement.weight][NElement.pos] = -1;
            // Raise the neighbor to the next level.
            NElement.weight += 1;
            if (NElement.weight >= Levels.size())
                Levels.push_back(SmallVector<int, 0>{});
            Levels[NElement.weight].push_back(Neighbor);
            NElement.pos = Levels[NElement.weight].size()-1;
        }
        // As an enhancement, we might want to periodically compactify the whole
        // data structure. This could be done here.
        return NextElement;
    }
};
}  // anonymous namespace

JL_USED_FUNC static void dumpColorAssignments(const State &S, const ArrayRef<int> &Colors)
{
    for (unsigned i = 0; i < Colors.size(); ++i) {
        if (Colors[i] == -1)
            continue;
        dbgs() << "\tValue ";
        S.ReversePtrNumbering.at(i)->printAsOperand(dbgs());
        dbgs() << " assigned color " << Colors[i] << "\n";
    }
}

std::pair<SmallVector<int, 0>, int> LateLowerGCFrame::ColorRoots(const State &S) {
    SmallVector<int, 0> Colors;
    Colors.resize(S.MaxPtrNumber + 1, -1);
    PEOIterator Ordering(S.Neighbors);
    int PreAssignedColors = 0;
    /* First assign permanent slots to things that need them due
       to returns_twice */
    for (int Num : S.ReturnsTwice) {
        const LargeSparseBitVector &LS = S.LiveSets[Num];
        for (int Idx : LS) {
            if (Colors[Idx] == -1)
                Colors[Idx] = PreAssignedColors++;
        }
    }
    /* Greedy coloring */
    int MaxAssignedColor = -1;
    int ActiveElement = 1;
    BitVector UsedColors;
    while ((ActiveElement = Ordering.next()) != -1) {
        if (Colors[ActiveElement] != -1)
            continue;
        UsedColors.resize(MaxAssignedColor + 2, false);
        UsedColors.reset();
        if (S.Neighbors[ActiveElement].empty()) {
            // No need to color a value not live at any safe point
            continue;
        }
        for (int Neighbor : S.Neighbors[ActiveElement]) {
            int NeighborColor = Colors[Neighbor];
            if (NeighborColor == -1)
                continue;
            if (NeighborColor < PreAssignedColors)
                continue;
            UsedColors[NeighborColor - PreAssignedColors] = 1;
        }
        int NewColor = UsedColors.flip().find_first();
        if (NewColor > MaxAssignedColor)
            MaxAssignedColor = NewColor;
        NewColor += PreAssignedColors;
        Colors[ActiveElement] = NewColor;
    }
    return {Colors, PreAssignedColors};
}

#ifndef GC_BARRIER_SNAPSHOT
static SmallVector<int, 1> *FindRefinements(Value *V, State *S)
{
    if (!S)
        return nullptr;
    auto it = S->AllPtrNumbering.find(V);
    if (it == S->AllPtrNumbering.end())
        return nullptr;
    auto rit = S->Refinements.find(it->second);
    return rit != S->Refinements.end() && !rit->second.empty() ? &rit->second : nullptr;
}

static bool IsPermRooted(Value *V, State *S)
{
    if (isa<Constant>(V))
        return true;
    if (auto *RefinePtr = FindRefinements(V, S))
        return RefinePtr->size() == 1 && (*RefinePtr)[0] == -2;
    return false;
}
#endif

static inline void UpdatePtrNumbering(Value *From, Value *To, State *S)
{
    if (!S)
        return;
    auto it = S->AllPtrNumbering.find(From);
    if (it == S->AllPtrNumbering.end())
        return;
    auto Num = it->second;
    S->AllPtrNumbering.erase(it);
    if (To) {
        S->AllPtrNumbering[To] = Num;
    }
}

static MDNode *createMutableTBAAAccessTag(MDNode *Tag) {
    return MDBuilder(Tag->getContext()).createMutableTBAAAccessTag(Tag);
}

// A fresh object cannot become old before a safepoint (cf. `jl_gc_wb_fresh`). Remove the write
// barriers whose parent allocation has run since the last safepoint on every path to them.
//
// Allocations are safepoints themselves, so at most one allocation is known fresh at any point. A forward
// must-analysis tracks it per block: safepoints clear it, an allocation replaces it, and joins keep
// it only when all reachable predecessors agree.
void LateLowerGCFrame::ElideFreshWriteBarriers(Function &F, State &S)
{
    SmallPtrSet<Instruction *, 16> Safepoints(S.SafepointNumbering.begin(), S.SafepointNumbering.end());
    auto ParentAlloc = [&](Instruction &I) -> CallInst * {
        auto *CI = dyn_cast<CallInst>(&I);
        if (!CI || !isWriteBarrierFunc(CI->getCalledOperand()))
            return nullptr;
        auto *Parent = dyn_cast<CallInst>(CI->getArgOperand(0)->stripPointerCasts());
        if (!Parent || !Safepoints.contains(Parent))
            return nullptr;
        auto *Callee = Parent->getCalledOperand();
        if (Callee != alloc_obj_func && Callee != alloc_memory_func)
            return nullptr;
        return Parent;
    };
    SmallPtrSet<Instruction *, 8> Allocs;
    SmallSetVector<BasicBlock *, 8> BarrierBBs;
    for (BasicBlock &BB : F) {
        for (Instruction &I : BB) {
            if (auto *Alloc = ParentAlloc(I)) {
                Allocs.insert(Alloc);
                BarrierBBs.insert(&BB);
            }
        }
    }
    if (Allocs.empty())
        return;

    auto IsSafepoint = [&](Instruction &I) {
        // CleanupIR adds safepoints around GC transitions, even if the call itself isn't one.
        // LocalScan doesn't classify invokes, which Julia doesn't emit.
        auto *CB = dyn_cast<CallBase>(&I);
        return Safepoints.contains(&I) ||
               (CB && (!isa<CallInst>(CB) || CB->getOperandBundle("gc-transition")));
    };
    // Each reachable block's transfer function. Allocations and safepoints both overwrite the state,
    // so a block either sets a constant (its last allocation or safepoint, as an instruction or
    // nullptr) or passes its entry state through (unset).
    ReversePostOrderTraversal<Function *> RPOT(&F);
    DenseMap<BasicBlock *, std::optional<Instruction *>> LastDef;
    for (BasicBlock *BB : RPOT) {
        std::optional<Instruction *> &BBLastDef = LastDef[BB];
        for (Instruction &I : *BB) {
            if (Allocs.contains(&I))
                BBLastDef = &I;
            else if (IsSafepoint(I))
                BBLastDef = nullptr;
        }
    }

    // The fresh allocation on entry to each reachable block, iterated to the greatest fixpoint. Unset
    // is the top of the lattice and the identity for the meet. In reverse post-order only a back edge
    // can come from a block not visited yet, so the first pass ignores those edges and later passes
    // include them in the meet once their states are known. Values only descend (unset, allocation,
    // nullptr), so each block changes at most twice and no worklist is needed.
    DenseMap<BasicBlock *, std::optional<Instruction *>> In;
    In[&F.getEntryBlock()] = nullptr;
    bool Changed = true;
    while (Changed) {
        Changed = false;
        for (BasicBlock *BB : RPOT) {
            if (BB == &F.getEntryBlock())
                continue;
            std::optional<Instruction *> NewIn;
            for (BasicBlock *Pred : predecessors(BB)) {
                // An unreachable predecessor has neither entry, so it is skipped like an unvisited one.
                std::optional<Instruction *> PredOut = LastDef.lookup(Pred);
                if (!PredOut)
                    PredOut = In.lookup(Pred);
                if (!PredOut)
                    continue;
                if (!NewIn)
                    NewIn = PredOut;
                else if (*NewIn != *PredOut)
                    NewIn = nullptr;
            }
            if (NewIn != In.lookup(BB)) {
                In[BB] = NewIn;
                Changed = true;
            }
        }
    }

    for (BasicBlock *BB : BarrierBBs) {
        auto It = In.find(BB);
        if (It == In.end() || !It->second) // unreachable
            continue;
        Instruction *Fresh = *It->second;
        for (Instruction &I : make_early_inc_range(*BB)) {
            if (Fresh && ParentAlloc(I) == Fresh)
                I.eraseFromParent();
            else if (Allocs.contains(&I))
                Fresh = &I;
            else if (IsSafepoint(I))
                Fresh = nullptr;
        }
    }
}

void LateLowerGCFrame::CleanupWriteBarriers(Function &F, State *S, const SmallVector<CallInst*, 0> &WriteBarriers, bool *CFGModified) {
    for (auto CI : WriteBarriers) {
        auto parent = CI->getArgOperand(0);
        // Insertion-barrier optimization: elide the barrier when every child is the
        // parent or perm-rooted. Invalid for plans that must observe the parent's old
        // fields regardless of the child (GC_BARRIER_SNAPSHOT).
#ifndef GC_BARRIER_SNAPSHOT
        if (llvm::all_of(writeBarrierChildren(CI), [parent, S](Value *child) {
                return parent == child || IsPermRooted(child, S);
            })) {
            CI->eraseFromParent();
            continue;
        }
#else
        (void)parent;
#endif
    }
}

// Emit an allocation of `size` bytes with type tag `tag`, to replace the allocation `CI`
CallInst *LateLowerGCFrame::EmitGCAllocBytes(IRBuilder<> &builder, CallInst *CI, Value *size, Value *tag)
{
    auto T_size = CI->getModule()->getDataLayout().getIntPtrType(CI->getContext());
    // Strip casts that hide from LLVM that the tag is 16-byte aligned, i.e. that its GC
    // bits are clear.
    tag = tag->stripPointerCastsAndAliases();
    if (auto C = dyn_cast<ConstantExpr>(tag)) {
        if (C->getOpcode() == Instruction::IntToPtr) {
            tag = C->getOperand(0);
        }
    }
    else if (auto LI = dyn_cast<LoadInst>(tag)) {
        // Restore the alignment of a type loaded from a constant global, which LLVM may have
        // dropped. Other loads may not produce a type on paths that don't reach here.
        bool task_local = false;
        if (isLoadFromConstGV(LI, task_local) && getLoadValueAlign(LI) < 16) {
            Type *T_int64 = Type::getInt64Ty(LI->getContext());
            auto op = ConstantAsMetadata::get(ConstantInt::get(T_int64, 16));
            LI->setMetadata(LLVMContext::MD_align, MDNode::get(LI->getContext(), { op }));
        }
    }
    auto tag_type = tag->getType();
    if (tag_type->isPointerTy()) {
        auto &DL = CI->getModule()->getDataLayout();
        auto align = tag->getPointerAlignment(DL).value();
        if (align < 16) {
            builder.CreateAlignmentAssumption(DL, tag, 16);
        }
    }

    // Unlike `julia.gc_alloc_obj`, `julia.gc_alloc_bytes` lets FinalLowerGC pick the pool for
    // a constant size.
    auto allocBytesIntrinsic = getOrDeclare(jl_intrinsics::GCAllocBytes);
    auto ptls = get_current_ptls_from_task(builder, CI->getArgOperand(0), tbaa_gcframe);
    auto newI = builder.CreateCall(
        allocBytesIntrinsic,
        {
            ptls,
            builder.CreateIntCast(
                size,
                allocBytesIntrinsic->getFunctionType()->getParamType(1),
                false),
            builder.CreatePtrToInt(tag, T_size),
        });
    newI->setAttributes(allocBytesIntrinsic->getAttributes());
    newI->addDereferenceableRetAttr(CI->getRetDereferenceableBytes());
    // Preserve CancellationLowering's reset-region annotation:
    // FinalLowerGC uses it to select the reset-safe allocation
    // entry points.
    if (auto *MD = CI->getMetadata("julia.reset_region"))
        newI->setMetadata("julia.reset_region", MD);
    newI->takeName(CI);
    // The allocator that FinalLowerGC lowers this to sets the tag. A store emitted here
    // would write before the pointer that the call returns, outside of what LLVM takes
    // to be the allocated object, so LLVM may delete it when the object is not captured.
    return newI;
}

// Expand `julia.gc_alloc_memory`, initializing the header and, if requested, zeroing the data
// right after the allocation, so that the GC never sees it partially initialized.
Value *LateLowerGCFrame::LowerGCAllocMemory(CallInst *CI)
{
    assert(CI->arg_size() == 5);
    IRBuilder<> builder(CI);
    builder.SetCurrentDebugLocation(CI->getDebugLoc());
    auto &ctx = CI->getContext();
    auto T_size = CI->getModule()->getDataLayout().getIntPtrType(ctx);
    Type *T_int8 = Type::getInt8Ty(ctx);
    Value *nbytes = CI->getArgOperand(1);
    Value *tag = CI->getArgOperand(2);
    Value *length = CI->getArgOperand(3);
    Value *zeroinit = CI->getArgOperand(4);
    CallInst *newI;
    Value *derived;
    Value *data;
    if (auto size = getInlineMemorySize(CI)) {
        newI = EmitGCAllocBytes(builder, CI, ConstantInt::get(T_size, *size), tag);
        newI->addDereferenceableRetAttr(*size);
        derived = builder.CreateAddrSpaceCast(newI, PointerType::get(ctx, AddressSpace::Derived));
        Value *objref = builder.CreateAddrSpaceCast(derived, PointerType::get(ctx, 0));
        data = builder.CreateConstInBoundsGEP1_64(T_int8, objref, JL_GENERICMEMORY_INLINE_DATA_OFFSET);
        Value *ptr_field = builder.CreateConstInBoundsGEP1_64(T_int8, derived, offsetof(jl_genericmemory_t, ptr));
        builder.CreateAlignedStore(data, ptr_field, Align(sizeof(void*)));
    }
    else {
        // the runtime initializes the data pointer, and the owner if the data is malloc'd
        auto allocFunc = getOrDeclare(jl_well_known::GCAllocGenericMemory);
        auto ptls = get_current_ptls_from_task(builder, CI->getArgOperand(0), tbaa_gcframe);
        Value *untracked_tag = builder.CreateAddrSpaceCast(tag, PointerType::get(ctx, 0));
        newI = builder.CreateCall(allocFunc, {ptls, nbytes, untracked_tag});
        newI->setAttributes(allocFunc->getAttributes());
        newI->addRetAttr(Attribute::getWithAlignment(ctx, Align(JL_HEAP_ALIGNMENT)));
        newI->addDereferenceableRetAttr(sizeof(jl_genericmemory_t));
        newI->takeName(CI);
        derived = builder.CreateAddrSpaceCast(newI, PointerType::get(ctx, AddressSpace::Derived));
        Value *ptr_field = builder.CreateConstInBoundsGEP1_64(T_int8, derived, offsetof(jl_genericmemory_t, ptr));
        data = builder.CreateAlignedLoad(PointerType::get(ctx, 0), ptr_field, Align(sizeof(void*)));
    }
    // LLVM may merge allocations of different types, which makes the zeroing flag a variable.
    auto czeroinit = dyn_cast<ConstantInt>(zeroinit);
    if (!(czeroinit && czeroinit->isZero()) && !(isa<ConstantInt>(nbytes) && cast<ConstantInt>(nbytes)->isZero())) {
        Value *zerobytes = czeroinit ? nbytes : builder.CreateSelect(zeroinit, nbytes, ConstantInt::get(T_size, 0));
        builder.CreateMemSet(data, ConstantInt::get(T_int8, 0), zerobytes, Align(sizeof(void*)));
    }
    Value *length_field = builder.CreateConstInBoundsGEP1_64(T_int8, derived, offsetof(jl_genericmemory_t, length));
    builder.CreateAlignedStore(length, length_field, Align(sizeof(void*)));
    return newI;
}

bool LateLowerGCFrame::CleanupIR(Function &F, State *S, bool *CFGModified) {
    auto T_int32 = Type::getInt32Ty(F.getContext());
    auto T_size = F.getParent()->getDataLayout().getIntPtrType(F.getContext());
    bool ChangesMade = false;
    // We create one alloca for all the jlcall frames that haven't been processed
    // yet. LLVM would merge them anyway later, so might as well save it a bit
    // of work
    size_t maxframeargs = 0;
    Instruction *StartOff = &*(F.getEntryBlock().begin());
    PointerType *T_pprjlvalue = nullptr;
    AllocaInst *Frame = nullptr;
    unsigned allocaAddressSpace = F.getParent()->getDataLayout().getAllocaAddrSpace();
    if (T_prjlvalue) {
        T_pprjlvalue = PointerType::getUnqual(T_prjlvalue->getContext());
        Frame = new AllocaInst(T_prjlvalue, allocaAddressSpace,ConstantInt::get(T_int32, maxframeargs), "jlcallframe",
            StartOff->getIterator()
        );
    }
    SmallVector<CallInst*, 0> write_barriers;
    for (BasicBlock &BB : F) {
        for (auto it = BB.begin(); it != BB.end();) {
            Instruction *I = &*it;
            // strip all constant alias information, as it might depend on the gc having
            // preserved a gc root, which stops being true after this pass (#32215)
            // similar to RewriteStatepointsForGC::stripNonValidData, but less aggressive
            if (auto *LI = dyn_cast<LoadInst>(I)){
                if (isSpecialPtr(LI->getPointerOperand()->getType()) && LI->getMetadata(LLVMContext::MD_invariant_load))
                    LI->setMetadata(LLVMContext::MD_invariant_load, NULL);
            }
            if (MDNode *TBAA = I->getMetadata(LLVMContext::MD_tbaa)) {
                if (TBAA->getNumOperands() == 4 && isTBAA(TBAA, {"jtbaa_const", "jtbaa_memory"})) {
                    MDNode *MutableTBAA = createMutableTBAAAccessTag(TBAA);
                    if (MutableTBAA != TBAA)
                        I->setMetadata(LLVMContext::MD_tbaa, MutableTBAA);
                }
            }
            // FCA chains created by SROA start with an undef value
            // if the type contains an tracked pointer that can lead to a partial
            // initialisation and LateLower might have inserted an extractvalue
            // of an undef field. Fix this by changing it to start with an zero-init
            if (auto *IV = dyn_cast<InsertValueInst>(*&it)) {
                Value *SourceAggregate = IV->getAggregateOperand();
                if (isa<UndefValue>(SourceAggregate)) {
                    IV->setOperand(IV->getAggregateOperandIndex(), ConstantAggregateZero::get(IV->getType()));
                    ChangesMade = true;
                }
            }

            auto *CI = dyn_cast<CallInst>(&*it);
            if (!CI) {
                ++it;
                continue;
            }
            Value *callee = CI->getCalledOperand();

            if (isWriteBarrierFunc(callee)) {
                assert(CI->arg_size() >= 1);
                write_barriers.push_back(CI);
                ChangesMade = true;
                ++it;
                continue;
            }

            if (callee && (callee == gcroot_flush_func || callee == gc_preserve_begin_func
                        || callee == gc_preserve_end_func)) {
                /* No replacement */
            } else if (pointer_from_objref_func != nullptr && callee == pointer_from_objref_func) {
                auto *obj = CI->getOperand(0);
                auto *ASCI = new AddrSpaceCastInst(obj, CI->getType(), "", CI->getIterator());
                ASCI->takeName(CI);
                CI->replaceAllUsesWith(ASCI);
                UpdatePtrNumbering(CI, ASCI, S);
            } else if (pointer_to_objref_func != nullptr && callee == pointer_to_objref_func) {
                // The roots are placed, so the definition no longer has to be kept in place
                auto *ptr = CI->getOperand(0);
                auto *ASCI = new AddrSpaceCastInst(ptr, CI->getType(), "", CI->getIterator());
                ASCI->takeName(CI);
                CI->replaceAllUsesWith(ASCI);
                UpdatePtrNumbering(CI, ASCI, S);
            } else if (gc_loaded_func != nullptr && callee == gc_loaded_func) {
                auto *obj = CI->getOperand(1);
                auto *ASCI = new AddrSpaceCastInst(obj, CI->getType(), "", CI->getIterator());
                ASCI->takeName(CI);
                CI->replaceAllUsesWith(ASCI);
                UpdatePtrNumbering(CI, ASCI, S);
            } else if (blackbox_func != nullptr && callee == blackbox_func) {
                // Lower julia.blackbox(ptr) to an "=r,0" inline asm on the raw
                // untracked pointer. At this point GC frame lowering has already
                // run, so there are no GC-tracked address spaces left and the
                // register-tied asm is legal.
                assert(CI->arg_size() == 1);
                auto *input = CI->getOperand(0);
                // Strip any remaining tracked/derived address space cast to get
                // a plain pointer that the asm can accept.
                auto *rawTy = llvm::PointerType::getUnqual(CI->getContext());
                IRBuilder<> builder(CI);
                builder.SetCurrentDebugLocation(CI->getDebugLoc());
                Value *raw = builder.CreateAddrSpaceCast(input, rawTy);
                FunctionType *AsmFTy = FunctionType::get(rawTy, {rawTy}, false);
                InlineAsm *IA = InlineAsm::get(AsmFTy, "", "=r,0", /*hasSideEffects=*/false);
                Value *result = builder.CreateCall(AsmFTy, IA, {raw});
                // Cast back to the original output type
                Value *out = builder.CreateAddrSpaceCast(result, CI->getType());
                out->takeName(CI);
                CI->replaceAllUsesWith(out);
                UpdatePtrNumbering(CI, out, S);
            } else if (alloc_obj_func && callee == alloc_obj_func) {
                assert(CI->arg_size() == 3);

                // Initialize an IR builder.
                IRBuilder<> builder(CI);
                builder.SetCurrentDebugLocation(CI->getDebugLoc());
                auto newI = EmitGCAllocBytes(builder, CI, CI->getArgOperand(1), CI->getArgOperand(2));

                // Zero GC pointer fields if the operand bundle specifies offsets
                // This ensures GC sees valid pointers even if initialization is delayed
                // Note: ptr_offsets and zeroinit bundles are mutually exclusive
                auto ptr_offsets_bundle = CI->getOperandBundle("julia.gc_alloc_ptr_offsets");
                auto zeroinit_bundle = CI->getOperandBundle("julia.gc_alloc_zeroinit");
                assert(!(ptr_offsets_bundle && zeroinit_bundle) &&
                       "julia.gc_alloc_ptr_offsets and julia.gc_alloc_zeroinit bundles are mutually exclusive");

                if (ptr_offsets_bundle) {
                    Value *derived = builder.CreateAddrSpaceCast(newI,
                        PointerType::get(newI->getContext(), AddressSpace::Derived));
                    Constant *null_ptr = ConstantPointerNull::get(cast<PointerType>(T_prjlvalue));
                    for (Value *offset_val : ptr_offsets_bundle->Inputs) {
                        if (auto *CI_offset = dyn_cast<ConstantInt>(offset_val)) {
                            uint64_t offset = CI_offset->getZExtValue();
                            Value *ptr = builder.CreateInBoundsGEP(
                                Type::getInt8Ty(newI->getContext()), derived,
                                ConstantInt::get(T_size, offset));
                            builder.CreateAlignedStore(null_ptr, ptr, Align(sizeof(void*)));
                        }
                    }
                }

                // Zero a region if the operand bundle specifies it (for GenericMemory with boxed elements)
                // Bundle contains: (offset, size) where offset is start byte and size is bytes to zero
                // Both offset and size can be constants or dynamic SSA values
                if (zeroinit_bundle) {
                    assert(zeroinit_bundle->Inputs.size() == 2 &&
                           "julia.gc_alloc_zeroinit bundle requires exactly 2 arguments (offset, size)");
                    Value *offset_val = zeroinit_bundle->Inputs[0];
                    Value *size_val = zeroinit_bundle->Inputs[1];
                    // Skip if size is known to be zero at compile time
                    bool skip = false;
                    if (auto *const_size = dyn_cast<ConstantInt>(size_val)) {
                        if (const_size->isZero())
                            skip = true;
                    }
                    if (!skip) {
                        Value *derived = builder.CreateAddrSpaceCast(newI,
                            PointerType::get(newI->getContext(), AddressSpace::Derived));
                        Value *ptr = builder.CreateInBoundsGEP(
                            Type::getInt8Ty(newI->getContext()), derived, offset_val);
                        builder.CreateMemSet(ptr,
                            ConstantInt::get(Type::getInt8Ty(newI->getContext()), 0),
                            size_val, Align(sizeof(void*)));
                    }
                }

                // Replace uses of the call to `julia.gc_alloc_obj` with the call to
                // `julia.gc_alloc_bytes`.
                CI->replaceAllUsesWith(newI);

                // Update the pointer numbering.
                UpdatePtrNumbering(CI, newI, S);
            } else if (alloc_memory_func && callee == alloc_memory_func) {
                Value *newI = LowerGCAllocMemory(CI);
                CI->replaceAllUsesWith(newI);
                UpdatePtrNumbering(CI, newI, S);
            } else if (typeof_func && callee == typeof_func) {
                assert(CI->arg_size() == 1);
                IRBuilder<> builder(CI);
                builder.SetCurrentDebugLocation(CI->getDebugLoc());
                auto tag = EmitLoadTag(builder, T_size, CI->getArgOperand(0), tbaa_tag);
                auto masked = builder.CreateAnd(tag, ConstantInt::get(T_size, ~(uintptr_t)15));
                auto typ = builder.CreateAddrSpaceCast(builder.CreateIntToPtr(masked, JuliaType::get_pjlvalue_ty(masked->getContext())),
                                                       T_prjlvalue);
                typ->takeName(CI);
                CI->replaceAllUsesWith(typ);
                UpdatePtrNumbering(CI, typ, S);
            } else if ((call_func && callee == call_func) ||
                       (call2_func && callee == call2_func) ||
                       (call3_func && callee == call3_func)) {
                assert(T_prjlvalue);
                size_t nargs = CI->arg_size();
                size_t nframeargs = nargs-1;
                if (callee == call2_func)
                    nframeargs -= 2;
                else
                    nframeargs -= 1;
                SmallVector<Value*, 4> ReplacementArgs;
                auto arg_it = CI->arg_begin();
                assert(arg_it != CI->arg_end());
                Value *new_callee = *(arg_it++);
                assert(arg_it != CI->arg_end());
                ReplacementArgs.push_back(*(arg_it++));
                if (callee == call2_func) {
                    assert(arg_it != CI->arg_end());
                    ReplacementArgs.push_back(*(arg_it++));
                }
                maxframeargs = std::max(maxframeargs, nframeargs);
                int slot = 0;
                IRBuilder<> Builder (CI);
                for (; arg_it != CI->arg_end(); ++arg_it) {
                    // Julia emits IR with proper pointer types here, but because
                    // the julia.call signature is varargs, the optimizer is allowed
                    // to rewrite pointee types. It'll go away with opaque pointer
                    // types anyway.
                    Builder.CreateAlignedStore(*arg_it,
                            Builder.CreateInBoundsGEP(T_prjlvalue, Frame, ConstantInt::get(T_int32, slot++)),
                            Align(sizeof(void*)));
                }
                ReplacementArgs.push_back(nframeargs == 0 ?
                    (llvm::Value*)ConstantPointerNull::get(T_pprjlvalue) :
                    Builder.CreateAddrSpaceCast(Frame, PointerType::getUnqual(T_prjlvalue->getContext())));
                ReplacementArgs.push_back(ConstantInt::get(T_int32, nframeargs));
                if (callee == call2_func) {
                    // move trailing arg to the end now
                    Value *front = ReplacementArgs.front();
                    ReplacementArgs.erase(ReplacementArgs.begin());
                    ReplacementArgs.push_back(front);
                }
                FunctionType *FTy = callee == call3_func ? JuliaType::get_jlfunc3_ty(CI->getContext()) :
                                    callee == call2_func ? JuliaType::get_jlfunc2_ty(CI->getContext()) :
                                                           JuliaType::get_jlfunc_ty(CI->getContext());
                CallInst *NewCall = CallInst::Create(FTy, new_callee, ReplacementArgs, "", CI->getIterator());
                NewCall->setTailCallKind(CI->getTailCallKind());
                auto callattrs = CI->getAttributes();
                callattrs = AttributeList::get(CI->getContext(), callattrs.getFnAttrs(), callattrs.getRetAttrs(), {});
                if (auto new_callee = CI->getCalledFunction()) // get the parameter attributes from the function target (if possible)
                    callattrs = AttributeList::get(CI->getContext(), {callattrs, new_callee->getAttributes()});
                NewCall->setAttributes(callattrs);
                NewCall->takeName(CI);
                NewCall->copyMetadata(*CI);
                CI->replaceAllUsesWith(NewCall);
                UpdatePtrNumbering(CI, NewCall, S);
            } else {
                // Assert that ptr_offsets and zeroinit bundles are only used with gc_alloc_obj
                assert(!CI->getOperandBundle("julia.gc_alloc_ptr_offsets") &&
                       "julia.gc_alloc_ptr_offsets bundle should only be on julia.gc_alloc_obj calls");
                assert(!CI->getOperandBundle("julia.gc_alloc_zeroinit") &&
                       "julia.gc_alloc_zeroinit bundle should only be on julia.gc_alloc_obj calls");

                // Handle zeroinit_indirect bundle for jl_alloc_genericmemory_unchecked
                // This bundle specifies: (ptr_field_offset, size) where:
                // - ptr_field_offset: offset in the allocation where the data pointer is stored
                // - size: number of bytes to zero at the location pointed to by that pointer
                if (auto bundle = CI->getOperandBundle("julia.gc_alloc_zeroinit_indirect")) {
                    assert(callee && callee->getName() == "jl_alloc_genericmemory_unchecked" &&
                           "julia.gc_alloc_zeroinit_indirect bundle should only be on jl_alloc_genericmemory_unchecked calls");
                    assert(bundle->Inputs.size() == 2 &&
                           "julia.gc_alloc_zeroinit_indirect bundle requires exactly 2 arguments (ptr_offset, size)");
                    Value *ptr_field_offset = bundle->Inputs[0];
                    Value *size_val = bundle->Inputs[1];
                    // Skip if size is known to be zero at compile time
                    bool skip = false;
                    if (auto *const_size = dyn_cast<ConstantInt>(size_val)) {
                        if (const_size->isZero())
                            skip = true;
                    }
                    if (!skip) {
                        IRBuilder<> builder(CI->getNextNode());
                        builder.SetCurrentDebugLocation(CI->getDebugLoc());
                        // Load the data pointer from the specified offset in the allocation
                        Value *derived = builder.CreateAddrSpaceCast(CI,
                            PointerType::get(CI->getContext(), AddressSpace::Derived));
                        Value *ptr_field = builder.CreateInBoundsGEP(
                            Type::getInt8Ty(CI->getContext()), derived, ptr_field_offset);
                        Value *data_ptr = builder.CreateAlignedLoad(
                            PointerType::get(CI->getContext(), 0), ptr_field, Align(sizeof(void*)));
                        // Zero the data region
                        builder.CreateMemSet(data_ptr,
                            ConstantInt::get(Type::getInt8Ty(CI->getContext()), 0),
                            size_val, Align(sizeof(void*)));
                        ChangesMade = true;
                    }
                }

                SmallVector<OperandBundleDef,2> bundles;
                CI->getOperandBundlesAsDefs(bundles);
                bool gc_transition = false;
                Value *ptls = nullptr;
                for (auto &bundle: bundles)
                    if (bundle.getTag() == "gc-transition") {
                        gc_transition = true;
                        ptls = bundle.inputs()[0];
                    }

                // In theory LLVM wants us to lower this using RewriteStatepointsForGC
                if (gc_transition) {
                    // Insert the operations to switch to gc_safe if necessary.
                    IRBuilder<> builder(CI);
                    assert(ptls);
                    // We dont use emit_state_set here because safepoints are unconditional for any code that reaches this
                    // We are basically guaranteed to go from gc_unsafe to gc_safe and back, and both transitions need a safepoint
                    // We also can't add any BBs here, so just avoiding the branches is good
                    unsigned offset = offsetof(jl_tls_states_t, gc_state);
                    Value *gc_state = builder.CreateConstInBoundsGEP1_32(Type::getInt8Ty(builder.getContext()), ptls, offset, "gc_state");
                    LoadInst *last_gc_state = builder.CreateAlignedLoad(Type::getInt8Ty(builder.getContext()), gc_state, Align(sizeof(void*)));
                    last_gc_state->setOrdering(AtomicOrdering::Monotonic);
                    builder.CreateAlignedStore(builder.getInt8(JL_GC_STATE_SAFE), gc_state, Align(sizeof(void*)))->setOrdering(AtomicOrdering::Release);
                    MDNode *tbaa = get_tbaa_const(builder.getContext());
                    emit_gc_safepoint(builder, T_size, ptls, tbaa, false);
                    builder.SetInsertPoint(CI->getNextNode());
                    builder.CreateAlignedStore(last_gc_state, gc_state, Align(sizeof(void*)))->setOrdering(AtomicOrdering::Release);
                    emit_gc_safepoint(builder, T_size, ptls, tbaa, false);
                }
                if (CI->arg_size() == CI->getNumOperands()) {
                    /* No operand bundle to lower */
                    ++it;
                    continue;
                } else {
                    // remove all operand bundles
                    CallInst *NewCall = CallInst::Create(CI, {}, CI->getIterator());
                    NewCall->takeName(CI);
                    NewCall->copyMetadata(*CI);
                    CI->replaceAllUsesWith(NewCall);
                    UpdatePtrNumbering(CI, NewCall, S);
                }
            }
            if (!CI->use_empty()) {
                CI->replaceAllUsesWith(UndefValue::get(CI->getType()));
                UpdatePtrNumbering(CI, nullptr, S);
            }
            it = CI->eraseFromParent();
            ChangesMade = true;
        }
    }
    CleanupWriteBarriers(F, S, write_barriers, CFGModified);
    if (maxframeargs == 0 && Frame) {
        Frame->eraseFromParent();
    }
    else if (Frame) {
        Frame->setOperand(0, ConstantInt::get(T_int32, maxframeargs));
    }
    return ChangesMade;
}

// Compute the set of all objects that are live in from all predecessors. `LiveOuts` has the
// objects that are live out of the predecessors without a safepoint.
// TODO: reset any slots that contain values which are only live from some predecessors
static void AddInPredecessorLiveOuts(BasicBlock *BB, LargeSparseBitVector &LiveIn, State &S,
                                     const DenseMap<BasicBlock *, LargeSparseBitVector> &LiveOuts)
{
    // Nothing is live at function entry, which has no predecessors
    bool First = true;
    for (BasicBlock *Pred : predecessors(BB)) {
        const BBState &PredBBS = S.BBStates[Pred];
        const LargeSparseBitVector *LiveOut;
        if (PredBBS.HasSafepoint) {
            LiveOut = &S.LiveSets[PredBBS.LastSafepoint];
        } else {
            auto It = LiveOuts.find(Pred);
            if (It == LiveOuts.end())
                continue; // Not visited yet, or unreachable
            LiveOut = &It->second;
        }
        if (First) {
            LiveIn = *LiveOut;
            First = false;
        } else {
            LiveIn &= *LiveOut;
        }
        if (LiveIn.empty()) // Just a compiler performance optimization
            return;
    }
}

// Compute the set of all objects that are live out of each reachable block without a
// safepoint. No GC frame stores are placed in these blocks, so it is the same set that is
// live in from their predecessors.
static DenseMap<BasicBlock *, LargeSparseBitVector> ComputeLiveOutsWithoutSafepoint(State &S)
{
    // Iterate to the greatest fixpoint. In reverse post-order, only a back edge can come from a
    // block that was not visited yet. The first pass ignores those edges, and later passes can
    // only remove objects from the sets.
    DenseMap<BasicBlock *, LargeSparseBitVector> LiveOuts;
    ReversePostOrderTraversal<Function *> RPOT(S.F);
    bool Changed = true;
    while (Changed) {
        Changed = false;
        for (BasicBlock *BB : RPOT) {
            if (S.BBStates[BB].HasSafepoint)
                continue;
            LargeSparseBitVector LiveOut;
            AddInPredecessorLiveOuts(BB, LiveOut, S, LiveOuts);
            auto [It, Inserted] = LiveOuts.try_emplace(BB);
            if (Inserted || It->second != LiveOut) {
                It->second = std::move(LiveOut);
                Changed = true;
            }
        }
    }
    return LiveOuts;
}

void LateLowerGCFrame::PlaceGCFrameStore(State &S, unsigned R, unsigned MinColorRoot,
                                         ArrayRef<int> Colors, Value *GCFrame,
                                         Instruction *InsertBefore) {
    // Get the slot address.
    auto slotAddress = CallInst::Create(
        getOrDeclare(jl_intrinsics::getGCFrameSlot),
        {GCFrame, ConstantInt::get(Type::getInt32Ty(InsertBefore->getContext()), Colors[R] + MinColorRoot)},
        "gc_slot_addr_" + StringRef(std::to_string(Colors[R] + MinColorRoot)), InsertBefore->getIterator());

    Value *Val = GetPtrForNumber(S, R, InsertBefore);
    // Pointee types don't have semantics, so the optimizer is
    // free to rewrite them if convenient. We need to change
    // it back here for the store.
    assert(Val->getType() == T_prjlvalue);
    new StoreInst(Val, slotAddress, InsertBefore->getIterator());
}

// Reset `Count` adjacent slots to NULL, starting at `Slot`.
void LateLowerGCFrame::PlaceGCFrameReset(unsigned Slot, unsigned Count, Value *GCFrame,
                                         Instruction *InsertBefore) {
    IRBuilder<> builder(InsertBefore);
    auto slotAddress = [&](unsigned CurSlot) {
        return builder.CreateCall(getOrDeclare(jl_intrinsics::getGCFrameSlot),
                                  {GCFrame, builder.getInt32(CurSlot)},
                                  "gc_slot_addr_" + StringRef(std::to_string(CurSlot)));
    };
    if (Count >= 4) {
        unsigned PtrSize = InsertBefore->getDataLayout().getPointerSize();
        builder.CreateMemSet(slotAddress(Slot), builder.getInt8(0), Count * PtrSize, Align(PtrSize));
        return;
    }
    for (unsigned i = 0; i < Count; i++)
        builder.CreateStore(ConstantPointerNull::get(T_prjlvalue), slotAddress(Slot + i));
}

void LateLowerGCFrame::PlaceGCFrameStores(State &S, unsigned MinColorRoot,
                                          ArrayRef<int> Colors, int PreAssignedColors, Value *GCFrame)
{
    const auto LiveOuts = ComputeLiveOutsWithoutSafepoint(S);
    for (auto &BB : *S.F) {
        const BBState &BBS = S.BBStates[&BB];
        if (!BBS.HasSafepoint)
            continue;
        LargeSparseBitVector LiveIn;
        AddInPredecessorLiveOuts(&BB, LiveIn, S, LiveOuts);
        const LargeSparseBitVector *LastLive = &LiveIn;
        for (int Safepoint = BBS.FirstSafepoint; Safepoint >= BBS.LastSafepoint; --Safepoint) {
            const LargeSparseBitVector &NowLive = S.LiveSets[Safepoint];
            // reset slots which are no longer alive, as runs of adjacent slots
            SmallVector<int, 8> Dead;
            for (int Idx : *LastLive) {
                if (Colors[Idx] >= PreAssignedColors && !HasBitSet(NowLive, Idx))
                    Dead.push_back(Colors[Idx]);
            }
            llvm::sort(Dead);
            for (size_t i = 0, j; i < Dead.size(); i = j) {
                for (j = i + 1; j < Dead.size() && Dead[j] == Dead[j - 1] + 1; j++) {}
                PlaceGCFrameReset(Dead[i] + MinColorRoot, j - i, GCFrame,
                                  S.SafepointNumbering[Safepoint]);
            }
            // store values which are alive in this safepoint but
            // haven't been stored in the GC frame before
            for (int Idx : NowLive) {
                if (!HasBitSet(*LastLive, Idx)) {
                    PlaceGCFrameStore(S, Idx, MinColorRoot, Colors, GCFrame,
                      S.SafepointNumbering[Safepoint]);
                }
            }
            LastLive = &NowLive;
        }
    }
}

void LateLowerGCFrame::PlaceRootsAndUpdateCalls(ArrayRef<int> Colors, int PreAssignedColors, State &S,
                                                std::map<Value *, std::pair<int, int>>) {
    auto F = S.F;
    auto T_int32 = Type::getInt32Ty(F->getContext());
    int MaxColor = -1;
    for (auto C : Colors)
        if (C > MaxColor)
            MaxColor = C;

    // Insert instructions for the actual gc frame
    if (MaxColor != -1 || !S.ArrayAllocas.empty() || !S.TrackedStores.empty()) {
        // Create and push a GC frame.
        auto gcframe = CallInst::Create(
            getOrDeclare(jl_intrinsics::newGCFrame),
            {ConstantInt::get(T_int32, 0)},
            "gcframe");
        gcframe->insertBefore(F->getEntryBlock().begin());

        auto pushGcframe = CallInst::Create(
            getOrDeclare(jl_intrinsics::pushGCFrame),
            {gcframe, ConstantInt::get(T_int32, 0)});
        if (isa<Argument>(pgcstack))
             pushGcframe->insertAfter(gcframe);
         else
             pushGcframe->insertAfter(cast<Instruction>(pgcstack));

        // we don't run memsetopt after this, so run a basic approximation of it
        // that removes any redundant memset calls in the prologue since getGCFrameSlot already includes the null store
        Instruction *toerase = nullptr;
        for (auto &I : F->getEntryBlock()) {
            if (toerase)
                toerase->eraseFromParent();
            toerase = nullptr;
            Value *ptr;
            Value *value;
            bool isvolatile;
            if (auto *SI = dyn_cast<StoreInst>(&I)) {
                ptr = SI->getPointerOperand();
                value = SI->getValueOperand();
                isvolatile = SI->isVolatile();
            }
            else if (auto *MSI = dyn_cast<MemSetInst>(&I)) {
                ptr = MSI->getDest();
                value = MSI->getValue();
                isvolatile = MSI->isVolatile();
            }
            else {
                continue;
            }
            ptr = ptr->stripInBoundsOffsets();
            AllocaInst *AI = dyn_cast<AllocaInst>(ptr);
            if (isa<GetElementPtrInst>(ptr))
                break;
            if (!S.ArrayAllocas.count(AI))
                continue;
            if (isvolatile || !isa<Constant>(value) || !cast<Constant>(value)->isNullValue())
                break; // stop once we reach a pointer operation that couldn't be analyzed or isn't a null store
            toerase = &I;
        }
        if (toerase)
            toerase->eraseFromParent();
        toerase = nullptr;

        // Replace Allocas
        unsigned AllocaSlot = 2; // first two words are metadata
        Align FrameAlign(16);
        auto replace_alloca = [this, gcframe, &AllocaSlot, &FrameAlign, T_int32](AllocaInst *&AI) {
            // Preserve both the alloca's alignment and its offset within the frame.
            FrameAlign = std::max(FrameAlign, AI->getAlign());
            unsigned align = AI->getAlign().value() / sizeof(void*); // TODO: use DataLayout pointer size
            if (align > 1)
                AllocaSlot = LLT_ALIGN(AllocaSlot, align);
            Instruction *slotAddress = CallInst::Create(
                getOrDeclare(jl_intrinsics::getGCFrameSlot),
                {gcframe, ConstantInt::get(T_int32, AllocaSlot - 2)});
            slotAddress->insertAfter(gcframe);
            SmallString<16> Name(AI->getName());

            // Check for lifetime intrinsics on this alloca, we can't keep them
            // because we're changing the semantics
            SmallVector<CallInst*, 0> ToDelete;
            RecursivelyVisit<IntrinsicInst>([&](Use &VU) {
                IntrinsicInst *II = cast<IntrinsicInst>(VU.getUser());
                if ((II->getIntrinsicID() != Intrinsic::lifetime_start &&
                            II->getIntrinsicID() != Intrinsic::lifetime_end))
                    return;
                ToDelete.push_back(II);
            }, AI);
            for (CallInst *II : ToDelete) {
                II->eraseFromParent();
            }
            assert(slotAddress->getType() == AI->getType());
            AI->replaceAllUsesWith(slotAddress);
            AI->eraseFromParent();
            AI = NULL;
            // Recompute the address in each block that uses it, like a frame index.
            // Keeping all slot GEPs in the entry block leaves O(N) values live across
            // blocks (CodeGenPrepare does not sink GEPs used as call arguments), which
            // triggers quadratic compile time in LLVM's MachineSinking pass.
            DenseMap<BasicBlock *, Instruction *> SlotInBB;
            for (Use &U : make_early_inc_range(slotAddress->uses())) {
                auto *UI = cast<Instruction>(U.getUser());
                auto *PN = dyn_cast<PHINode>(UI);
                BasicBlock *BB = PN ? PN->getIncomingBlock(U) : UI->getParent();
                if (BB == slotAddress->getParent())
                    continue;
                Instruction *&Local = SlotInBB[BB];
                if (!Local) {
                    Local = slotAddress->clone();
                    Local->setName(Name);
                    Local->insertBefore(BB->getFirstInsertionPt());
                }
                U.set(Local);
            }
            if (slotAddress->use_empty() && !slotAddress->isUsedByMetadata())
                slotAddress->eraseFromParent();
            else
                slotAddress->setName(Name);
        };
        for (auto AI : S.ArrayAllocas) {
            replace_alloca(AI.first);
            AllocaSlot += AI.second;
        }
        for (auto Store : S.TrackedStores) {
            auto SI = Store.first;
            auto Base = SI->getValueOperand();
            //auto Tracked = TrackCompositeType(Base->getType());
            for (unsigned i = 0; i < Store.second; ++i) {
                auto slotAddress = CallInst::Create(
                    getOrDeclare(jl_intrinsics::getGCFrameSlot),
                    {gcframe, ConstantInt::get(T_int32, AllocaSlot - 2)}, "gc_slot_addr" + StringRef(std::to_string(AllocaSlot - 2)));
                slotAddress->insertBefore(SI->getIterator());
                auto ValExpr = std::make_pair(Base, isa<PointerType>(Base->getType()) ? -1 : i);
                auto Elem = MaybeExtractScalar(S, ValExpr, SI);
                assert(Elem->getType() == T_prjlvalue);
                //auto Idxs = ArrayRef<unsigned>(Tracked[i]);
                //Value *Elem = ExtractScalar(Base, true, Idxs, SI);
                Value *shadowStore = new StoreInst(Elem, slotAddress, SI->getIterator());
                (void)shadowStore;
                // TODO: shadowStore->setMetadata(LLVMContext::MD_tbaa, tbaa_gcframe);
                AllocaSlot++;
            }
        }
        auto NRoots = ConstantInt::get(T_int32, MaxColor + 1 + AllocaSlot - 2);
        gcframe->setArgOperand(0, NRoots);
        if (FrameAlign > Align(16))
            gcframe->addRetAttr(Attribute::getWithAlignment(F->getContext(), FrameAlign));
        pushGcframe->setArgOperand(1, NRoots);

        // Insert GC frame stores
        PlaceGCFrameStores(S, AllocaSlot - 2, Colors, PreAssignedColors, gcframe);
        // Insert GCFrame pops
        for (auto &BB : *F) {
            if (isa<ReturnInst>(BB.getTerminator())) {
                auto popGcframe = CallInst::Create(
                    getOrDeclare(jl_intrinsics::popGCFrame),
                    {gcframe});
                popGcframe->insertBefore(BB.getTerminator()->getIterator());
            }
        }
    }
}

// Replace the undefined GC pointers in a constant by null. An aggregate that is undefined as a
// whole becomes zero. `BecomesTracked`: the constant is a pointer in address space 0, or a
// vector of them, that is cast to a GC pointer later, so treat it like one.
static Constant *DefinePointers(Constant *C, bool BecomesTracked)
{
    if (!BecomesTracked && CountTrackedPointers(C->getType()).count == 0)
        return C;
    if (isa<UndefValue>(C)) // includes poison
        return Constant::getNullValue(C->getType());
    if (!isa<ConstantAggregate>(C))
        return C;
    SmallVector<Constant*, 4> Elts;
    for (Use &Elt : C->operands())
        Elts.push_back(DefinePointers(cast<Constant>(Elt), BecomesTracked));
    if (auto *ST = dyn_cast<StructType>(C->getType()))
        return ConstantStruct::get(ST, Elts);
    if (auto *AT = dyn_cast<ArrayType>(C->getType()))
        return ConstantArray::get(AT, Elts);
    return ConstantVector::get(Elts);
}

// A GC pointer that the program doesn't use can be undef or poison. For an undefined variable,
// codegen uses null, but LLVM may merge that with other values: `select i1 poison, ptr null,
// ptr null` is poison. For LLVM this makes no difference. But if another path uses the pointer
// later, it is live at a safepoint, and we may store it into the GC frame. The GC would then
// follow whatever happens to be in the register.
//
// So before we look for roots, replace undef and poison by null, and freeze the condition of
// each select, so that it gives one of its two values. Then phi nodes, selects and shuffles of
// defined pointers are defined. This stays so: a later pass may replace an undefined value by a
// defined one, but not the other way round, except on paths that the program never takes.
//
// Loads, calls and `extractelement` with a variable index are left alone. We rely on codegen
// that they give null or an object, also on paths where the result isn't used.
static void DefinePointers(Function &F)
{
    // LLVM also merges pointers in address space 0 and casts the result to a GC pointer. Constants,
    // for instance, are loaded as such pointers (see `literal_pointer_val`). Find those casts, and
    // the phi nodes, selects and vector instructions that their operands come from.
    SmallSetVector<Instruction*, 8> Untracked;
    for (Instruction &I : instructions(F)) {
        if (auto *ASCI = dyn_cast<AddrSpaceCastInst>(&I)) {
            if (CountTrackedPointers(ASCI->getDestTy()).count && !CountTrackedPointers(ASCI->getSrcTy()).count)
                Untracked.insert(ASCI);
        }
    }
    for (size_t i = 0; i < Untracked.size(); i++) {
        for (Value *V : Untracked[i]->operands()) {
            if (V->getType()->isPtrOrPtrVectorTy() &&
                (isa<PHINode>(V) || isa<SelectInst>(V) || isa<FreezeInst>(V) || isa<InsertElementInst>(V) ||
                 isa<ExtractElementInst>(V) || isa<ShuffleVectorInst>(V)))
                Untracked.insert(cast<Instruction>(V));
        }
    }
    for (Instruction &I : make_early_inc_range(instructions(F))) {
        bool BecomesTracked = Untracked.contains(&I);
        for (Use &U : I.operands()) {
            if (auto *C = dyn_cast<Constant>(U))
                U.set(DefinePointers(C, BecomesTracked && C->getType()->isPtrOrPtrVectorTy()));
        }
        if (!BecomesTracked && CountTrackedPointers(I.getType()).count == 0)
            continue;
        if (auto *SI = dyn_cast<SelectInst>(&I)) {
            Value *Cond = SI->getCondition();
            if (!isGuaranteedNotToBeUndefOrPoison(Cond, nullptr, SI))
                SI->setCondition(new FreezeInst(Cond, Cond->getName() + ".fr", SI->getIterator()));
        }
        else if (auto *SVI = dyn_cast<ShuffleVectorInst>(&I)) {
            // Take the elements that the mask leaves undefined from a vector of nulls.
            auto *VTy = dyn_cast<FixedVectorType>(SVI->getType());
            if (!VTy || !is_contained(SVI->getShuffleMask(), PoisonMaskElem))
                continue;
            SmallVector<int, 8> Mask;
            for (int Elt : SVI->getShuffleMask())
                Mask.push_back(Mask.size() + (Elt == PoisonMaskElem ? VTy->getNumElements() : 0));
            auto *Defined = new ShuffleVectorInst(SVI, Constant::getNullValue(VTy), Mask, "",
                                                  std::next(SVI->getIterator()));
            SVI->replaceUsesWithIf(Defined, [=](Use &U) { return U.getUser() != Defined; });
        }
    }
}

bool LateLowerGCFrame::runOnFunction(Function &F, bool *CFGModified) {
    if (F.hasFnAttribute("thunk"))
        return false;

    initAll(*F.getParent());
    smallAllocFunc = getOrDeclare(jl_well_known::GCSmallAlloc);
    LLVM_DEBUG(dbgs() << "GC ROOT PLACEMENT: Processing function " << F.getName() << "\n");

    pgcstack = getPGCstack(F);
    for (auto &BB : F) {
        for (auto &I : make_early_inc_range(BB)) {
            auto *CI = dyn_cast<CallInst>(&I);
            if (!CI)
                continue;
            if (isObjrefSlotFunc(CI->getCalledOperand())) {
                CI->replaceAllUsesWith(CI->getArgOperand(0));
                CI->eraseFromParent();
                continue;
            }
            // Drop the optimistic memory effects codegen put on "julia.safepoint"
            // calls (see add_fn_attrs_for_effects). They were only valid while the
            // GC frame was implicit: once this pass makes the frame stores
            // explicit, a callee that claims not to read them would let DSE/GVN
            // delete or forward the roots it actually scans through pgcstack.
            if (!pgcstack || !CI->hasFnAttr("julia.safepoint"))
                continue;
            CI->removeFnAttr(Attribute::Memory);
            for (unsigned i = 0; i < CI->arg_size(); i++) {
                if (CI->getParamAttr(i, "gcstack").isValid())
                    CI->removeParamAttr(i, Attribute::ReadNone);
            }
        }
    }
    if (pgcstack) {
      DefinePointers(F);
      State S = LocalScan(F);
      ElideFreshWriteBarriers(F, S);
      // If there is no safepoint after the first reachable def, then we don't need any roots (even those for allocas)
      if (std::any_of(S.BBStates.begin(), S.BBStates.end(),
                  [&F](auto BBS) {
                      if (BBS.first == &F.getEntryBlock())
                          return BBS.second.FirstSafepointAfterFirstDef != -1;
                      return BBS.second.HasSafepoint;
                  })) {
        ComputeLiveness(S);
        auto Colors = ColorRoots(S);
        std::map<Value *, std::pair<int, int>> CallFrames; // = OptimizeCallFrames(S, Ordering);
        PlaceRootsAndUpdateCalls(Colors.first, Colors.second, S, CallFrames);
      }
      CleanupIR(F, &S, CFGModified);
    }
    else {
      CleanupIR(F, nullptr, CFGModified);
    }

    return true;
}

PreservedAnalyses LateLowerGCPass::run(Function &F, FunctionAnalysisManager &AM)
{
    auto GetDT = [&AM, &F]() -> DominatorTree & {
        return AM.getResult<DominatorTreeAnalysis>(F);
    };
    auto lateLowerGCFrame = LateLowerGCFrame(GetDT);
    bool CFGModified = false;
    bool modified = lateLowerGCFrame.runOnFunction(F, &CFGModified);
#ifdef JL_VERIFY_PASSES
    assert(!verifyLLVMIR(F));
#endif
    if (modified) {
        if (CFGModified) {
            return PreservedAnalyses::none();
        } else {
            return PreservedAnalyses::allInSet<CFGAnalyses>();
        }
    }
    return PreservedAnalyses::all();
}
