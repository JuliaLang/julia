// This file is a part of Julia. License is MIT: https://julialang.org/license

/*
  LLVM passes that may be partially modified by a third-party GC implementation.
*/

#include "llvm-version.h"
#include "passes.h"

#include "llvm/IR/DerivedTypes.h"
#include <llvm-c/Core.h>
#include <llvm-c/Types.h>

#include <llvm/ADT/Statistic.h>
#include <llvm/ADT/BitVector.h>
#include <llvm/ADT/DenseMap.h>
#include <llvm/ADT/MapVector.h>
#include <llvm/ADT/PostOrderIterator.h>
#include <llvm/ADT/SetVector.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/ADT/SmallSet.h>
#include <llvm/Support/MathExtras.h>
#include <cstring>
#include <llvm/Analysis/CFG.h>
#include <llvm/Analysis/DomTreeUpdater.h>
#include <llvm/Analysis/InstSimplifyFolder.h>
#include <llvm/IR/Value.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Dominators.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/IntrinsicInst.h>
#include <llvm/IR/MDBuilder.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/ModuleSlotTracker.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Pass.h>
#include <llvm/Support/Debug.h>
#include <llvm/Transforms/Utils/BasicBlockUtils.h>
#include <llvm/Transforms/Utils/ModuleUtils.h>

#include <llvm/InitializePasses.h>

#include "llvm-codegen-shared.h"
#include "julia.h"
#include "julia_internal.h"
#include "julia_assert.h"
#include "llvm-pass-helpers.h"
#include <map>
#include <string>
#include <optional>

#ifndef LLVM_GC_PASSES_H
#define LLVM_GC_PASSES_H

using namespace llvm;

/* Julia GC Root Placement pass. For a general overview of the design of GC
   root lowering, see the devdocs. This file is the actual implementation.

   The actual algorithm is fairly straightforward. First recall the goal of this
   pass:

   Minimize the number of needed gc roots/stores to them subject to the constraint
   that at every safepoint, any live gc-tracked pointer (i.e. for which there is
   a path after this point that contains a use of this pointer) is in some gc slot.

   In particular, in order to understand this algorithm, it is important to
   realize that the only places where rootedness matters is at safepoints.

   Now, the primary phases of the algorithm are:

   1. Local Scan

      During this step, each Basic Block is inspected and analyzed for local
      properties. In particular, we want to determine the ordering of any of
      the following activities:

        - Any Def of a gc-tracked pointer. In general Defs are the results of
          calls or loads from appropriate memory locations. Phi nodes and
          selects do complicate this story slightly as described below.
        - Any use of a gc-tracked or derived pointer. As described in the
          devdocs, a use is in general one of
              a) a load from a tracked/derived value
              b) a store to a tracked/derived value
              c) a store OF a tracked/derived value
              d) a use of a value as a call operand (including operand bundles)
        - Any safepoint

      Crucially, we also perform pointer numbering during the local scan,
      assigning every Def a unique integer and caching the integer for each
      derived pointer. This allows us to operate only on the set of Defs (
      represented by these integers) for the rest of the algorithm. We also
      maintain some local utility information that is needed by later passes
      (see the BBState struct for details).

    2. Dataflow Computation

      This computation operates entirely over the function's control flow graph
      and does not look into a basic block. The algorithm is essentially
      textbook iterative data flow for liveness computation. However, the
      data flow equations are slightly more complicated because we also
      forward propagate rootedness information in addition to backpropagating
      liveness.

    3. Live Set Computation

      With the liveness information from the previous step, we can now compute,
      for every safepoint, the set of values live at that particular safepoint.
      There are three pieces of information being combined here:
           i. Values that needed to be live due to local analysis (e.g. there
              was a def, then a safepoint, then a use). This was computed during
              local analysis.
          ii. Values that are live across the basic block (i.e. they are live
              at every safepoint within the basic block). This relies entirely
              on the liveness information.
         iii. Values that are now live-out from the basic block (i.e. they are
              live at every safepoint following their def). During local
              analysis, we keep, for every safepoint, those values that would
              be live if they were live out. Here we can check if they are
              actually live-out and make the appropriate additions to the live
              set.

       We also track the union of all live sets (`EverLive`) so root coloring
       only considers values actually live at some safepoint.

    4. GC Root coloring

      Two values which are not simultaneously live at a safepoint can share the
      same slot. This is an important optimization, because otherwise long
      functions would have exceptionally large GC slots, reducing performance
      and bloating the size of the stack. Rather than materializing an explicit
      O(N^2) interference graph, we compute post-refinement safepoint liveness
      across basic blocks and greedily assign colors during a pre-order walk of
      the dominator tree. Because every tracked value is an SSA definition, its
      live range is a connected subtree of the dominator tree, so pre-order
      coloring is optimal on the SSA safepoint-liveness interference graph while
      staying strictly sound on all CFGs.

    5. JLCall frame optimizations

      Unlike earlier iterations of the gc root placement logic, jlcall frames
      are no longer treated as a special case and need not necessarily be sunk
      into the gc frame. Additionally, we now emit lifetime
      intrinsics, so regular stack slot coloring will merge any jlcall frames
      not sunk into the gc frame. Nevertheless performing such sinking can still
      be profitable. Since all arguments to a jlcall are guaranteed to be live
      at that call in some gc slot, we can attempt to rearrange the slots within
      the gc-frame, or reuse slots not assigned at that particular location
      for the gcframe. However, even without this optimization, stack frames
      are at most two times larger than optimal (because regular stack coloring
      can merge the jlcall allocas).

      N.B.: This step is not yet implemented.

    6. Root placement

      This performs the actual insertion of the GCFrame pushes/pops, zeros out
      the gc frame and creates the stores to the gc frame according to the
      stack slot assignment computed in the previous step. GC frames stores
      are generally sunk right before the first safe point that use them
      (this is beneficial for code where the primary path does not have
      safepoints, but some other path - e.g. the error path does). However,
      if the first safepoint is not dominated by the definition (this can
      happen due to the non-ssa corner cases), the store is inserted right after
      the definition.

    7. Cleanup

      This step performs necessary cleanup before passing the IR to codegen. In
      particular, it removes any calls to julia_from_objref intrinsics and
      removes the extra operand bundles from ccalls. In the future it could
      also strip the addrspace information from all values as this
      information is no longer needed.


  There are a couple important special cases that deserve special attention:

    A. PHIs and Selects

      In general PHIs and selects are treated as separate defs for the purposes
      of the algorithm and their operands as uses of those values. It is
      important to consider however WHERE the uses of PHI's operands are
      located. It is neither at the start of the basic block, because the values
      do not dominate the block (so can't really consider them live-in), nor
      at the end of the predecessor (because they are actually live out).
      Instead it is best to think of those uses as living on the edge between
      the appropriate predecessor and the block containing the PHI.

      Another concern is PHIs of derived values. Since we cannot simply root
      these values by storing them to a GC slot, we need to insert a new,
      artificial PHI that tracks the base pointers for the derived values. E.g.
      in:

      A:
        %Abase = load addrspace(10) *...
        %Aderived = addrspacecast %Abase to addrspace(11)
      B:
        %Bbase = load addrspace(10) *...
        %Bderived = addrspacecast %Bbase to addrspace(11)
      C:
        %phi = phi [%Aderived, %A
                    %Bderived, %B]

      we will insert another phi in C to track the relevant base pointers:

        %philift = phi [%Abase, %A
                        %Bbase, %B]

      We then pretend, for the purposes of numbering that %phi was derived from
      %philift. Note that in order to be able to do this, we need to be able to
      perform this lifting either during numbering or instruction scanning.

    B. Vectors of pointers/Union representations

      Since this pass runs very late in the pass pipeline, it runs after the
      various vectorization passes. As a result, we have to potentially deal
      with vectors of gc-tracked pointers. For the purposes of most of the
      algorithm, we simply assign every element of the vector a separate number
      and no changes are needed. However, those parts of the algorithm that
      look at IR need to be aware of the possibility of encountering vectors of
      pointers.

      Similarly, unions (e.g. in call returns) are represented as a struct of
      a gc-tracked value and an argument selector. We simply assign a single
      number to this struct and proceed as if it was a single pointer. However,
      this again requires care at the IR level.

    C. Non mem2reg'd allocas

      Under some circumstances, allocas will still be present in the IR when
      we get to this pass. We don't try very hard to handle this case, and
      simply sink the alloca into the GCFrame.
*/

// Flat sorted-chunk sparse bitvector. Storing chunks contiguously avoids
// per-node heap allocations (unlike llvm::SparseBitVector's std::list), reuses
// capacity across clear()/assignment, and supports zero-allocation set diffs.
class GCBitVector {
public:
    static constexpr unsigned WordsPerChunk = 16; // 1024 bits (128-byte bitmask) per chunk
    static constexpr unsigned BitsPerChunk = WordsPerChunk * 64;

    struct Chunk {
        unsigned Index;
        uint64_t Bits[WordsPerChunk];
    };

private:
    SmallVector<Chunk, 0> Chunks;

    size_t findLowerBound(unsigned ChunkIdx) const {
        size_t Lo = 0, Hi = Chunks.size();
        while (Lo < Hi) {
            size_t Mid = Lo + (Hi - Lo) / 2;
            if (Chunks[Mid].Index < ChunkIdx)
                Lo = Mid + 1;
            else
                Hi = Mid;
        }
        return Lo;
    }

    static bool isZeroChunk(const Chunk &C) {
        uint64_t Acc = 0;
        for (unsigned w = 0; w < WordsPerChunk; ++w)
            Acc |= C.Bits[w];
        return Acc == 0;
    }

    static void appendWordBits(unsigned WordBase, uint64_t W, SmallVectorImpl<int> &Out) {
        while (W) {
            Out.push_back((int)(WordBase + llvm::countr_zero(W)));
            W &= W - 1;
        }
    }

    static void appendChunkBits(const Chunk &C, SmallVectorImpl<int> &Out) {
        unsigned Base = C.Index * BitsPerChunk;
        for (unsigned w = 0; w < WordsPerChunk; ++w)
            appendWordBits(Base + w * 64, C.Bits[w], Out);
    }

public:
    class iterator {
        const Chunk *Cur;
        const Chunk *End;
        unsigned Word;
        uint64_t CurBits;

        void advance() {
            while (Cur != End) {
                while (Word < WordsPerChunk) {
                    CurBits = Cur->Bits[Word];
                    if (CurBits != 0)
                        return;
                    ++Word;
                }
                ++Cur;
                Word = 0;
            }
            CurBits = 0;
        }

    public:
        iterator(const Chunk *C, const Chunk *E) : Cur(C), End(E), Word(0), CurBits(0) {
            advance();
        }
        int operator*() const {
            return (int)(Cur->Index * BitsPerChunk + Word * 64 + llvm::countr_zero(CurBits));
        }
        iterator &operator++() {
            CurBits &= CurBits - 1;
            if (CurBits == 0) {
                ++Word;
                advance();
            }
            return *this;
        }
        bool operator!=(const iterator &RHS) const {
            return Cur != RHS.Cur || Word != RHS.Word || CurBits != RHS.CurBits;
        }
        bool operator==(const iterator &RHS) const { return !(*this != RHS); }
    };

    iterator begin() const { return iterator(Chunks.begin(), Chunks.end()); }
    iterator end() const { return iterator(Chunks.end(), Chunks.end()); }

    bool empty() const { return Chunks.empty(); }
    size_t numChunks() const { return Chunks.size(); }
    void clear() { Chunks.clear(); }

    bool test(unsigned Bit) const {
        unsigned ChunkIdx = Bit / BitsPerChunk;
        size_t Pos = findLowerBound(ChunkIdx);
        if (Pos == Chunks.size() || Chunks[Pos].Index != ChunkIdx)
            return false;
        unsigned Local = Bit % BitsPerChunk;
        return (Chunks[Pos].Bits[Local / 64] & (uint64_t(1) << (Local % 64))) != 0;
    }

    void set(unsigned Bit) {
        unsigned ChunkIdx = Bit / BitsPerChunk;
        size_t Pos = findLowerBound(ChunkIdx);
        if (Pos == Chunks.size() || Chunks[Pos].Index != ChunkIdx) {
            Chunk C{};
            C.Index = ChunkIdx;
            Chunks.insert(Chunks.begin() + Pos, C);
        }
        unsigned Local = Bit % BitsPerChunk;
        Chunks[Pos].Bits[Local / 64] |= uint64_t(1) << (Local % 64);
    }

    void reset(unsigned Bit) {
        unsigned ChunkIdx = Bit / BitsPerChunk;
        size_t Pos = findLowerBound(ChunkIdx);
        if (Pos == Chunks.size() || Chunks[Pos].Index != ChunkIdx)
            return;
        unsigned Local = Bit % BitsPerChunk;
        unsigned Word = Local / 64;
        Chunks[Pos].Bits[Word] &= ~(uint64_t(1) << (Local % 64));
        if (Chunks[Pos].Bits[Word] == 0 && isZeroChunk(Chunks[Pos]))
            Chunks.erase(Chunks.begin() + Pos);
    }

    bool operator==(const GCBitVector &RHS) const {
        if (Chunks.size() != RHS.Chunks.size())
            return false;
        for (size_t i = 0; i < Chunks.size(); ++i) {
            if (Chunks[i].Index != RHS.Chunks[i].Index)
                return false;
            if (std::memcmp(Chunks[i].Bits, RHS.Chunks[i].Bits, sizeof(Chunks[i].Bits)) != 0)
                return false;
        }
        return true;
    }

    bool operator!=(const GCBitVector &RHS) const { return !(*this == RHS); }

    void operator|=(const GCBitVector &RHS) {
        if (this == &RHS || RHS.Chunks.empty())
            return;
        if (Chunks.empty()) {
            Chunks = RHS.Chunks;
            return;
        }
        size_t i = 0, j = 0, Extra = 0;
        while (i < Chunks.size() && j < RHS.Chunks.size()) {
            if (Chunks[i].Index < RHS.Chunks[j].Index) {
                ++i;
            } else if (Chunks[i].Index == RHS.Chunks[j].Index) {
                for (unsigned w = 0; w < WordsPerChunk; ++w)
                    Chunks[i].Bits[w] |= RHS.Chunks[j].Bits[w];
                ++i;
                ++j;
            } else {
                ++Extra;
                ++j;
            }
        }
        Extra += RHS.Chunks.size() - j;
        if (Extra == 0)
            return;
        size_t OldN = Chunks.size();
        size_t M = RHS.Chunks.size();
        Chunks.resize_for_overwrite(OldN + Extra);
        size_t out = OldN + Extra;
        i = OldN;
        j = M;
        while (i > 0 && j > 0) {
            if (out == i)
                return;
            if (Chunks[i - 1].Index > RHS.Chunks[j - 1].Index) {
                Chunks[--out] = Chunks[--i];
            } else if (Chunks[i - 1].Index == RHS.Chunks[j - 1].Index) {
                Chunks[--out] = Chunks[--i];
                --j;
            } else {
                Chunks[--out] = RHS.Chunks[--j];
            }
        }
        while (j > 0)
            Chunks[--out] = RHS.Chunks[--j];
    }

    void operator&=(const GCBitVector &RHS) {
        if (this == &RHS)
            return;
        size_t i = 0, j = 0, out = 0;
        while (i < Chunks.size() && j < RHS.Chunks.size()) {
            if (Chunks[i].Index < RHS.Chunks[j].Index) {
                ++i;
            } else if (Chunks[i].Index > RHS.Chunks[j].Index) {
                ++j;
            } else {
                uint64_t Acc = 0;
                for (unsigned w = 0; w < WordsPerChunk; ++w) {
                    uint64_t V = Chunks[i].Bits[w] & RHS.Chunks[j].Bits[w];
                    Chunks[out].Bits[w] = V;
                    Acc |= V;
                }
                if (Acc != 0) {
                    Chunks[out].Index = Chunks[i].Index;
                    ++out;
                }
                ++i;
                ++j;
            }
        }
        Chunks.truncate(out);
    }

    void intersectWithComplement(const GCBitVector &RHS) {
        if (this == &RHS) {
            Chunks.clear();
            return;
        }
        size_t i = 0, j = 0, out = 0;
        while (i < Chunks.size() && j < RHS.Chunks.size()) {
            if (Chunks[i].Index < RHS.Chunks[j].Index) {
                if (out != i)
                    Chunks[out] = Chunks[i];
                ++out;
                ++i;
            } else if (Chunks[i].Index > RHS.Chunks[j].Index) {
                ++j;
            } else {
                uint64_t Acc = 0;
                for (unsigned w = 0; w < WordsPerChunk; ++w) {
                    uint64_t V = Chunks[i].Bits[w] & ~RHS.Chunks[j].Bits[w];
                    Chunks[out].Bits[w] = V;
                    Acc |= V;
                }
                if (Acc != 0) {
                    Chunks[out].Index = Chunks[i].Index;
                    ++out;
                }
                ++i;
                ++j;
            }
        }
        while (i < Chunks.size()) {
            if (out != i)
                Chunks[out] = Chunks[i];
            ++out;
            ++i;
        }
        Chunks.truncate(out);
    }

    // Zero-allocation append of all set bits in (A \ B) to Out.
    static void appendDiff(const GCBitVector &A, const GCBitVector &B,
                           SmallVectorImpl<int> &Out) {
        size_t i = 0, j = 0;
        while (i < A.Chunks.size() && j < B.Chunks.size()) {
            if (A.Chunks[i].Index < B.Chunks[j].Index) {
                appendChunkBits(A.Chunks[i], Out);
                ++i;
            } else if (A.Chunks[i].Index > B.Chunks[j].Index) {
                ++j;
            } else {
                unsigned Base = A.Chunks[i].Index * BitsPerChunk;
                for (unsigned w = 0; w < WordsPerChunk; ++w)
                    appendWordBits(Base + w * 64, A.Chunks[i].Bits[w] & ~B.Chunks[j].Bits[w], Out);
                ++i;
                ++j;
            }
        }
        while (i < A.Chunks.size()) {
            appendChunkBits(A.Chunks[i], Out);
            ++i;
        }
    }

    // Zero-allocation single-pass symmetric diff: appends (A \ B) to OnlyA
    // and (B \ A) to OnlyB.
    static void appendSymDiff(const GCBitVector &A, const GCBitVector &B,
                              SmallVectorImpl<int> &OnlyA,
                              SmallVectorImpl<int> &OnlyB) {
        size_t i = 0, j = 0;
        while (i < A.Chunks.size() && j < B.Chunks.size()) {
            if (A.Chunks[i].Index < B.Chunks[j].Index) {
                appendChunkBits(A.Chunks[i], OnlyA);
                ++i;
            } else if (A.Chunks[i].Index > B.Chunks[j].Index) {
                appendChunkBits(B.Chunks[j], OnlyB);
                ++j;
            } else {
                unsigned Base = A.Chunks[i].Index * BitsPerChunk;
                for (unsigned w = 0; w < WordsPerChunk; ++w) {
                    uint64_t AW = A.Chunks[i].Bits[w];
                    uint64_t BW = B.Chunks[j].Bits[w];
                    appendWordBits(Base + w * 64, AW & ~BW, OnlyA);
                    appendWordBits(Base + w * 64, BW & ~AW, OnlyB);
                }
                ++i;
                ++j;
            }
        }
        while (i < A.Chunks.size()) {
            appendChunkBits(A.Chunks[i], OnlyA);
            ++i;
        }
        while (j < B.Chunks.size()) {
            appendChunkBits(B.Chunks[j], OnlyB);
            ++j;
        }
    }

    // Zero-allocation append of all set bits in (A & B) to Out.
    static void appendIntersect(const GCBitVector &A, const GCBitVector &B,
                                SmallVectorImpl<int> &Out) {
        size_t i = 0, j = 0;
        while (i < A.Chunks.size() && j < B.Chunks.size()) {
            if (A.Chunks[i].Index < B.Chunks[j].Index) {
                ++i;
            } else if (A.Chunks[i].Index > B.Chunks[j].Index) {
                ++j;
            } else {
                unsigned Base = A.Chunks[i].Index * BitsPerChunk;
                for (unsigned w = 0; w < WordsPerChunk; ++w)
                    appendWordBits(Base + w * 64, A.Chunks[i].Bits[w] & B.Chunks[j].Bits[w], Out);
                ++i;
                ++j;
            }
        }
    }
};

using LargeSparseBitVector = GCBitVector;

struct BBState {
    // Computed during local analysis; Defs/UpExposedUses/LiveIn/LiveOut are
    // later reused for safepoint-level liveness in ColorRoots.
    LargeSparseBitVector Defs;
    LargeSparseBitVector PhiOuts;
    LargeSparseBitVector UpExposedUses;
    LargeSparseBitVector LiveIn;
    LargeSparseBitVector LiveOut;
    // auto Safepoints = std::range(LastSafepoint, FirstSafepoint);
    bool HasSafepoint = false;
    // This lets us refine alloca tracking to avoid creating GC frames in
    // some simple functions that only have the initial safepoint.
    int FirstSafepoint = -1;
    int LastSafepoint = -1;
    int FirstSafepointAfterFirstDef = -1;
};

struct State {
    Function *const F;
    DominatorTree *DT;

    // The maximum assigned value number
    int MaxPtrNumber;
    // The maximum assigned safepoint number
    int MaxSafepointNumber;
    // Cache of numbers assigned to IR values. This includes caching of numbers
    // for derived values
    DenseMap<Value *, int> AllPtrNumbering;
    DenseMap<Value *, SmallVector<int, 0>> AllCompositeNumbering;
    // The reverse of the previous maps (indexed by 0..MaxPtrNumber)
    SmallVector<Value *, 0> ReversePtrNumbering;
    // Set of pointers live at at least one safepoint.
    LargeSparseBitVector EverLive;
    // The result of the local analysis (dense array indexed by BBNumbering)
    DenseMap<const BasicBlock *, unsigned> BBNumbering;
    SmallVector<BBState, 0> BBStates;

    unsigned getBBIndex(const BasicBlock *BB) const {
        auto It = BBNumbering.find(BB);
        assert(It != BBNumbering.end() && "BasicBlock not present in State::BBNumbering");
        return It->second;
    }
    BBState &getBBState(const BasicBlock *BB) {
        return BBStates[getBBIndex(BB)];
    }
    const BBState &getBBState(const BasicBlock *BB) const {
        return BBStates[getBBIndex(BB)];
    }

    // Refinement map. If all of the values are rooted
    // (-1 means an externally rooted value and -2 means a globally/permanently rooted value),
    // the key is already rooted (but not the other way around).
    // A value that can be refined to -2 never need any rooting or write barrier.
    // A value that can be refined to -1 don't need local root but still need write barrier.
    // At the end of `LocalScan` this map has a few properties
    // 1. Values are either < 0 or dominates the key
    // 2. Therefore this is a DAG
    DenseMap<int, SmallVector<int, 1>> Refinements;

    // GC preserves list. All safepoints dominated by the key, but not any
    // of its uses need to preserve the values in the bitvector.
    SmallVector<std::pair<Instruction *, LargeSparseBitVector>, 0> GCPreserves;

    // The assignment of numbers to safepoints. These have the same ordering as
    // LiveSets, LiveIfLiveOut, and CalleeRoots.
    SmallVector<Instruction*, 0> SafepointNumbering;

    // Safepoint number of instructions that can return twice. For now, all
    // values live at these instructions will get their own, dedicated GC frame
    // slots, because they have unobservable control flow, so we can't be sure
    // where they're actually live.
    SmallVector<int, 0> ReturnsTwice;

    // The set of values live at a particular safepoint
    SmallVector<LargeSparseBitVector, 0> LiveSets;
    // Those values that - if live out from our parent basic block - are live
    // at this safepoint.
    SmallVector<SmallVector<int, 0>> LiveIfLiveOut;
    // The set of values that are kept alive by the callee.
    SmallVector<SmallVector<int, 0>> CalleeRoots;
    // We don't bother doing liveness on Allocas that were not mem2reg'ed.
    // they just get directly sunk into the root array.
    // Assign GC frame slots in discovery order, independent of AllocaInst addresses.
    SmallMapVector<AllocaInst *, unsigned, 4> ArrayAllocas;
    DenseMap<AllocaInst *, AllocaInst *> ShadowAllocas;
    SmallVector<std::pair<StoreInst *, unsigned>, 0> TrackedStores;
    State(Function &F) : F(&F), DT(nullptr), MaxPtrNumber(-1), MaxSafepointNumber(-1) {
        unsigned NumBBs = F.size();
        BBStates.resize(NumBBs);
        BBNumbering.reserve(NumBBs);
        unsigned Idx = 0;
        for (const BasicBlock &BB : F)
            BBNumbering[&BB] = Idx++;
    }
};


struct LateLowerGCFrame:  private JuliaPassContext {
    function_ref<DominatorTree &()> GetDT;
    LateLowerGCFrame(function_ref<DominatorTree &()> GetDT) : GetDT(GetDT) {}

public:
    bool runOnFunction(Function &F, bool *CFGModified = nullptr);

private:
    Value *pgcstack;
    Function *smallAllocFunc;

    bool MaybeNoteDef(State &S, BBState &BBS, Value *Def,
                      SmallVector<int, 1> &&RefinedPtr = SmallVector<int, 1>());
    void NoteUse(State &S, BBState &BBS, Value *V, LargeSparseBitVector &Uses, Function &F);
    void NoteUse(State &S, BBState &BBS, Value *V, Function &F) {
        NoteUse(S, BBS, V, BBS.UpExposedUses, F);
    }

    void LiftPhi(State &S, PHINode *Phi);
    void LiftSelect(State &S, SelectInst *SI);
    void LiftExtractElement(State &S, ExtractElementInst *EEI);
    Value *MaybeExtractScalar(State &S, std::pair<Value*,int> ValExpr, Instruction *InsertBefore);
    SmallVector<Value*, 0> MaybeExtractVector(State &S, Value *BaseVec, Instruction *InsertBefore);
    Value *GetPtrForNumber(State &S, unsigned Num, Instruction *InsertBefore);

    int Number(State &S, Value *V);
    int NumberBase(State &S, Value *Base);
    SmallVector<int, 0> NumberAll(State &S, Value *V);
    SmallVector<int, 0> NumberAllBase(State &S, Value *Base);

    void NoteOperandUses(State &S, BBState &BBS, Instruction &UI);
    bool MaybeTrackStore(State &S, StoreInst *I);
    State LocalScan(Function &F);
    void ComputeLiveness(State &S);
    void ComputeLiveSets(State &S);
    std::pair<SmallVector<int, 0>, int> ColorRoots(State &S);
    void PlaceGCFrameStore(State &S, unsigned R, unsigned MinColorRoot, ArrayRef<int> Colors, Value *GCFrame, Instruction *InsertBefore);
    void PlaceGCFrameStores(State &S, unsigned MinColorRoot, ArrayRef<int> Colors, int PreAssignedColors, int MaxColor, Value *GCFrame);
    void PlaceGCFrameReset(unsigned Slot, unsigned Count, Value *GCFrame, Instruction *InsertBefore);
    void PlaceRootsAndUpdateCalls(ArrayRef<int> Colors, int PreAssignedColors, State &S, std::map<Value *, std::pair<int, int>>);
    void ElideFreshWriteBarriers(Function &F, State &S);
    void CleanupWriteBarriers(Function &F, State *S, const SmallVector<CallInst*, 0> &WriteBarriers, bool *CFGModified);
    bool CleanupIR(Function &F, State *S, bool *CFGModified);
    CallInst *EmitGCAllocBytes(IRBuilder<> &builder, CallInst *CI, Value *size, Value *tag);
    Value *LowerGCAllocMemory(CallInst *CI);
    SmallVector<int, 1> GetPHIRefinements(PHINode *phi, State &S);
    void FixUpRefinements(ArrayRef<int> PHINumbers, State &S);
};

// The final GC lowering pass. This pass lowers platform-agnostic GC
// intrinsics to platform-dependent instruction sequences. The
// intrinsics it targets are those produced by the late GC frame
// lowering pass.
//
// This pass targets typical back-ends for which the standard Julia
// runtime library is available. Atypical back-ends should supply
// their own lowering pass.

struct FinalLowerGC: private JuliaPassContext {
    bool runOnFunction(Function &F);

private:
    Function *queueRootFunc;
    Function *smallAllocFunc;
    Function *bigAllocFunc;
    Function *allocTypedFunc;
    // Reset-safe variants of the above, used for call sites that
    // CancellationLowering annotated with julia.reset_region metadata (they
    // may execute with a cancellation reset region published): these entry
    // points unpublish/republish the region themselves, so no per-site drop
    // is needed (see llvm-cancellation-lowering.cpp).
    Function *queueRootResetSafeFunc;
    Function *smallAllocResetSafeFunc;
    Function *bigAllocResetSafeFunc;
    Function *allocTypedResetSafeFunc;
    Value *pgcstack;
    Type *T_size;

    // Lowers a `julia.new_gc_frame` intrinsic.
    void lowerNewGCFrame(CallInst *target, Function &F);

    // Lowers a `julia.push_gc_frame` intrinsic.
    void lowerPushGCFrame(CallInst *target, Function &F);

    // Lowers a `julia.pop_gc_frame` intrinsic.
    void lowerPopGCFrame(CallInst *target, Function &F);

    // Lowers a `julia.get_gc_frame_slot` intrinsic.
    void lowerGetGCFrameSlot(CallInst *target, Function &F);

    // Lowers a `julia.gc_alloc_bytes` intrinsic.
    Value* lowerGCAllocBytes(CallInst *target, Function &F);

    // Lowers a `julia.queue_gc_root` intrinsic.
    void lowerQueueGCRoot(CallInst *target, Function &F);

    // Lowers a `julia.safepoint` intrinsic.
    void lowerSafepoint(CallInst *target, Function &F);

    // Lowers a write barrier intrinsic (`julia.object_write_barrier` or a
    // `julia.field_write_barrier.pN` variant).
    void lowerWriteBarrier(CallInst *target, Function &F);

    // Check if the pass should be run
    bool shouldRunFinalGC();
};

// These are used by LateLower and FinalLower

// Size of T is assumed to be `sizeof(void*)`
inline Value *EmitTagPtr(IRBuilder<> &builder, Type *T, Type *T_size, Value *V)
{
    assert(T == T_size || isa<PointerType>(T));
    return builder.CreateInBoundsGEP(T, V, ConstantInt::get(T_size, -1, true), V->getName() + ".tag_addr");
}

inline Value *EmitLoadTag(IRBuilder<> &builder, Type *T_size, Value *V, llvm::MDNode *tbaa_tag)
{
    auto addr = EmitTagPtr(builder, T_size, T_size, V);
    auto &M = *builder.GetInsertBlock()->getModule();
    LoadInst *load = builder.CreateAlignedLoad(T_size, addr, M.getDataLayout().getPointerABIAlignment(0), V->getName() + ".tag");
    load->setOrdering(AtomicOrdering::Unordered);
    // Mark as volatile to prevent optimizers from treating GC tag loads as constants
    // since GC mark bits can change during runtime (issue #59547)
    load->setVolatile(true);
    load->setMetadata(LLVMContext::MD_tbaa, tbaa_tag);
    MDBuilder MDB(load->getContext());
    auto *NullInt = ConstantInt::get(T_size, 0);
    // We can be sure that the tag is at least 16 (1<<4)
    // Hopefully this is enough to convince LLVM that the value is still not NULL
    // after masking off the tag bits
    auto *NonNullInt = ConstantInt::get(T_size, 16);
    load->setMetadata(LLVMContext::MD_range, MDB.createRange(NonNullInt, NullInt));
    return load;
}

#endif // LLVM_GC_PASSES_H
