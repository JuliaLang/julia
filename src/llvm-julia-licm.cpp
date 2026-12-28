// This file is a part of Julia. License is MIT: https://julialang.org/license

#include "llvm-version.h"
#include "passes.h"

#include <llvm/Analysis/LoopInfo.h>
#include <llvm/Analysis/LoopPass.h>
#include <llvm/Analysis/LoopIterator.h>
#include <llvm/Analysis/MemorySSA.h>
#include <llvm/Analysis/MemorySSAUpdater.h>
#include <llvm/Analysis/MustExecute.h>
#include <llvm/Analysis/OptimizationRemarkEmitter.h>
#include <llvm/Analysis/ValueTracking.h>
#include <llvm/Analysis/ScalarEvolution.h>
#include <llvm/ADT/Statistic.h>
#include <llvm/IR/Dominators.h>
#include <llvm/IR/PatternMatch.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Transforms/Utils/LoopUtils.h>

#include <optional>

#include "llvm-pass-helpers.h"
#include "julia.h"
#include "llvm-alloc-helpers.h"
#include "llvm-codegen-shared.h"

#define DEBUG_TYPE "julia-licm"

using namespace llvm;
using namespace llvm::PatternMatch;

STATISTIC(HoistedPreserveBegin, "Number of gc_preserve_begin instructions hoisted out of a loop");
STATISTIC(SunkPreserveEnd, "Number of gc_preserve_end instructions sunk out of a loop");
STATISTIC(ErasedPreserveEnd, "Number of gc_preserve_end instructions removed since no loop exit needs them");
STATISTIC(HoistedWriteBarrier, "Number of write barriers hoisted out of a loop");
STATISTIC(HoistedAllocation, "Number of allocations hoisted out of a loop");

/*
 * Julia LICM pass.
 * This takes care of some julia intrinsics that are safe to move around/out of loops but
 * can't be handled by LLVM's LICM. These intrinsics can be moved outside of
 * loop context as well but it is inside a loop where they matter the most.
 */

#ifndef __clang_gcanalyzer__
#define REMARK(remark) ORE.emit(remark)
#else
#define REMARK(remark) (void) 0;
#endif

namespace {

//Stolen and modified from LICM.cpp
static void eraseInstruction(Instruction &I,
                             MemorySSAUpdater &MSSAU) {
  if (MSSAU.getMemorySSA())
    MSSAU.removeMemoryAccess(&I);
  I.eraseFromParent();
}

//Stolen and modified from LICM.cpp
static void moveInstructionBefore(Instruction &I, Instruction &Dest,
                                  MemorySSAUpdater &MSSAU,
                                  ScalarEvolution *SE,
                                  MemorySSA::InsertionPlace Place = MemorySSA::BeforeTerminator) {
  I.moveBefore(Dest.getIterator());
  if (MSSAU.getMemorySSA())
    if (MemoryUseOrDef *OldMemAcc = cast_or_null<MemoryUseOrDef>(
            MSSAU.getMemorySSA()->getMemoryAccess(&I)))
      MSSAU.moveToPlace(OldMemAcc, Dest.getParent(), Place);
  if (SE)
    SE->forgetValue(&I);
}

static void createNewInstruction(Instruction *New, Instruction *Ref, MemorySSAUpdater &MSSAU,
                                 MemorySSA::InsertionPlace Point = MemorySSA::Beginning) {
  if (MSSAU.getMemorySSA() && MSSAU.getMemorySSA()->getMemoryAccess(Ref)) {
    // Create a new MemoryAccess and let MemorySSA set its defining access.
    MemoryAccess *NewMemAcc = MSSAU.createMemoryAccessInBB(
        New, nullptr, New->getParent(), Point);
    if (NewMemAcc) {
      if (auto *MemDef = dyn_cast<MemoryDef>(NewMemAcc))
        MSSAU.insertDef(MemDef, /*RenameUses=*/true);
      else {
        auto *MemUse = cast<MemoryUse>(NewMemAcc);
        MSSAU.insertUse(MemUse, /*RenameUses=*/true);
      }
    }
  }
}

//Stolen and modified to update SE from LoopInfo.cpp
static bool makeLoopInvariant(Loop *L, Value *V, bool &Changed, Instruction *InsertPt, MemorySSAUpdater &MSSAU, ScalarEvolution *SE);

static bool makeLoopInvariant(Loop *L, Instruction *I, bool &Changed, Instruction *InsertPt, MemorySSAUpdater &MSSAU, ScalarEvolution *SE) {
  // Test if the value is already loop-invariant.
  if (L->isLoopInvariant(I))
    return true;
  if (!isSafeToSpeculativelyExecute(I))
    return false;
  if (I->mayReadFromMemory())
    return false;
  // EH block instructions are immobile.
  if (I->isEHPad())
    return false;
  // Don't hoist instructions with loop-variant operands.
  for (Value *Operand : I->operands())
    if (!makeLoopInvariant(L, Operand, Changed, InsertPt, MSSAU, SE))
      return false;

  // Hoist.
  moveInstructionBefore(*I, *InsertPt, MSSAU, SE);

  // There is possibility of hoisting this instruction above some arbitrary
  // condition. Any metadata defined on it can be control dependent on this
  // condition. Conservatively strip it here so that we don't give any wrong
  // information to the optimizer.
  I->dropUnknownNonDebugMetadata();

  Changed = true;
  return true;
}

static bool makeLoopInvariant(Loop *L, Value *V, bool &Changed, Instruction *InsertPt, MemorySSAUpdater &MSSAU, ScalarEvolution *SE) {
  if (Instruction *I = dyn_cast<Instruction>(V))
    return makeLoopInvariant(L, I, Changed, InsertPt, MSSAU, SE);
  return true; // All non-instructions are loop-invariant.
}

// Check if an exception caught by the `setjmp` call `sj` may continue in the loop. It can't if
// the handler always leaves the loop, e.g. to rethrow the exception after a `finally`.
static bool continuesInLoop(Loop *L, CallInst *sj) {
    Value *cond;
    BasicBlock *true_bb, *false_bb;
    if (match(sj->getParent()->getTerminator(), m_Br(m_Value(cond), true_bb, false_bb))) {
        auto *cmp = dyn_cast<ICmpInst>(cond);
        if (cmp && cmp->isEquality() && cmp->getOperand(0) == sj && match(cmp->getOperand(1), m_Zero()))
            return L->contains(cmp->getPredicate() == ICmpInst::ICMP_EQ ? false_bb : true_bb);
    }
    return true;
}

#ifndef GC_BARRIER_SNAPSHOT
// Whether `V` is an object at `SQ.CxtI`: neither null nor undefined.
static bool isKnownObject(Value *V, const SimplifyQuery &SQ)
{
    // LLVM doesn't look through the `addrspacecast` of a constant object, nor can it use what
    // is known at `CxtI` for the inputs of a phi node, which may be from another iteration.
    bool nonnull = isKnownNonZero(V->stripPointerCasts(), SQ);
    SimplifyQuery anywhere(SQ.DL, SQ.DT, SQ.AC);
    SmallVector<Value*, 8> worklist{V};
    SmallPtrSet<Value*, 8> visited;
    while (!worklist.empty()) {
        Value *val = worklist.pop_back_val()->stripPointerCasts();
        if (!visited.insert(val).second)
            continue;
        if (auto phi = dyn_cast<PHINode>(val)) {
            append_range(worklist, phi->incoming_values());
            continue;
        }
        if (!nonnull && !isKnownNonZero(val, anywhere))
            return false;
        // An object that a call returns is defined, although it isn't marked `noundef`. LLVM
        // doesn't move such a call to where the program doesn't run it.
        if (auto call = dyn_cast<CallBase>(val)) {
            if (!call->hasFnAttr(Attribute::Speculatable))
                continue;
        }
        // LLVM may do that with a load, though, and it can then read anything. It drops the
        // `noundef` of the load in that case. But the slot of a constant always holds an object.
        if (auto load = dyn_cast<LoadInst>(val)) {
            auto slot = load->getPointerOperand()->stripInBoundsConstantOffsets();
            if (isa<GlobalVariable>(slot) && isConstGV(cast<GlobalVariable>(slot)))
                continue;
        }
        if (!isGuaranteedNotToBeUndefOrPoison(val, SQ.AC))
            return false;
    }
    return true;
}
#endif

struct JuliaLICM : public JuliaPassContext {
    function_ref<DominatorTree &()> GetDT;
    function_ref<LoopInfo &()> GetLI;
    function_ref<MemorySSA *()> GetMSSA;
    function_ref<ScalarEvolution *()> GetSE;
    function_ref<AssumptionCache *()> GetAC;
    JuliaLICM(function_ref<DominatorTree &()> GetDT,
              function_ref<LoopInfo &()> GetLI,
              function_ref<MemorySSA *()> GetMSSA,
              function_ref<ScalarEvolution *()> GetSE,
              function_ref<AssumptionCache *()> GetAC) :
                GetDT(GetDT),
                GetLI(GetLI),
                GetMSSA(GetMSSA),
                GetSE(GetSE),
                GetAC(GetAC) {}

#if !defined(GC_BARRIER_SNAPSHOT) && !defined(GC_BARRIER_FIELD_PRECISE)
    // Replace a field barrier with an object barrier in the preheader.
    CallInst *hoistAsObjectBarrier(CallInst *call, BasicBlock *preheader,
                                   MemorySSAUpdater &MSSAU)
    {
        assert(isFieldWriteBarrier(call->getCalledOperand()));
        object_write_barrier_func = getOrDeclare(jl_intrinsics::objectWriteBarrier);
        SmallVector<Value*, 4> args{call->getArgOperand(0)};
        for (Value *child : writeBarrierChildren(call))
            args.push_back(child);

        IRBuilder<> builder(preheader->getTerminator());
        builder.SetCurrentDebugLocation(call->getDebugLoc());
        auto *replacement = builder.CreateCall(object_write_barrier_func, args);
        if (auto *MD = call->getMetadata("julia.reset_region"))
            replacement->setMetadata("julia.reset_region", MD);
        createNewInstruction(replacement, call, MSSAU, MemorySSA::BeforeTerminator);
        eraseInstruction(*call, MSSAU);
        return replacement;
    }
#endif

    bool runOnLoop(Loop *L, OptimizationRemarkEmitter &ORE)
    {
        // Get the preheader block to move instructions into,
        // required to run this pass.
        BasicBlock *preheader = L->getLoopPreheader();
        if (!preheader)
            return false;
        BasicBlock *header = L->getHeader();
        const llvm::DataLayout &DL = header->getModule()->getDataLayout();
        initFunctions(*header->getModule());
        // Also require `gc_preserve_begin_func` whereas
        // `gc_preserve_end_func` is optional since the input to
        // `gc_preserve_end_func` must be from `gc_preserve_begin_func`.
        // We also hoist write barriers here, so we don't exit if a write barrier func exists
        if (!gc_preserve_begin_func && !object_write_barrier_func && !field_write_barrier_p11_func &&
            !field_write_barrier_p13_func && !alloc_obj_func) {
            LLVM_DEBUG(dbgs() << "No gc_preserve_begin_func or write barrier or alloc_obj_func found, skipping JuliaLICM\n");
            return false;
        }
        auto LI = &GetLI();
        auto DT = &GetDT();
        auto MSSA = GetMSSA();
        auto SE = GetSE();
        MemorySSAUpdater MSSAU(MSSA);

        // The block that each hoisted `gc_preserve_begin` was in, and the outermost loop it left
        SmallDenseMap<Instruction*, std::pair<BasicBlock*, Loop*>, 4> hoisted_begins;

        // Whether everything that can repeat in a loop is a loop with a known limit to its iterations.
        // Then LLVM can't find out later that the loop is never left.
        auto is_finite = [&] (Loop *outer) {
            SmallPtrSet<BasicBlock*, 8> visited;
            LoopBlocksRPO blocks(outer);
            blocks.perform(LI);
            for (BasicBlock *bb : blocks) {
                visited.insert(bb);
                for (BasicBlock *succ : successors(bb)) {
                    if (!visited.count(succ))
                        continue;
                    // In this order, every cycle has an edge back to a visited block. If that isn't the
                    // header of a loop around the edge, the cycle has several entries, and is not in `LI`.
                    Loop *loop = LI->getLoopFor(succ);
                    if (loop->getHeader() != succ || !loop->contains(bb) || !SE->getSmallConstantMaxTripCount(loop))
                        return false;
                }
            }
            return true;
        };

        // Lazily collect exit blocks; insertion points depend on the `end` and its `begin`.
        struct LoopExits {
            SmallVector<BasicBlock*, 8> blocks;
            bool finite;
        };
        SmallDenseMap<Loop*, LoopExits, 2> loop_exits;
        // Also return whether one of these points is always reached, unless a call in the loop throws.
        auto get_exit_pts = [&] (CallInst *end) {
            auto begin = cast<Instruction>(end->getArgOperand(0));
            auto begin_loop = LI->getLoopFor(begin->getParent());
            auto [begin_bb, left_loop] = hoisted_begins.lookup(begin);
            if (!left_loop) {
                begin_bb = begin->getParent();
                left_loop = L;
            }
            auto [it, inserted] = loop_exits.try_emplace(left_loop);
            LoopExits &exits = it->second;
            if (inserted) {
                left_loop->getUniqueExitBlocks(exits.blocks);
                exits.finite = is_finite(left_loop);
            }
            SmallVector<Instruction*, 8> exit_pts;
            for (BasicBlock *bb: exits.blocks) {
                // Keep the token inside its defining loop: LCSSA cannot insert
                // token PHIs, so later loop cloning can otherwise break dominance.
                // Omitting an end conservatively extends the preserve region.
                if (begin_loop && !begin_loop->contains(bb))
                    continue;
                // An exit that the `begin` dominated, but not the `end`, can leave the loop from
                // inside of the region, e.g. to throw an error, and then still needs the objects.
                // If LLVM has copied the `end`, an exit after the region may not be dominated by any
                // of the copies. Then this only extends the region.
                if (DT->dominates(begin_bb, bb) && !DT->dominates(end->getParent(), bb))
                    continue;
                exit_pts.push_back(&*bb->getFirstInsertionPt());
            }
            bool always_reached = exits.finite && exit_pts.size() == exits.blocks.size();
            return std::make_pair(exit_pts, always_reached);
        };

        // Lazily check if an exception that is thrown after leaving the loop may be caught in
        // it and continue there. The CFG has no edge for that.
        // A `julia.cancellation_point` returns twice too, but only while its reset region is
        // open. CancellationLowering closes the region before every store and every call that
        // may have effects, so the object can't have been changed or stored since it was opened.
        std::optional<bool> catches;
        auto may_reenter = [&] {
            if (!catches) {
                catches = llvm::any_of(L->blocks(), [&](BasicBlock *bb) {
                    return llvm::any_of(*bb, [&](Instruction &I) {
                        auto *CI = dyn_cast<CallInst>(&I);
                        return CI && CI->canReturnTwice() &&
                               CI->getCalledOperand() != cancel_point_func &&
                               continuesInLoop(L, CI);
                    });
                });
            }
            return *catches;
        };

        // Computed when it is first needed, and told of each call that leaves the loop.
        std::optional<ICFLoopSafetyInfo> safety_info;
        auto leaves_loop = [&] (Instruction *I) {
            if (safety_info)
                safety_info->removeInstruction(I);
        };

        bool changed = false;
        // Scan in the right order so that we'll hoist the `begin`
        // before we consider sinking `end`.
        LoopBlocksRPO worklist(L);
        worklist.perform(LI);
        for (auto *bb : worklist) {
            for (BasicBlock::iterator II = bb->begin(), E = bb->end(); II != E;) {
                auto call = dyn_cast<CallInst>(&*II++);
                if (!call)
                    continue;
                Value *callee = call->getCalledOperand();
                assert(callee != nullptr);
                // It is always legal to extend the preserve period, but not to
                // shorten it, so an `end` must not be moved to a loop exit that
                // is part of the region. Apart from that, we only need to make
                // sure it is legal to move/clone the calls.
                // If all the input arguments dominates the whole loop we can
                // hoist the `begin` and if a `begin` dominates the loop the
                // corresponding `end` can be moved to the loop exits.
                if (callee == gc_preserve_begin_func) {
                    auto canhoist = [&] (Loop *loop) {
                        // Check if all arguments are generated outside the loop
                        return llvm::all_of(call->args(), [&] (Use &U) {
                            auto origin = dyn_cast<Instruction>(U.get());
                            return !origin || DT->properlyDominates(origin->getParent(), loop->getHeader());
                        });
                    };
                    if (!canhoist(L))
                        continue;
                    // Hoist out of all enclosing loops at once. When the pass gets to them,
                    // the block that tells which of their exits are part of the region is lost.
                    Loop *left_loop = L;
                    while (Loop *parent = left_loop->getParentLoop()) {
                        if (!parent->getLoopPreheader() || !canhoist(parent))
                            break;
                        left_loop = parent;
                    }
                    ++HoistedPreserveBegin;
                    hoisted_begins[call] = {call->getParent(), left_loop};
                    leaves_loop(call);
                    moveInstructionBefore(*call, *left_loop->getLoopPreheader()->getTerminator(), MSSAU, SE);
                    LLVM_DEBUG(dbgs() << "Hoisted gc_preserve_begin: " << *call << "\n");
                    REMARK([&](){
                        return OptimizationRemark(DEBUG_TYPE, "Hoisted", call)
                            << "hoisting preserve begin " << ore::NV("PreserveBegin", call);
                    });
                    changed = true;
                }
                else if (callee == gc_preserve_end_func) {
                    auto begin = cast<Instruction>(call->getArgOperand(0));
                    if (!DT->properlyDominates(begin->getParent(), header))
                        continue;
                    changed = true;
                    leaves_loop(call);
                    auto [exit_pts, always_reached] = get_exit_pts(call);
                    // The loop exits may not need an `end`, or LLVM may find out later that those with
                    // one are never taken. Once no other block uses its token, LLVM could copy the
                    // `begin` into several blocks in front of the loop, e.g. by jump threading. These
                    // can't all dominate the loop, but late GC lowering only preserves the objects of
                    // those that do.
                    // If an `end` is always reached unless a call throws, LLVM keeps it, and can only copy the
                    // `begin` together with it. Then leave out the mark, since it keeps LLVM from unrolling or
                    // unswitching a loop around this one.
                    if (!always_reached)
                        cast<CallInst>(begin)->setCannotDuplicate();
                    if (exit_pts.empty()) {
                        ++ErasedPreserveEnd;
                        eraseInstruction(*call, MSSAU);
                        continue;
                    }
                    ++SunkPreserveEnd;
                    moveInstructionBefore(*call, *exit_pts[0], MSSAU, SE, MemorySSA::Beginning);
                    LLVM_DEBUG(dbgs() << "Sunk gc_preserve_end: " << *call << "\n");
                    REMARK([&](){
                        return OptimizationRemark(DEBUG_TYPE, "Sunk", call)
                            << "sinking preserve end " << ore::NV("PreserveEnd", call);
                    });
                    for (unsigned i = 1; i < exit_pts.size(); i++) {
                        // Clone exit
                        auto CI = CallInst::Create(call, {}, exit_pts[i]->getIterator());
                        createNewInstruction(CI, call, MSSAU);
                        LLVM_DEBUG(dbgs() << "Cloned and sunk gc_preserve_end: " << *CI << "\n");
                        REMARK([&](){
                            return OptimizationRemark(DEBUG_TYPE, "Sunk", call)
                                << "cloning and sinking preserve end" << ore::NV("PreserveEnd", call);
                        });
                    }
                }
                else if (isWriteBarrierFunc(callee)) {
                    // Loop stores keep invariant new values live across safepoints, allowing
                    // generational barrier hoisting. Snapshotting barriers must be notified
                    // of the store though, so the hoisted liveness is insufficient (we would
                    // have to also ensure we do not hoist across any safepoint).
#ifndef GC_BARRIER_SNAPSHOT
                    auto make_invariant = [&](Value *value) {
                        return makeLoopInvariant(L, value, changed,
                                                 preheader->getTerminator(), MSSAU, SE);
                    };
                    // Make the parent and new values available in the preheader,
                    // hoisting their computations where safe.
                    if (!make_invariant(call->getArgOperand(0)) ||
                        !llvm::all_of(writeBarrierChildren(call), make_invariant)) {
                        LLVM_DEBUG(dbgs() << "Failed to hoist write barrier: " << *call << "\n");
                        continue;
                    }
                    // The barrier reads the tags of the parent and the new values. If the
                    // store may never run, they can be null or undefined. But the barrier
                    // skips a new value that is the constant null.
                    SimplifyQuery SQ(DL, DT, GetAC(), preheader->getTerminator());
                    auto is_object = [&](Value *value) { return isKnownObject(value, SQ); };
                    auto is_sure_to_run = [&](Instruction *I) {
                        if (!safety_info) {
                            safety_info.emplace();
                            safety_info->computeLoopSafetyInfo(L);
                        }
                        return safety_info->isGuaranteedToExecute(*I, DT, L);
                    };
                    auto is_object_or_skipped = [&](Value *value) {
                        return isa<ConstantPointerNull>(value->stripPointerCasts()) || is_object(value);
                    };
                    if ((!is_object(call->getArgOperand(0)) ||
                         !llvm::all_of(writeBarrierChildren(call), is_object_or_skipped)) &&
                        !is_sure_to_run(call)) {
                        LLVM_DEBUG(dbgs() << "Not hoisting write barrier that may not run: " << *call << "\n");
                        continue;
                    }
                    // Retaining a field barrier also requires its slot addresses.
                    bool slots_invariant = true;
                    if (isFieldWriteBarrier(callee)) {
                        for (unsigned i = field_wb_slot_arg; i < call->arg_size(); i += 2)
                            slots_invariant &= make_invariant(call->getArgOperand(i));
                    }
                    if (slots_invariant) {
                        leaves_loop(call);
                        moveInstructionBefore(*call, *preheader->getTerminator(), MSSAU, SE);
                    }
                    else {
#ifdef GC_BARRIER_FIELD_PRECISE
                        // For a field-precise GC, we assume that demotion to an object barrier
                        // is too imprecise / costly to be worth hoisting.
                        continue;
#else
                        leaves_loop(call);
                        call = hoistAsObjectBarrier(call, preheader, MSSAU);
#endif
                    }
                    ++HoistedWriteBarrier;
                    changed = true;
                    REMARK([&](){
                        return OptimizationRemark(DEBUG_TYPE, "Hoist", call)
                            << "hoisting write barrier " << ore::NV("GC Write Barrier", call);
                    });
#endif
                }
                else if (callee == alloc_obj_func) {
                    bool valid = true;
                    for (std::size_t i = 0; i < call->arg_size(); i++) {
                        if (!makeLoopInvariant(L, call->getArgOperand(i), changed,
                            preheader->getTerminator(), MSSAU, SE)) {
                            valid = false;
                            LLVM_DEBUG(dbgs() << "Failed to hoist alloc_obj argument: " << *call->getArgOperand(i) << "\n");
                            break;
                        }
                    }
                    if (!valid) {
                        LLVM_DEBUG(dbgs() << "Failed to hoist alloc_obj: " << *call << "\n");
                        continue;
                    }
                    LLVM_DEBUG(dbgs() << "Running escape analysis for " << *call << "\n");
                    jl_alloc::AllocUseInfo use_info;
                    jl_alloc::CheckInst::Stack check_stack;
                    jl_alloc::EscapeAnalysisRequiredArgs required{use_info, check_stack, *this, DL};
                    jl_alloc::runEscapeAnalysis(call, required, jl_alloc::EscapeAnalysisOptionalArgs().with_valid_loop(L).with_optimization_remark_emitter(&ORE));
                    REMARK([&](){
                        std::string suse_info;
                        llvm::raw_string_ostream osuse_info(suse_info);
                        use_info.dump(osuse_info);
                        return OptimizationRemarkAnalysis(DEBUG_TYPE, "EscapeAnalysis", call) << "escape analysis for " << ore::NV("GC Allocation", call) << "\n" << ore::NV("UseInfo", osuse_info.str());
                    });
                    if (use_info.escaped) {
                        REMARK([&](){
                            return OptimizationRemarkMissed(DEBUG_TYPE, "Escape", call)
                                << "not hoisting gc allocation " << ore::NV("GC Allocation", call)
                                << " because it may escape";
                        });
                        continue;
                    }
                    if (use_info.addrescaped) {
                        REMARK([&](){
                            return OptimizationRemarkMissed(DEBUG_TYPE, "Escape", call)
                                << "not hoisting gc allocation " << ore::NV("GC Allocation", call)
                                << " because its address may escape";
                        });
                        continue;
                    }
                    if (use_info.refstore) {
                        // We need to add write barriers to any stores
                        // that may start crossing generations
                        REMARK([&](){
                            return OptimizationRemarkMissed(DEBUG_TYPE, "Escape", call)
                                << "not hoisting gc allocation " << ore::NV("GC Allocation", call)
                                << " because it may have an object stored to it";
                        });
                        continue;
                    }
                    if (use_info.usedoutside && may_reenter()) {
                        // An exception thrown after the loop can start the next iteration,
                        // which must not get the object that was used after the loop
                        REMARK([&](){
                            return OptimizationRemarkMissed(DEBUG_TYPE, "Escape", call)
                                << "not hoisting gc allocation " << ore::NV("GC Allocation", call)
                                << " because an exception may continue in the loop after its use outside";
                        });
                        continue;
                    }
                    REMARK([&](){
                        return OptimizationRemark(DEBUG_TYPE, "Hoist", call)
                            << "hoisting gc allocation " << ore::NV("GC Allocation", call);
                    });
                    ++HoistedAllocation;
                    leaves_loop(call);
                    moveInstructionBefore(*call, *preheader->getTerminator(), MSSAU, SE);
                    IRBuilder<> builder(preheader->getTerminator());
                    builder.SetCurrentDebugLocation(call->getDebugLoc());
                    // Note that this alignment is assuming the GC allocates at least pointer-aligned memory
                    auto align = Align(DL.getPointerSize(0));
                    auto clear_obj = builder.CreateMemSet(call, ConstantInt::get(Type::getInt8Ty(call->getContext()), 0), call->getArgOperand(1), align);
                    if (MSSAU.getMemorySSA()) {
                        auto clear_mdef = MSSAU.createMemoryAccessInBB(clear_obj, nullptr, clear_obj->getParent(), MemorySSA::BeforeTerminator);
                        MSSAU.insertDef(cast<MemoryDef>(clear_mdef), true);
                    }
                    changed = true;
                }
            }
        }
        if (changed && SE) {
            SE->forgetLoopDispositions();
        }
#ifdef JL_VERIFY_PASSES
        assert(!verifyLLVMIR(*L));
#endif
        return changed;
    }
};

} //namespace

PreservedAnalyses JuliaLICMPass::run(Loop &L, LoopAnalysisManager &AM,
                          LoopStandardAnalysisResults &AR, LPMUpdater &U)
{
    OptimizationRemarkEmitter ORE(L.getHeader()->getParent());
    auto GetDT = [&AR]() -> DominatorTree & {
        return AR.DT;
    };
    auto GetLI = [&AR]() -> LoopInfo & {
        return AR.LI;
    };
    auto GetMSSA = [&AR]() {
        return AR.MSSA;
    };
    auto GetSE = [&AR]() {
        return &AR.SE;
    };
    auto GetAC = [&AR]() {
        return &AR.AC;
    };
    auto juliaLICM = JuliaLICM(GetDT, GetLI, GetMSSA, GetSE, GetAC);
    if (juliaLICM.runOnLoop(&L, ORE)) {
#ifdef JL_DEBUG_BUILD
        if (AR.MSSA)
            AR.MSSA->verifyMemorySSA();
#endif
        auto preserved = getLoopPassPreservedAnalyses();
        preserved.preserveSet<CFGAnalyses>();
        preserved.preserve<MemorySSAAnalysis>();
        return preserved;
    }
    return PreservedAnalyses::all();
}
