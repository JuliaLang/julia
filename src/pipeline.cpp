// This file is a part of Julia. License is MIT: https://julialang.org/license

#include <llvm-version.h>
#include "platform.h"

//We don't care about uninitialized variables in LLVM; that's LLVM's problem
#ifdef _COMPILER_GCC_
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wmaybe-uninitialized"
#endif

// analysis passes
#include <llvm/Analysis/Passes.h>
#include <llvm/Support/CommandLine.h>
#include <llvm/Analysis/BasicAliasAnalysis.h>
#include <llvm/Analysis/TargetTransformInfo.h>
#include <llvm/Analysis/TypeBasedAliasAnalysis.h>
#include <llvm/Analysis/ValueTracking.h>
#include <llvm/Analysis/MemorySSA.h>
#include <llvm/Analysis/ScopedNoAliasAA.h>
#include <llvm/Analysis/LoopInfo.h>
#include <llvm/Analysis/LazyCallGraph.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/InstIterator.h>
#include <llvm/IR/PassManager.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Passes/PassBuilder.h>
#  include <llvm/Plugins/PassPlugin.h>

// NewPM needs to manually include all the pass headers
#include <llvm/Transforms/AggressiveInstCombine/AggressiveInstCombine.h>
#include <llvm/Transforms/IPO/AlwaysInliner.h>
#include <llvm/Transforms/IPO/Annotation2Metadata.h>
#include <llvm/Transforms/IPO/ConstantMerge.h>
#include <llvm/Transforms/IPO/ForceFunctionAttrs.h>
#include <llvm/Transforms/IPO/Inliner.h>
#include <llvm/Transforms/IPO/GlobalDCE.h>
#include <llvm/Transforms/IPO/GlobalOpt.h>
#include <llvm/Transforms/IPO/StripDeadPrototypes.h>
#include <llvm/Transforms/InstCombine/InstCombine.h>
#include <llvm/Transforms/Instrumentation/AddressSanitizer.h>
#include <llvm/Transforms/Instrumentation/InstrProfiling.h>
#include <llvm/Transforms/Instrumentation/PGOInstrumentation.h>
#include <llvm/Support/VirtualFileSystem.h>
#include <llvm/Transforms/Instrumentation/MemorySanitizer.h>
#include <llvm/Transforms/Instrumentation/ThreadSanitizer.h>
#include <llvm/Transforms/Scalar/ADCE.h>
#include <llvm/Transforms/Scalar/AnnotationRemarks.h>
#include <llvm/Transforms/Scalar/BDCE.h>
#include "llvm/Transforms/Scalar/ConstraintElimination.h"
#include <llvm/Transforms/Scalar/CorrelatedValuePropagation.h>
#include <llvm/Transforms/Scalar/DCE.h>
#include <llvm/Transforms/Scalar/DeadStoreElimination.h>
#include <llvm/Transforms/Scalar/DivRemPairs.h>
#include <llvm/Transforms/Scalar/EarlyCSE.h>
#include <llvm/Transforms/Scalar/Float2Int.h>
#include <llvm/Transforms/Scalar/GVN.h>
#include <llvm/Transforms/Scalar/IndVarSimplify.h>
#include <llvm/Transforms/Scalar/InductiveRangeCheckElimination.h>
#include <llvm/Transforms/Scalar/InferAlignment.h>
#include <llvm/Transforms/Scalar/InstSimplifyPass.h>
#include <llvm/Transforms/Scalar/JumpThreading.h>
#include <llvm/Transforms/Scalar/LICM.h>
#include <llvm/Transforms/Scalar/LoopDeletion.h>
#include <llvm/Transforms/Scalar/LoopDistribute.h>
#include <llvm/Transforms/Scalar/LoopIdiomRecognize.h>
#include <llvm/Transforms/Scalar/LoopInstSimplify.h>
#include <llvm/Transforms/Scalar/LoopLoadElimination.h>
#include <llvm/Transforms/Scalar/LoopRotation.h>
#include <llvm/Transforms/Scalar/LoopSimplifyCFG.h>
#include <llvm/Transforms/Scalar/LoopUnrollPass.h>
#include <llvm/Transforms/Scalar/LowerConstantIntrinsics.h>
#include <llvm/Transforms/Scalar/LowerExpectIntrinsic.h>
#include <llvm/Transforms/Scalar/MemCpyOptimizer.h>
#include <llvm/Transforms/Scalar/MergedLoadStoreMotion.h>
#include <llvm/Transforms/Scalar/Reassociate.h>
#include <llvm/Transforms/Scalar/SCCP.h>
#include <llvm/Transforms/Scalar/SROA.h>
#include <llvm/Transforms/Scalar/SimpleLoopUnswitch.h>
#include <llvm/Transforms/Scalar/SimplifyCFG.h>
#include <llvm/Transforms/Scalar/WarnMissedTransforms.h>
#include <llvm/Transforms/Utils/InjectTLIMappings.h>
#include <llvm/Transforms/Utils/Mem2Reg.h>
#include <llvm/Transforms/Utils/RelLookupTableConverter.h>
#include <llvm/Transforms/Utils/ModuleUtils.h>
#include <llvm/Transforms/Utils/SimplifyCFGOptions.h>
#include <llvm/Transforms/Vectorize/LoopVectorize.h>
#include <llvm/Transforms/Vectorize/SLPVectorizer.h>
#include <llvm/Transforms/Vectorize/VectorCombine.h>
#ifdef _COMPILER_GCC_
#pragma GCC diagnostic pop
#endif

#include <llvm/Target/TargetMachine.h>

#include "julia.h"
#include "julia_internal.h"
#include "jitlayers.h"
#include "julia_assert.h"
#include "passes.h"

#ifdef USE_TRACY
#include "tracy/TracyC.h"
#endif

using namespace llvm;

namespace {
    static unsigned getSpeedupLevel(OptimizationLevel O) JL_NOTSAFEPOINT {
        return static_cast<unsigned>(O);
    }

    //Shamelessly stolen from Clang's approach to sanitizers
    //TODO do we want to enable other sanitizers?
    static void addSanitizerPasses(ModulePassManager &MPM, OptimizationLevel O, const OptimizationOptions &options) JL_NOTSAFEPOINT {
        // Coverage sanitizer
        // if (CodeGenOpts.hasSanitizeCoverage()) {
        //   auto SancovOpts = getSancovOptsFromCGOpts(CodeGenOpts);
        //   MPM.addPass(ModuleSanitizerCoveragePass(
        //       SancovOpts, CodeGenOpts.SanitizeCoverageAllowlistFiles,
        //       CodeGenOpts.SanitizeCoverageIgnorelistFiles));
        // }

        if (options.sanitize_memory) {
            auto MSanPass = [&](/*SanitizerMask Mask, */bool CompileKernel) JL_NOTSAFEPOINT {
                // if (LangOpts.Sanitize.has(Mask)) {
                // bool Recover = CodeGenOpts.SanitizeRecover.has(Mask);

                // As for clang's `-fsanitize-memory-track-origins`
                int TrackOrigins = options.sanitize_memory_origins ? 2 : 0;
                // The equivalent of clang's `-fsanitize-memory-param-retval`, which is its
                // default. It must match the C code that we call and that calls us, as must
                // codegen's use of `noundef` (see `is_c_noundef`).
                bool EagerChecks = true;
                MPM.addPass(MemorySanitizerPass(MemorySanitizerOptions(
                    TrackOrigins, /*Recover*/false, CompileKernel, EagerChecks)));
                FunctionPassManager FPM;
                if (O != OptimizationLevel::O0) {
                    // MemorySanitizer inserts complex instrumentation that mostly
                    // follows the logic of the original code, but operates on
                    // "shadow" values. It can benefit from re-running some
                    // general purpose optimization passes.
                    FPM.addPass(EarlyCSEPass());
                    // TODO: Consider add more passes like in
                    // addGeneralOptsForMemorySanitizer. EarlyCSEPass makes visible
                    // difference on size. It's not clear if the rest is still
                    // useful. InstCombinePass breaks
                    // compiler-rt/test/msan/select_origin.cpp.
                }
                MPM.addPass(createModuleToFunctionPassAdaptor(std::move(FPM)));
                // }
            };
            MSanPass(/*SanitizerKind::Memory, */false);
            // MSanPass(SanitizerKind::KernelMemory, true);
        }

        if (options.sanitize_thread) {
            MPM.addPass(ModuleThreadSanitizerPass());
            MPM.addPass(createModuleToFunctionPassAdaptor(ThreadSanitizerPass()));
        }

        if (options.sanitize_address) {
            auto ASanPass = [&](/*SanitizerMask Mask, */bool CompileKernel) JL_NOTSAFEPOINT {
                //   if (LangOpts.Sanitize.has(Mask)) {
                // bool UseGlobalGC = asanUseGlobalsGC(TargetTriple, CodeGenOpts);
                // bool UseOdrIndicator = CodeGenOpts.SanitizeAddressUseOdrIndicator;
                // llvm::AsanDtorKind DestructorKind =
                //     CodeGenOpts.getSanitizeAddressDtor();
                // AddressSanitizerOptions Opts;
                // Opts.CompileKernel = CompileKernel;
                // Opts.Recover = CodeGenOpts.SanitizeRecover.has(Mask);
                // Opts.UseAfterScope = CodeGenOpts.SanitizeAddressUseAfterScope;
                // Opts.UseAfterReturn = CodeGenOpts.getSanitizeAddressUseAfterReturn();
                // MPM.addPass(RequireAnalysisPass<ASanGlobalsMetadataAnalysis, Module>());
#if defined(_OS_DARWIN_) && defined(_CPU_AARCH64_)
                // ASAN global registration can exceed JITLink's PAGE21 relocation
                // range on Darwin ARM64. Keep stack and heap instrumentation.
                MPM.addPass(AddressSanitizerPass(AddressSanitizerOptions(), true, false,
                                                 AsanDtorKind::None, AsanCtorKind::None));
#else
                MPM.addPass(AddressSanitizerPass(AddressSanitizerOptions(), true, false));
#endif
                //   }
            };
            ASanPass(/*SanitizerKind::Address, */false);
            // ASanPass(SanitizerKind::KernelAddress, true);
        }

        // auto HWASanPass = [&](SanitizerMask Mask, bool CompileKernel) {
        //   if (LangOpts.Sanitize.has(Mask)) {
        //     bool Recover = CodeGenOpts.SanitizeRecover.has(Mask);
        //     MPM.addPass(HWAddressSanitizerPass(
        //         {CompileKernel, Recover,
        //          /*DisableOptimization=*/CodeGenOpts.OptimizationLevel == 0}));
        //   }
        // };
        // HWASanPass(/*SanitizerKind::HWAddress, */false);
        // // HWASanPass(SanitizerKind::KernelHWAddress, true);

        // if (LangOpts.Sanitize.has(SanitizerKind::DataFlow)) {
        //   MPM.addPass(DataFlowSanitizerPass(LangOpts.NoSanitizeFiles));
        // }
    }

#ifdef JL_VERIFY_PASSES
    static inline void addVerificationPasses(ModulePassManager &MPM, bool llvm_only) JL_NOTSAFEPOINT {
        if (!llvm_only){
            MPM.addPass(llvm::createModuleToFunctionPassAdaptor(GCInvariantVerifierPass(true)));
        }
        MPM.addPass(VerifierPass());
    }
#endif

    auto basicSimplifyCFGOptions() JL_NOTSAFEPOINT {
        return SimplifyCFGOptions()
            .convertSwitchRangeToICmp(true)
            .convertSwitchToLookupTable(true)
            .forwardSwitchCondToPhi(true);
    }

    auto aggressiveSimplifyCFGOptions() JL_NOTSAFEPOINT {
        return SimplifyCFGOptions()
            .convertSwitchRangeToICmp(true)
            .convertSwitchToLookupTable(true)
            .forwardSwitchCondToPhi(true)
            .needCanonicalLoops(false)
            .hoistCommonInsts(true)
            .sinkCommonInsts(true)
            ;
    }

// At any given time exactly one of each pair of overloads is strictly unused
#ifdef _COMPILER_GCC_
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wunused-function"
#endif

#ifdef _COMPILER_CLANG_
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wunused-function"
#endif

    // Version check for our patch to allow invoking pipeline callbacks
    // won't work if built with our LLVM but linked with system LLVM
    template<typename PB> std::true_type hasInvokeCallbacks_helper(decltype(&PB::invokePipelineStartEPCallbacks)) JL_NOTSAFEPOINT;
    std::false_type hasInvokeCallbacks_helper(...) JL_NOTSAFEPOINT;

    // static constexpr bool hasInvokeCallbacks = decltype(hasInvokeCallbacks_helper<PassBuilder>(nullptr))::value;

    //If PB is a nullptr, don't invoke anything (this happens when running julia from opt)
    template<typename PB_t>
    std::enable_if_t<decltype(hasInvokeCallbacks_helper<PB_t>(nullptr))::value, void> invokePipelineStartCallbacks(ModulePassManager &MPM, PB_t *PB, OptimizationLevel O) JL_NOTSAFEPOINT {
        static_assert(std::is_same<PassBuilder, PB_t>::value, "Expected PassBuilder as second argument!");
        if (!PB) return;
        PB->invokePipelineStartEPCallbacks(MPM, O);
    }
    template<typename PB_t>
    std::enable_if_t<decltype(hasInvokeCallbacks_helper<PB_t>(nullptr))::value, void> invokePeepholeEPCallbacks(FunctionPassManager &FPM, PB_t *PB, OptimizationLevel O) JL_NOTSAFEPOINT {
        static_assert(std::is_same<PassBuilder, PB_t>::value, "Expected PassBuilder as second argument!");
        if (!PB) return;
        PB->invokePeepholeEPCallbacks(FPM, O);
    }
    template<typename PB_t>
    std::enable_if_t<decltype(hasInvokeCallbacks_helper<PB_t>(nullptr))::value, void> invokeEarlySimplificationCallbacks(ModulePassManager &MPM, PB_t *PB, OptimizationLevel O) JL_NOTSAFEPOINT {
        static_assert(std::is_same<PassBuilder, PB_t>::value, "Expected PassBuilder as second argument!");
        if (!PB) return;
        PB->invokePipelineEarlySimplificationEPCallbacks(MPM, O, ThinOrFullLTOPhase::None);
    }
    template<typename PB_t>
    std::enable_if_t<decltype(hasInvokeCallbacks_helper<PB_t>(nullptr))::value, void> invokeCGSCCCallbacks(CGSCCPassManager &CGPM, PB_t *PB, OptimizationLevel O) JL_NOTSAFEPOINT {
        static_assert(std::is_same<PassBuilder, PB_t>::value, "Expected PassBuilder as second argument!");
        if (!PB) return;
        PB->invokeCGSCCOptimizerLateEPCallbacks(CGPM, O);
    }
    template<typename PB_t>
    std::enable_if_t<decltype(hasInvokeCallbacks_helper<PB_t>(nullptr))::value, void> invokeOptimizerEarlyCallbacks(ModulePassManager &MPM, PB_t *PB, OptimizationLevel O) JL_NOTSAFEPOINT {
        static_assert(std::is_same<PassBuilder, PB_t>::value, "Expected PassBuilder as second argument!");
        if (!PB) return;
        PB->invokeOptimizerEarlyEPCallbacks(MPM, O, ThinOrFullLTOPhase::None);
    }
    template<typename PB_t>
    std::enable_if_t<decltype(hasInvokeCallbacks_helper<PB_t>(nullptr))::value, void> invokeLateLoopOptimizationCallbacks(LoopPassManager &LPM, PB_t *PB, OptimizationLevel O) JL_NOTSAFEPOINT {
        static_assert(std::is_same<PassBuilder, PB_t>::value, "Expected PassBuilder as second argument!");
        if (!PB) return;
        PB->invokeLateLoopOptimizationsEPCallbacks(LPM, O);
    }
    template<typename PB_t>
    std::enable_if_t<decltype(hasInvokeCallbacks_helper<PB_t>(nullptr))::value, void> invokeLoopOptimizerEndCallbacks(LoopPassManager &LPM, PB_t *PB, OptimizationLevel O) JL_NOTSAFEPOINT {
        static_assert(std::is_same<PassBuilder, PB_t>::value, "Expected PassBuilder as second argument!");
        if (!PB) return;
        PB->invokeLoopOptimizerEndEPCallbacks(LPM, O);
    }
    template<typename PB_t>
    std::enable_if_t<decltype(hasInvokeCallbacks_helper<PB_t>(nullptr))::value, void> invokeScalarOptimizerCallbacks(FunctionPassManager &FPM, PB_t *PB, OptimizationLevel O) JL_NOTSAFEPOINT {
        static_assert(std::is_same<PassBuilder, PB_t>::value, "Expected PassBuilder as second argument!");
        if (!PB) return;
        PB->invokeScalarOptimizerLateEPCallbacks(FPM, O);
    }
    template<typename PB_t>
    std::enable_if_t<decltype(hasInvokeCallbacks_helper<PB_t>(nullptr))::value, void> invokeVectorizerCallbacks(FunctionPassManager &FPM, PB_t *PB, OptimizationLevel O) JL_NOTSAFEPOINT {
        static_assert(std::is_same<PassBuilder, PB_t>::value, "Expected PassBuilder as second argument!");
        if (!PB) return;
        PB->invokeVectorizerStartEPCallbacks(FPM, O);
    }
    template<typename PB_t>
    std::enable_if_t<decltype(hasInvokeCallbacks_helper<PB_t>(nullptr))::value, void> invokeOptimizerLastCallbacks(ModulePassManager &MPM, PB_t *PB, OptimizationLevel O) JL_NOTSAFEPOINT {
        static_assert(std::is_same<PassBuilder, PB_t>::value, "Expected PassBuilder as second argument!");
        if (!PB) return;
        PB->invokeOptimizerLastEPCallbacks(MPM, O, ThinOrFullLTOPhase::None);
    }

    // Fallbacks
    void invokePipelineStartCallbacks(...) {}
    void invokePeepholeEPCallbacks(...) {}
    void invokeEarlySimplificationCallbacks(...) {}
    void invokeCGSCCCallbacks(...) {}
    void invokeOptimizerEarlyCallbacks(...) {}
    void invokeLateLoopOptimizationCallbacks(...) {}
    void invokeLoopOptimizerEndCallbacks(...) {}
    void invokeScalarOptimizerCallbacks(...) {}
    void invokeVectorizerCallbacks(...) {}
    void invokeOptimizerLastCallbacks(...) {}

#ifdef _COMPILER_CLANG_
#pragma clang diagnostic pop
#endif

#ifdef _COMPILER_GCC_
#pragma GCC diagnostic pop
#endif
}

//The actual pipelines
//TODO Things we might want to consider:
//* For vectorization
//? loop unroll/jam after loop vectorization
//? optimization remarks pass
//? cse/cvp/instcombine/bdce/sccp/licm/unswitch after loop vectorization (
// cleanup as much as possible before trying to slp vectorize)
//* For optimization
//? loop sink pass
//? hot-cold splitting pass

#define JULIA_PASS(ADD_PASS) if (!options.llvm_only) { ADD_PASS; } else do { } while (0)

static void buildEarlySimplificationPipeline(ModulePassManager &MPM, PassBuilder *PB, OptimizationLevel O, const OptimizationOptions &options) JL_NOTSAFEPOINT {
    MPM.addPass(BeforeEarlySimplificationMarkerPass());
#ifdef JL_VERIFY_PASSES
    addVerificationPasses(MPM, options.llvm_only);
#endif
    if (options.enable_early_simplifications) {
      // Place after verification in case we want to force it anyways
      MPM.addPass(ForceFunctionAttrsPass());
      invokePipelineStartCallbacks(MPM, PB, O);
      MPM.addPass(Annotation2MetadataPass());
      MPM.addPass(ConstantMergePass());
      {
          FunctionPassManager FPM;
          FPM.addPass(LowerExpectIntrinsicPass());
          if (getSpeedupLevel(O) >= 2) {
              JULIA_PASS(FPM.addPass(PropagateJuliaAddrspacesPass()));
          }
          // DCE must come before simplifycfg
          // codegen can generate unused statements when generating builtin calls,
          // and those dead statements can alter how simplifycfg optimizes the CFG
          FPM.addPass(DCEPass());
          FPM.addPass(SimplifyCFGPass(basicSimplifyCFGOptions()));
          if (getSpeedupLevel(O) >= 1) {
              FPM.addPass(SROAPass(SROAOptions::ModifyCFG));
              FPM.addPass(EarlyCSEPass());
          }
          MPM.addPass(createModuleToFunctionPassAdaptor(std::move(FPM)));
          if (getSpeedupLevel(O) >= 1) {
            FunctionPassManager GlobalFPM;
            MPM.addPass(GlobalOptPass());
            GlobalFPM.addPass(PromotePass());
            GlobalFPM.addPass(InstCombinePass());
            MPM.addPass(createModuleToFunctionPassAdaptor(std::move(GlobalFPM)));
        }
      }
      invokeEarlySimplificationCallbacks(MPM, PB, O);
    }
    MPM.addPass(AfterEarlySimplificationMarkerPass());
}

static void buildEarlyOptimizerPipeline(ModulePassManager &MPM, PassBuilder *PB, OptimizationLevel O, const OptimizationOptions &options, const TargetMachine *TM) JL_NOTSAFEPOINT {
    MPM.addPass(BeforeEarlyOptimizationMarkerPass());
    if (options.enable_early_optimizations) {
      invokeOptimizerEarlyCallbacks(MPM, PB, O);
      {
          CGSCCPassManager CGPM;
          invokeCGSCCCallbacks(CGPM, PB, O);
          FunctionPassManager FPM;
          if (getSpeedupLevel(O) >= 2) {
              JULIA_PASS(FPM.addPass(AllocOptPass()));
          }
          // Only walk the call graph if a plugin registered CGSCC passes
          if (CGPM.isEmpty()) {
              if (!FPM.isEmpty())
                  MPM.addPass(createModuleToFunctionPassAdaptor(std::move(FPM)));
          }
          else {
              CGPM.addPass(createCGSCCToFunctionPassAdaptor(std::move(FPM)));
              MPM.addPass(createModuleToPostOrderCGSCCPassAdaptor(std::move(CGPM)));
          }
      }
      if (options.dump_native) {
          MPM.addPass(StripDeadPrototypesPass());
          JULIA_PASS(MPM.addPass(MultiVersioningPass(options.external_use)));
      }
      JULIA_PASS(MPM.addPass(CPUFeaturesPass(TM)));
      if (getSpeedupLevel(O) >= 1) {
          FunctionPassManager FPM;
          if (getSpeedupLevel(O) >= 2) {
            FPM.addPass(SROAPass(SROAOptions::ModifyCFG));
            FPM.addPass(EarlyCSEPass(true));
            FPM.addPass(InstCombinePass());
            FPM.addPass(AggressiveInstCombinePass());
            // JumpThreading folds a branch on a phi by simplifying the condition
            // for each incoming value, without the facts that hold on the incoming
            // edge. Let CVP add those facts first (e.g. `nsw` on `n + 1` where
            // `n < 1`): this lets the empty case of a reversed range (`n:-1:1`,
            // whose last element is then `n + 1`) skip the loop directly.
            FPM.addPass(CorrelatedValuePropagationPass());
            FPM.addPass(JumpThreadingPass());
            FPM.addPass(CorrelatedValuePropagationPass());
            FPM.addPass(ReassociatePass());
            FPM.addPass(ConstraintEliminationPass());
            JULIA_PASS(FPM.addPass(AllocOptPass()));
        } else { // if (getSpeedupLevel(O) >= 1) (exactly)
            FPM.addPass(EarlyCSEPass());
            FPM.addPass(InstCombinePass());
        }
        invokePeepholeEPCallbacks(FPM, PB, O);
        MPM.addPass(createModuleToFunctionPassAdaptor(std::move(FPM)));
      }
      MPM.addPass(GlobalOptPass());
      MPM.addPass(GlobalDCEPass());
    }
    MPM.addPass(AfterEarlyOptimizationMarkerPass());
}

namespace {
// IRCE, followed by the SimplifyCFG + InstCombine cleanup its output needs, but only if it
// changed the function. IRCE runs after that same cleanup of the rotated and unswitched
// loops: it clones each loop it transforms into a pre-, main and post-loop and feeds the main
// loop's header phis through new merge phis, so redundancies InstCombine would otherwise fold
// (e.g. a loop carrying both `i` and `i + 1` in separate phis) must be folded before cloning.
// Functions IRCE leaves alone see the same passes as without it.
struct IRCEWithCleanupPass : OptionalPassInfoMixin<IRCEWithCleanupPass> {
    PreservedAnalyses run(Function &F, FunctionAnalysisManager &AM) JL_NOTSAFEPOINT {
        PassInstrumentation PI = AM.getResult<PassInstrumentationAnalysis>(F);
        IRCEPass IRCE;
        if (!PI.runBeforePass<Function>(IRCE, F))
            return PreservedAnalyses::all();
        PreservedAnalyses PA = IRCE.run(F, AM);
        PI.runAfterPass<Function>(IRCE, F, PA);
        if (PA.areAllPreserved())
            return PA;
        AM.invalidate(F, PA);
        FunctionPassManager Cleanup;
        Cleanup.addPass(SimplifyCFGPass(basicSimplifyCFGOptions()));
        Cleanup.addPass(InstCombinePass());
        PA.intersect(Cleanup.run(F, AM));
        return PA;
    }
};
} // namespace

static void buildLoopOptimizerPipeline(FunctionPassManager &FPM, PassBuilder *PB, OptimizationLevel O, const OptimizationOptions &options) JL_NOTSAFEPOINT {
    FPM.addPass(BeforeLoopOptimizationMarkerPass());
    if (options.enable_loop_optimizations) {
        {
            LoopPassManager LPM;
            LPM.addPass(LowerSIMDLoopPass());
            if (getSpeedupLevel(O) >= 2) {
                LPM.addPass(LoopInstSimplifyPass());
                LPM.addPass(LoopSimplifyCFGPass());
                LPM.addPass(BeforeLICMMarkerPass());
                auto opts = LICMOptions();
                opts.AllowSpeculation = false;
                LPM.addPass(LICMPass(opts));
                LPM.addPass(JuliaLICMPass());
                LPM.addPass(LoopRotatePass(true, false));
                LPM.addPass(LICMPass(LICMOptions()));
                LPM.addPass(JuliaLICMPass());
                LPM.addPass(AfterLICMMarkerPass());
                LPM.addPass(SimpleLoopUnswitchPass(/*NonTrivial*/true, true));
            }
            invokeLateLoopOptimizationCallbacks(LPM, PB, O);
            //We don't know if the loop callbacks support MSSA
            FPM.addPass(createFunctionToLoopPassAdaptor(std::move(LPM), /*UseMemorySSA = */true));
        }
        if (getSpeedupLevel(O) >= 2) {
            // Fully unroll small constant-trip loops before IRCE splits them into
            // pre/main/post loops with unknown trip counts (#62798)
            FPM.addPass(createFunctionToLoopPassAdaptor(LoopFullUnrollPass()));
            // Forward stores into the loads LICM just hoisted (the sizes of an array
            // allocated before the loop), so IndVarSimplify sees the loop bound and a
            // bounds check as the same value; GVN only runs after it. MemorySSA is built
            // afresh: a load LICM hoisted keeps the clobber it was given inside the loop,
            // which can stop at an unrelated store before the loop.
            FPM.addPass(InvalidateAnalysisPass<MemorySSAAnalysis>());
            FPM.addPass(EarlyCSEPass(/*UseMemorySSA=*/true));
        }
        {
            LoopPassManager LPM;
            LPM.addPass(BeforeLoopSimplificationMarkerPass());
            if (getSpeedupLevel(O) >= 2) {
                LPM.addPass(LoopIdiomRecognizePass());
                LPM.addPass(IndVarSimplifyPass());
                LPM.addPass(SimpleLoopUnswitchPass(/*NonTrivial*/true, true));
                LPM.addPass(LoopDeletionPass());
                // This unroll will only unroll loops when the trip count is known and small,
                // so that no loop remains
                LPM.addPass(LoopFullUnrollPass());
            }
            invokeLoopOptimizerEndCallbacks(LPM, PB, O);
            LPM.addPass(AfterLoopSimplificationMarkerPass());
            if (getSpeedupLevel(O) >= 1) {
                FPM.addPass(SimplifyCFGPass(basicSimplifyCFGOptions()));
                FPM.addPass(InstCombinePass());
            } else {
                // InstCombine's known bits from dominating conditions are quadratic in the number
                // of branches on the same value, e.g. bounds checks around the same indices
                // (https://github.com/llvm/llvm-project/issues/247597).
                // InstSimplify still folds constant conditions for SimplifyCFG to remove dead code.
                FPM.addPass(InstSimplifyPass());
                FPM.addPass(SimplifyCFGPass(basicSimplifyCFGOptions()));
            }
            // Must come before IndVarSimplify, whose LFTR can turn the latch into an
            // equality test IRCE does not handle.
            if (getSpeedupLevel(O) >= 2)
                FPM.addPass(IRCEWithCleanupPass());
            //We don't know if the loop end callbacks support MSSA
            FPM.addPass(createFunctionToLoopPassAdaptor(std::move(LPM), /*UseMemorySSA = */false));
        }
    }
    FPM.addPass(AfterLoopOptimizationMarkerPass());
}

static void buildScalarOptimizerPipeline(FunctionPassManager &FPM, PassBuilder *PB, OptimizationLevel O, const OptimizationOptions &options) JL_NOTSAFEPOINT {
    FPM.addPass(BeforeScalarOptimizationMarkerPass());
    if (options.enable_scalar_optimizations) {
        if (getSpeedupLevel(O) >= 2) {
            JULIA_PASS(FPM.addPass(AllocOptPass()));
            FPM.addPass(SROAPass(SROAOptions::ModifyCFG));
            FPM.addPass(VectorCombinePass(/*TryEarlyFoldsOnly=*/true));
            FPM.addPass(MergedLoadStoreMotionPass());
            FPM.addPass(GVNPass());
            FPM.addPass(SCCPPass());
            FPM.addPass(BDCEPass());
            FPM.addPass(InstCombinePass());
            FPM.addPass(CorrelatedValuePropagationPass());
            FPM.addPass(ADCEPass());
            FPM.addPass(MemCpyOptPass());
            FPM.addPass(DSEPass());
            FPM.addPass(IRCEPass());
            FPM.addPass(JumpThreadingPass());
            FPM.addPass(ConstraintEliminationPass());
        } else if (getSpeedupLevel(O) >= 1) {
            JULIA_PASS(FPM.addPass(AllocOptPass()));
            FPM.addPass(SROAPass(SROAOptions::ModifyCFG));
            FPM.addPass(MemCpyOptPass());
            FPM.addPass(SCCPPass());
            FPM.addPass(BDCEPass());
            FPM.addPass(InstCombinePass());
            FPM.addPass(ADCEPass());
        }
        if (getSpeedupLevel(O) >= 2) {
            invokePeepholeEPCallbacks(FPM, PB, O);
            FPM.addPass(SimplifyCFGPass(aggressiveSimplifyCFGOptions()));
            JULIA_PASS(FPM.addPass(AllocOptPass()));
            {
                LoopPassManager LPM;
                LPM.addPass(LICMPass(LICMOptions()));
                LPM.addPass(JuliaLICMPass());
                FPM.addPass(createFunctionToLoopPassAdaptor(std::move(LPM), /*UseMemorySSA = */true));
            }
            FPM.addPass(SimplifyCFGPass(aggressiveSimplifyCFGOptions()));
            FPM.addPass(InstCombinePass());
        } else if (getSpeedupLevel(O) >= 1)
            FPM.addPass(SimplifyCFGPass(aggressiveSimplifyCFGOptions()));

        invokeScalarOptimizerCallbacks(FPM, PB, O);
    }
    FPM.addPass(AfterScalarOptimizationMarkerPass());
}

namespace {
// Workloads often use small inputs, so short loops in the profile are not a reason to
// avoid vectorizing.
struct DropProfiledTripCountsPass : OptionalPassInfoMixin<DropProfiledTripCountsPass> {
    PreservedAnalyses run(Function &F, FunctionAnalysisManager &AM) JL_NOTSAFEPOINT {
        if (!F.getEntryCount())
            return PreservedAnalyses::all();
        bool changed = false;
        for (Loop *L : AM.getResult<LoopAnalysis>(F).getLoopsInPreorder()) {
            BasicBlock *Latch = L->getLoopLatch();
            if (!L->isInnermost() || !Latch || !L->isLoopExiting(Latch))
                continue;
            Instruction *Term = Latch->getTerminator();
            if (Term->getMetadata(LLVMContext::MD_prof)) {
                Term->setMetadata(LLVMContext::MD_prof, nullptr);
                changed = true;
            }
        }
        if (!changed)
            return PreservedAnalyses::all();
        PreservedAnalyses PA;
        PA.preserveSet<CFGAnalyses>();
        PA.abandon<BranchProbabilityAnalysis>();
        PA.abandon<BlockFrequencyAnalysis>();
        return PA;
    }
};
} // namespace

static void buildVectorPipeline(FunctionPassManager &FPM, PassBuilder *PB, OptimizationLevel O, const OptimizationOptions &options) JL_NOTSAFEPOINT {
    FPM.addPass(BeforeVectorizationMarkerPass());
    if (getSpeedupLevel(O) >= 2) {
        FPM.addPass(Float2IntPass());
        FPM.addPass(LowerConstantIntrinsicsPass());
    }
    if (options.enable_vector_pipeline) {
        //TODO look into loop vectorize options
        // Rerotate loops that might have been unrotated in the simplification
        LoopPassManager LPM;
        LPM.addPass(LoopRotatePass());
        LPM.addPass(LoopIdiomRecognizePass());
        LPM.addPass(LoopDeletionPass());
        FPM.addPass(createFunctionToLoopPassAdaptor(std::move(LPM), /*UseMemorySSA=*/false));
        FPM.addPass(LoopDistributePass());
        FPM.addPass(InjectTLIMappings());
        FPM.addPass(DropProfiledTripCountsPass());
        FPM.addPass(LoopVectorizePass());
        FPM.addPass(InferAlignmentPass());
        FPM.addPass(LoopLoadEliminationPass());
        FPM.addPass(SimplifyCFGPass(aggressiveSimplifyCFGOptions()));
        FPM.addPass(createFunctionToLoopPassAdaptor(LICMPass(LICMOptions()), /*UseMemorySSA=*/true));
        FPM.addPass(EarlyCSEPass());
        FPM.addPass(CorrelatedValuePropagationPass());
        FPM.addPass(InstCombinePass());
        // CVP can fold branch conditions here (e.g. bounds checks made redundant by the loop
        // passes); fold those branches and hoist the code they guarded before SLP looks at it.
        FPM.addPass(SimplifyCFGPass(aggressiveSimplifyCFGOptions()));
        FPM.addPass(SLPVectorizerPass());
        FPM.addPass(VectorCombinePass());
        invokeVectorizerCallbacks(FPM, PB, O);
        FPM.addPass(LoopUnrollPass(LoopUnrollOptions(getSpeedupLevel(O), /*OnlyWhenForced = */ false, /*ForgetSCEV = */false)));
        FPM.addPass(SROAPass(SROAOptions::PreserveCFG));
        FPM.addPass(InferAlignmentPass());
        FPM.addPass(InstSimplifyPass());
        // No TailCallElim: `tail` lets AA assume the callee cannot access caller allocas, but GC frames are reachable through the task
    }
    FPM.addPass(AfterVectorizationMarkerPass());
}

static void buildIntrinsicLoweringPipeline(ModulePassManager &MPM, PassBuilder *PB, OptimizationLevel O, const OptimizationOptions &options) JL_NOTSAFEPOINT {
    MPM.addPass(BeforeIntrinsicLoweringMarkerPass());
    if (options.lower_intrinsics) {
        //TODO barrier pass?
        {
            FunctionPassManager FPM;
            JULIA_PASS(FPM.addPass(GCInvariantVerifierPass(false)));
            MPM.addPass(createModuleToFunctionPassAdaptor(std::move(FPM)));
        }
        assert(options.remove_ni);
        JULIA_PASS(MPM.addPass(RemoveNIPass()));
        {
            FunctionPassManager FPM;
            JULIA_PASS(FPM.addPass(CancellationLoweringPass())); // Lower cancellation points to setjmp (before GC lowering)
            JULIA_PASS(FPM.addPass(LateLowerGCPass()));
            JULIA_PASS(FPM.addPass(FinalLowerGCPass()));
            JULIA_PASS(FPM.addPass(ExpandAtomicModifyPass())); // after LateLowerGCPass so that all IPO is valid
            MPM.addPass(createModuleToFunctionPassAdaptor(std::move(FPM)));
        }
        JULIA_PASS(MPM.addPass(LowerPTLSPass(options.dump_native, options.tls_getters)));
        MPM.addPass(RemoveJuliaAddrspacesPass()); //TODO: Make this conditional on arches (GlobalISel doesn't like our addrspaces)
        if (getSpeedupLevel(O) >= 1) {
            FunctionPassManager FPM;
            if (getSpeedupLevel(O) >= 2) {
                FPM.addPass(DSEPass());
                FPM.addPass(EarlyCSEPass(/*UseMemorySSA=*/true));
                FPM.addPass(SCCPPass());
                FPM.addPass(DCEPass());
            }
            FPM.addPass(InstCombinePass());
            FPM.addPass(SimplifyCFGPass(aggressiveSimplifyCFGOptions()));
            FPM.addPass(InferAlignmentPass());
            MPM.addPass(createModuleToFunctionPassAdaptor(std::move(FPM)));
        }
    }
    else if (!options.remove_ni) {
        JULIA_PASS(MPM.addPass(RemoveNIPass()));
    }
    MPM.addPass(AfterIntrinsicLoweringMarkerPass());
}

static void buildCleanupPipeline(ModulePassManager &MPM, PassBuilder *PB, OptimizationLevel O, const OptimizationOptions &options) JL_NOTSAFEPOINT {
    MPM.addPass(BeforeCleanupMarkerPass());
    if (options.cleanup) {
        if (getSpeedupLevel(O) >= 2) {
            FunctionPassManager FPM;
            FPM.addPass(DivRemPairsPass());
            MPM.addPass(createModuleToFunctionPassAdaptor(std::move(FPM)));
        }
        invokeOptimizerLastCallbacks(MPM, PB, O);
        MPM.addPass(createModuleToFunctionPassAdaptor(AnnotationRemarksPass()));
        addSanitizerPasses(MPM, O, options);
        {
            FunctionPassManager FPM;
            JULIA_PASS(FPM.addPass(DemoteFloat16Pass()));
            MPM.addPass(createModuleToFunctionPassAdaptor(std::move(FPM)));
        }
    }
    MPM.addPass(AfterCleanupMarkerPass());
}

namespace {
// Profile-guided optimization requested by the module flags (see jitpgo.cpp)
struct PGOPipelineOptions {
    bool gen = false;
    std::string use;

    PGOPipelineOptions() JL_NOTSAFEPOINT = default;
    ~PGOPipelineOptions() JL_NOTSAFEPOINT = default;
    PGOPipelineOptions(PGOPipelineOptions &&) JL_NOTSAFEPOINT = default;

    static PGOPipelineOptions fromModule(const Module &M) JL_NOTSAFEPOINT {
        PGOPipelineOptions pgo;
        pgo.gen = M.getModuleFlag(JL_PGO_GEN_FLAG) != nullptr;
        if (auto *use = dyn_cast_or_null<MDString>(M.getModuleFlag(JL_PGO_USE_FLAG)))
            pgo.use = use->getString().str();
        return pgo;
    }
};

// Instrumentation defines `__llvm_profile_raw_version` in every module, for
// the profile runtime to read. JIT modules do not link against that runtime,
// and a strong definition per module would clash in the JITDylib.
struct InternalizeProfileVarsPass : PassInfoMixin<InternalizeProfileVarsPass> {
    PreservedAnalyses run(Module &M, ModuleAnalysisManager &) JL_NOTSAFEPOINT {
        bool changed = false;
        for (GlobalVariable &GV : M.globals()) {
            if (GV.isDeclaration() || !GV.getName().starts_with("__llvm_profile_"))
                continue;
            GV.setComdat(nullptr);
            GV.setLinkage(GlobalValue::InternalLinkage);
            changed = true;
        }
        return changed ? PreservedAnalyses::none() : PreservedAnalyses::all();
    }
    static bool isRequired() { return true; }
};
} // namespace

// This runs right after early simplification, so the IR that is instrumented
// depends only on the module, and a profile collected from an instrumented
// module matches the same module when it is compiled with that profile.
static void buildPGOPipeline(ModulePassManager &MPM, const PGOPipelineOptions &pgo) JL_NOTSAFEPOINT {
    if (pgo.gen) {
        MPM.addPass(PGOInstrumentationGen());
        InstrProfOptions opts;
        opts.DoCounterPromotion = true;
        MPM.addPass(InstrProfilingLoweringPass(opts));
        MPM.addPass(InternalizeProfileVarsPass());
    }
    else if (!pgo.use.empty()) {
        MPM.addPass(PGOInstrumentationUse(pgo.use, "", false, vfs::getRealFileSystem()));
    }
}

namespace {
// The caller and the callee use different alias regions for memory passed by reference.
// That is wrong once both accesses are in one function, so drop the callee's before inlining.
// Likewise, a field that is constant in one function may be initialized by the other.
struct DropArgumentAliasInfoPass : OptionalPassInfoMixin<DropArgumentAliasInfoPass> {
    static void drop_metadata(Instruction &I, ArrayRef<unsigned> Kinds, bool &changed) JL_NOTSAFEPOINT {
        for (unsigned Kind : Kinds) {
            if (I.getMetadata(Kind)) {
                I.setMetadata(Kind, nullptr);
                changed = true;
            }
        }
    }

    PreservedAnalyses run(Function &F, FunctionAnalysisManager &AM) JL_NOTSAFEPOINT {
        bool changed = false;
        for (Instruction &I : instructions(F)) {
            if (!I.mayReadOrWriteMemory() || !I.hasMetadataOtherThanDebugLoc())
                continue;
            bool by_reference = false, gc_object = false;
            auto visit = [&](const Value *Ptr) JL_NOTSAFEPOINT {
                SmallVector<const Value *, 4> Objects;
                getUnderlyingObjects(Ptr, Objects);
                for (const Value *V : Objects) {
                    if (V->getType()->getPointerAddressSpace() == AddressSpace::Tracked)
                        gc_object = true;
                    else if (isa<Argument>(V))
                        by_reference = true;
                }
            };
            if (const Value *Ptr = getLoadStorePointerOperand(&I))
                visit(Ptr);
            else if (auto *Call = dyn_cast<CallBase>(&I))
                for (const Use &U : Call->args())
                    if (U->getType()->isPointerTy())
                        visit(U.get());
            if (by_reference)
                drop_metadata(I, {LLVMContext::MD_tbaa, LLVMContext::MD_tbaa_struct, LLVMContext::MD_alias_scope,
                                  LLVMContext::MD_noalias, LLVMContext::MD_invariant_load}, changed);
            else if (gc_object && I.getMetadata(LLVMContext::MD_invariant_load))
                drop_metadata(I, {LLVMContext::MD_tbaa, LLVMContext::MD_invariant_load}, changed);
        }
        // nothing writes to memory passed by reference during the call, which LLVM can keep
        // track of after inlining
        for (Argument &A : F.args()) {
            if (A.getType()->isPointerTy() && A.getType()->getPointerAddressSpace() != AddressSpace::Tracked &&
                A.hasAttribute(Attribute::ReadOnly) && !A.hasNoAliasAttr()) {
                A.addAttr(Attribute::NoAlias);
                changed = true;
            }
        }
        return changed ? PreservedAnalyses::none() : PreservedAnalyses::all();
    }
};

struct CleanupAfterInliningPass : OptionalPassInfoMixin<CleanupAfterInliningPass> {
    // Backtraces can rebuild the scopes that the Julia optimizer inlined, unless LLVM
    // inlined them again. So reduce the others to one line and the statement index.
    static DILocation *drop_scopes(DILocation *Loc) JL_NOTSAFEPOINT {
        unsigned col = 0;
        DILocation *Outer = Loc;
        while (true) {
            col = col ? col : Outer->getColumn();
            DILocation *At = Outer->getInlinedAt();
            if (!At)
                break;
            if (!Outer->getScope()->getSubprogram()->getName().ends_with(";"))
                return Loc; // LLVM inlined this
            Outer = At;
        }
        if (Outer == Loc || Outer->getLine() == 0 || col == 0)
            return Loc;
        return DILocation::get(Loc->getContext(), Outer->getLine(), col, Outer->getScope());
    }

    PreservedAnalyses run(Function &F, FunctionAnalysisManager &AM) JL_NOTSAFEPOINT {
        DenseMap<DILocation *, DILocation *> Locs;
        for (Instruction &I : instructions(F)) {
            // later passes copy the metadata of calls to instructions that can't have this kind
            I.setMetadata(LLVMContext::MD_inline_history, nullptr);
            DILocation *Loc = I.getDebugLoc();
            if (!Loc || jl_default_cgparams.debug_info_inline_scopes || !F.getEntryCount())
                continue;
            auto [it, inserted] = Locs.try_emplace(Loc);
            if (inserted)
                it->second = drop_scopes(Loc);
            if (it->second != Loc)
                I.setDebugLoc(it->second);
        }
        return PreservedAnalyses::all();
    }
};
} // namespace

static void buildPipeline(ModulePassManager &MPM, PassBuilder *PB, OptimizationLevel O, const OptimizationOptions &options, const TargetMachine *TM = nullptr, const PGOPipelineOptions *pgo = nullptr) JL_NOTSAFEPOINT {
    MPM.addPass(BeforeOptimizationMarkerPass());
    buildEarlySimplificationPipeline(MPM, PB, O, options);
    if (pgo)
        buildPGOPipeline(MPM, *pgo);
    if (options.always_inline)
        MPM.addPass(AlwaysInlinerPass());
    if (options.profile_inline && getSpeedupLevel(O) >= 2) {
        FunctionPassManager Prepare;
        Prepare.addPass(DropArgumentAliasInfoPass());
        MPM.addPass(createModuleToFunctionPassAdaptor(std::move(Prepare)));
        InlineParams params = getInlineParams(225); // LLVM's default for -O2
        params.HotCallSiteThreshold = 1000;
        params.LocallyHotCallSiteThreshold = std::nullopt;
        params.ColdCallSiteThreshold = 0;
        params.HintThreshold = std::nullopt;
        ModuleInlinerWrapperPass Inliner(params);
        FunctionPassManager FPM;
        FPM.addPass(SROAPass(SROAOptions::ModifyCFG));
        FPM.addPass(EarlyCSEPass(true));
        FPM.addPass(InstCombinePass());
        FPM.addPass(SimplifyCFGPass(basicSimplifyCFGOptions()));
        Inliner.getPM().addPass(createCGSCCToFunctionPassAdaptor(std::move(FPM)));
        MPM.addPass(std::move(Inliner));
        MPM.addPass(createModuleToFunctionPassAdaptor(CleanupAfterInliningPass()));
        MPM.addPass(GlobalDCEPass());
    }
    buildEarlyOptimizerPipeline(MPM, PB, O, options, TM);
    {
        FunctionPassManager FPM;
        buildLoopOptimizerPipeline(FPM, PB, O, options);
        buildScalarOptimizerPipeline(FPM, PB, O, options);
        if (getSpeedupLevel(O) >= 2) {
            buildVectorPipeline(FPM, PB, O, options);
        }
        if (options.warn_missed_transformations)
            FPM.addPass(WarnMissedTransformationsPass());
        MPM.addPass(createModuleToFunctionPassAdaptor(std::move(FPM)));
    }
    buildIntrinsicLoweringPipeline(MPM, PB, O, options);
    buildCleanupPipeline(MPM, PB, O, options);
    MPM.addPass(AfterOptimizationMarkerPass());
}


#undef JULIA_PASS

namespace {

    void adjustPIC(PassInstrumentationCallbacks &PIC) JL_NOTSAFEPOINT {
//Borrowed from LLVM PassBuilder.cpp:386
#define MODULE_PASS(NAME, CREATE_PASS)                                         \
PIC.addClassToPassName(decltype(CREATE_PASS)::name(), NAME);
#define MODULE_PASS_WITH_PARAMS(NAME, CREATE_PASS, PARSER, PARAMS)      \
PIC.addClassToPassName(CLASS, NAME);
#define MODULE_ANALYSIS(NAME, CREATE_PASS)                                     \
PIC.addClassToPassName(decltype(CREATE_PASS)::name(), NAME);
#define FUNCTION_PASS(NAME, CREATE_PASS)                                       \
PIC.addClassToPassName(decltype(CREATE_PASS)::name(), NAME);
#define FUNCTION_PASS_WITH_PARAMS(NAME, CREATE_PASS, PARSER, PARAMS)    \
PIC.addClassToPassName(CLASS, NAME);
#define FUNCTION_ANALYSIS(NAME, CREATE_PASS)                                   \
PIC.addClassToPassName(decltype(CREATE_PASS)::name(), NAME);
#define LOOPNEST_PASS(NAME, CREATE_PASS)                                       \
PIC.addClassToPassName(decltype(CREATE_PASS)::name(), NAME);
#define LOOP_PASS(NAME, CREATE_PASS)                                           \
PIC.addClassToPassName(decltype(CREATE_PASS)::name(), NAME);
#define LOOP_PASS_WITH_PARAMS(NAME, CREATE_PASS, PARSER, PARAMS)        \
PIC.addClassToPassName(CLASS, NAME);
#define LOOP_ANALYSIS(NAME, CREATE_PASS)                                       \
PIC.addClassToPassName(decltype(CREATE_PASS)::name(), NAME);
#define CGSCC_PASS(NAME, CREATE_PASS)                                          \
PIC.addClassToPassName(decltype(CREATE_PASS)::name(), NAME);
#define CGSCC_PASS_WITH_PARAMS(NAME, CREATE_PASS, PARSER, PARAMS)       \
PIC.addClassToPassName(CLASS, NAME);
#define CGSCC_ANALYSIS(NAME, CREATE_PASS)                                      \
PIC.addClassToPassName(decltype(CREATE_PASS)::name(), NAME);

#include "llvm-julia-passes.inc"

#undef MODULE_PASS
#undef MODULE_PASS_WITH_PARAMS
#undef MODULE_ANALYSIS
#undef FUNCTION_PASS
#undef FUNCTION_PASS_WITH_PARAMS
#undef FUNCTION_ANALYSIS
#undef LOOPNEST_PASS
#undef LOOP_PASS
#undef LOOP_PASS_WITH_PARAMS
#undef LOOP_ANALYSIS
#undef CGSCC_PASS
#undef CGSCC_PASS_WITH_PARAMS
#undef CGSCC_ANALYSIS
        // Marker passes are set separately so that we don't export them by accident
        PIC.addClassToPassName("BeforeOptimizationMarkerPass", "BeforeOptimization");
        PIC.addClassToPassName("BeforeEarlySimplificationMarkerPass", "BeforeEarlySimplification");
        PIC.addClassToPassName("AfterEarlySimplificationMarkerPass", "AfterEarlySimplification");
        PIC.addClassToPassName("BeforeEarlyOptimizationMarkerPass", "BeforeEarlyOptimization");
        PIC.addClassToPassName("AfterEarlyOptimizationMarkerPass", "AfterEarlyOptimization");
        PIC.addClassToPassName("BeforeLoopOptimizationMarkerPass", "BeforeLoopOptimization");
        PIC.addClassToPassName("BeforeLICMMarkerPass", "BeforeLICM");
        PIC.addClassToPassName("AfterLICMMarkerPass", "AfterLICM");
        PIC.addClassToPassName("BeforeLoopSimplificationMarkerPass", "BeforeLoopSimplification");
        PIC.addClassToPassName("AfterLoopSimplificationMarkerPass", "AfterLoopSimplification");
        PIC.addClassToPassName("AfterLoopOptimizationMarkerPass", "AfterLoopOptimization");
        PIC.addClassToPassName("BeforeScalarOptimizationMarkerPass", "BeforeScalarOptimization");
        PIC.addClassToPassName("AfterScalarOptimizationMarkerPass", "AfterScalarOptimization");
        PIC.addClassToPassName("BeforeVectorizationMarkerPass", "BeforeVectorization");
        PIC.addClassToPassName("AfterVectorizationMarkerPass", "AfterVectorization");
        PIC.addClassToPassName("BeforeIntrinsicLoweringMarkerPass", "BeforeIntrinsicLowering");
        PIC.addClassToPassName("AfterIntrinsicLoweringMarkerPass", "AfterIntrinsicLowering");
        PIC.addClassToPassName("BeforeCleanupMarkerPass", "BeforeCleanup");
        PIC.addClassToPassName("AfterCleanupMarkerPass", "AfterCleanup");
        PIC.addClassToPassName("AfterOptimizationMarkerPass", "AfterOptimization");
    }

    FunctionAnalysisManager createFAM(OptimizationLevel O, TargetMachine &TM) JL_NOTSAFEPOINT {

        FunctionAnalysisManager FAM;
        // Register the AA manager first so that our version is the one used.
        FAM.registerPass([&]() JL_NOTSAFEPOINT {
            AAManager AA;
            if (getSpeedupLevel(O) >= 2) {
                AA.registerFunctionAnalysis<BasicAA>();
                AA.registerFunctionAnalysis<ScopedNoAliasAA>();
                AA.registerFunctionAnalysis<TypeBasedAA>();
            }
            TM.registerDefaultAliasAnalyses(AA);
            return AA;
        });
        // Register our TargetLibraryInfoImpl.
        FAM.registerPass([&]() JL_NOTSAFEPOINT { return llvm::TargetIRAnalysis(TM.getTargetIRAnalysis()); });
        FAM.registerPass([&]() JL_NOTSAFEPOINT { return llvm::TargetLibraryAnalysis(llvm::TargetLibraryInfoImpl(TM.getTargetTriple())); });
        return FAM;
    }

    ModulePassManager createMPM(PassBuilder &PB, OptimizationLevel O, OptimizationOptions options, const TargetMachine *TM = nullptr, const PGOPipelineOptions *pgo = nullptr) JL_NOTSAFEPOINT {
        ModulePassManager MPM;
        buildPipeline(MPM, &PB, O, options, TM, pgo);
        return MPM;
    }
}

// Parse LLVM-style option string into PrintOptions using LLVM's tokenizer
void parseLLVMOptions(const char *options, PrintOptions &out) JL_NOTSAFEPOINT {
    if (!options || options[0] == '\0')
        return;

    // Tokenize the options string using LLVM's GNU command line tokenizer
    BumpPtrAllocator Alloc;
    StringSaver Saver(Alloc);
    SmallVector<const char *, 16> Argv;
    cl::TokenizeGNUCommandLine(options, Saver, Argv);

    // Helper to match an option and get its value
    // option should include trailing "=" (e.g., "-print-after=")
    // Returns the value if matched, empty StringRef if no match
    // Supports both "-option=value" and "-option value" syntax
    auto getNextValue = [&](size_t &idx, StringRef Arg, StringRef option) JL_NOTSAFEPOINT -> StringRef {
        StringRef optionName = option.drop_back(); // remove trailing "="
        // Check for "-option=value" syntax
        if (Arg.starts_with(option)) {
            return Arg.substr(option.size());
        }
        // Check for "-option value" syntax (exact match on option name)
        if (Arg == optionName) {
            if (idx + 1 < Argv.size()) {
                return StringRef(Argv[++idx]);
            }
            raw_string_ostream err_stream(out.error);
            err_stream << "Warning: " << optionName << " requires a value\n";
        }
        return StringRef();
    };

    // Helper to split a comma-separated value and append to a vector
    auto addCommaSeparated = [](SmallVector<std::string, 1> &vec, StringRef val) JL_NOTSAFEPOINT {
        SmallVector<StringRef, 4> parts;
        val.split(parts, ',', /*MaxSplit=*/-1, /*KeepEmpty=*/false);
        for (auto &part : parts) {
            vec.push_back(part.str());
        }
    };

    // Process each token
    for (size_t i = 0; i < Argv.size(); ++i) {
        StringRef Arg(Argv[i]);

        if (Arg == "-print-after-all") {
            out.print_after_all = true;
        } else if (Arg == "-print-before-all") {
            out.print_before_all = true;
        } else if (Arg == "-print-module-scope") {
            out.print_module_scope = true;
        } else if (StringRef val = getNextValue(i, Arg, "-print-after="); !val.empty()) {
            addCommaSeparated(out.print_after, val);
        } else if (StringRef val = getNextValue(i, Arg, "-print-before="); !val.empty()) {
            addCommaSeparated(out.print_before, val);
        } else if (StringRef val = getNextValue(i, Arg, "-filter-print-funcs="); !val.empty()) {
            addCommaSeparated(out.filter_print_funcs, val);
        } else {
            raw_string_ostream err_stream(out.error);
            err_stream << "Warning: unknown llvm_options flag: " << Arg << "\n";
        }
    }
}

NewPM::NewPM(std::unique_ptr<TargetMachine> TM, OptimizationLevel O, OptimizationOptions options, PrintOptions print_options) :
    TM(std::move(TM)), O(O), options(options), print_options(print_options), TimePasses() {}


NewPM::~NewPM() = default;

AnalysisManagers::AnalysisManagers(TargetMachine &TM, PassBuilder &PB, OptimizationLevel O) : LAM(), FAM(createFAM(O, TM)), CGAM(), MAM() {
    PB.registerLoopAnalyses(LAM);
    PB.registerFunctionAnalyses(FAM);
    PB.registerCGSCCAnalyses(CGAM);
    PB.registerModuleAnalyses(MAM);
    PB.crossRegisterProxies(LAM, FAM, CGAM, MAM);
}

AnalysisManagers::AnalysisManagers(PassBuilder &PB) : LAM(), FAM(), CGAM(), MAM() {
    PB.registerLoopAnalyses(LAM);
    PB.registerFunctionAnalyses(FAM);
    PB.registerCGSCCAnalyses(CGAM);
    PB.registerModuleAnalyses(MAM);
    PB.crossRegisterProxies(LAM, FAM, CGAM, MAM);
}

AnalysisManagers::~AnalysisManagers() = default;

#if JL_LLVM_VERSION >= 240000
using JLIRUnit = IRUnitRef;
template <typename IRType>
static const IRType *unwrapIR(IRUnitRef IR) JL_NOTSAFEPOINT {
    return dyn_cast<IRType>(IR);
}
#else
using JLIRUnit = Any;
template <typename IRType>
static const IRType *unwrapIR(Any IR) JL_NOTSAFEPOINT {
    const IRType *const *IRPtr = llvm::any_cast<const IRType *>(&IR);
    return IRPtr ? *IRPtr : nullptr;
}
#endif

static void printIR(raw_ostream &OS, JLIRUnit IR) JL_NOTSAFEPOINT {
    if (const auto *M = unwrapIR<Module>(IR)) {
        M->print(OS, nullptr);
    } else if (const auto *F = unwrapIR<Function>(IR)) {
        F->print(OS);
    } else if (const auto *L = unwrapIR<Loop>(IR)) {
        L->print(OS);
    } else if (const auto *SCC = unwrapIR<LazyCallGraph::SCC>(IR)) {
        for (auto &CGN : *SCC) {
            Function &F = CGN.getFunction();
            F.print(OS);
        }
    } else {
        OS << "Unknown IR type\n";
    }
}

void NewPM::run(Module &M) {
    jl_fpctrl_default_scope fpctrl_scope;
    //We must recreate the analysis managers every time
    //so that analyses from previous runs of the pass manager
    //do not hang around for the next run
    StandardInstrumentations SI(M.getContext(), /*DebugLogging=*/false);
    PassInstrumentationCallbacks PIC;
    adjustPIC(PIC);
    TimePasses.registerCallbacks(PIC);
#ifdef USE_TRACY
    registerTracyCallbacks(PIC);
#endif

    // Register print callbacks if print options are set
    raw_ostream &OS = print_options.out ? *print_options.out : errs();

    // Print any errors from option parsing
    if (!print_options.error.empty()) {
        OS << print_options.error;
    }

    bool should_print = print_options.print_before_all || print_options.print_after_all ||
                        !print_options.print_before.empty() || !print_options.print_after.empty();

    // Helper to check if PassID matches any name in a list
    auto matchesAny = [](StringRef PassID, const SmallVector<std::string, 1> &names) JL_NOTSAFEPOINT -> bool {
        for (const auto &name : names) {
            if (PassID.contains(name))
                return true;
        }
        return false;
    };

    if (should_print) {
        if (print_options.print_before_all || !print_options.print_before.empty()) {
            PIC.registerBeforeNonSkippedPassCallback(
                [this, &OS, &M, &matchesAny](StringRef PassID, JLIRUnit IR) {
                    bool should_print_pass = print_options.print_before_all ||
                        matchesAny(PassID, print_options.print_before);
                    if (!should_print_pass)
                        return;

                    // Check function filter if set
                    if (!print_options.filter_print_funcs.empty()) {
                        const Function *F = unwrapIR<Function>(IR);
                        if (!F) {
                            if (const auto *L = unwrapIR<Loop>(IR))
                                F = L->getHeader()->getParent();
                        }
                        if (!F)
                            return;
                        bool matched = false;
                        for (const auto &filter : print_options.filter_print_funcs) {
                            if (F->getName().contains(filter)) {
                                matched = true;
                                break;
                            }
                        }
                        if (!matched)
                            return;
                    }

                    OS << "*** IR Dump Before " << PassID << " ***\n";
                    if (print_options.print_module_scope) {
                        M.print(OS, nullptr);
                    } else {
                        printIR(OS, IR);
                    }
                });
        }

        if (print_options.print_after_all || !print_options.print_after.empty()) {
            PIC.registerAfterPassCallback(
                [this, &OS, &M, &matchesAny](StringRef PassID, JLIRUnit IR, const PreservedAnalyses &) {
                    bool should_print_pass = print_options.print_after_all ||
                        matchesAny(PassID, print_options.print_after);
                    if (!should_print_pass)
                        return;

                    // Check function filter if set
                    if (!print_options.filter_print_funcs.empty()) {
                        const Function *F = unwrapIR<Function>(IR);
                        if (!F) {
                            if (const auto *L = unwrapIR<Loop>(IR))
                                F = L->getHeader()->getParent();
                        }
                        if (!F)
                            return;
                        bool matched = false;
                        for (const auto &filter : print_options.filter_print_funcs) {
                            if (F->getName().contains(filter)) {
                                matched = true;
                                break;
                            }
                        }
                        if (!matched)
                            return;
                    }

                    OS << "*** IR Dump After " << PassID << " ***\n";
                    if (print_options.print_module_scope) {
                        M.print(OS, nullptr);
                    } else {
                        printIR(OS, IR);
                    }
                });
        }
    }

    FunctionAnalysisManager FAM(createFAM(O, *TM.get()));
    LoopAnalysisManager LAM;
    CGSCCAnalysisManager CGAM;
    ModuleAnalysisManager MAM;
    SI.registerCallbacks(PIC, &MAM);
    SI.getTimePasses().setOutStream(nulls()); //TODO: figure out a better way of doing this
    PassBuilder PB(TM.get(), PipelineTuningOptions(), std::nullopt, &PIC);
    PB.registerLoopAnalyses(LAM);
    PB.registerFunctionAnalyses(FAM);
    PB.registerCGSCCAnalyses(CGAM);
    PB.registerModuleAnalyses(MAM);
    PB.crossRegisterProxies(LAM, FAM, CGAM, MAM);
    PGOPipelineOptions pgo = PGOPipelineOptions::fromModule(M);
    ModulePassManager MPM = createMPM(PB, O, options, TM.get(), &pgo);
#ifndef __clang_gcanalyzer__ /* the analyzer cannot prove we have not added instrumentation callbacks with safepoints */
    MPM.run(M, MAM);
#endif
}

void NewPM::printTimers() {
    TimePasses.print();
}

#ifdef USE_TRACY
// Per-thread stack of open Tracy zones for LLVM passes. We don't go through
// JL_TIMING here: LLVM passes also run on the AOT image-shard libuv worker
// threads, which lack a Julia task/ptls.
static thread_local SmallVector<TracyCZoneCtx, 8> tracy_pass_stack;

static bool is_meta_pass(StringRef PassID) JL_NOTSAFEPOINT {
    // Pass managers and adaptors merely wrap other passes; skip them so the
    // zones reflect the actual transformation passes.
    return PassID.starts_with("PassManager") || PassID.ends_with("PassAdaptor");
}

void NewPM::registerTracyCallbacks(PassInstrumentationCallbacks &PIC) {
    PIC.registerBeforeNonSkippedPassCallback([](StringRef PassID, Any) {
        if (is_meta_pass(PassID)) return;
        static const struct ___tracy_source_location_data srcloc =
            { "LLVM pass", __func__, __FILE__, __LINE__, 0 };
        TracyCZoneCtx ctx = ___tracy_emit_zone_begin(&srcloc, 1);
        ___tracy_emit_zone_text(ctx, PassID.data(), PassID.size());
        tracy_pass_stack.push_back(ctx);
    });
    auto end_zone = [](StringRef PassID) {
        if (is_meta_pass(PassID) || tracy_pass_stack.empty()) return;
        ___tracy_emit_zone_end(tracy_pass_stack.pop_back_val());
    };
    PIC.registerAfterPassCallback([end_zone](StringRef PassID, Any, const PreservedAnalyses &) {
        end_zone(PassID);
    });
    PIC.registerAfterPassInvalidatedCallback([end_zone](StringRef PassID, const PreservedAnalyses &) {
        end_zone(PassID);
    });
}
#endif

OptimizationLevel getOptLevel(int optlevel) {
    switch (std::min(std::max(optlevel, 0), 3)) {
        case 0:
            return OptimizationLevel::O0;
        case 1:
            return OptimizationLevel::O1;
        case 2:
            return OptimizationLevel::O2;
        case 3:
            return OptimizationLevel::O3;
    }
    llvm_unreachable("cannot get here!");
}

//This part is also basically stolen from LLVM's PassBuilder.cpp file
static std::optional<std::pair<OptimizationLevel, OptimizationOptions>> parseJuliaPipelineOptions(StringRef name) {
    if (name.consume_front("julia")) {
        auto O = OptimizationLevel::O2;
        auto options = OptimizationOptions::defaults();
        if (!name.empty() && (!name.consume_front("<") || !name.consume_back(">"))) {
            assert(false && "Expected pass options to be enclosed in <>!");
        }
        std::map<StringRef, bool*> option_pointers = {
#define OPTION(name) {#name, &options.name}
            OPTION(lower_intrinsics),
            OPTION(dump_native),
            OPTION(external_use),
            OPTION(llvm_only),
            OPTION(always_inline),
            OPTION(enable_early_simplifications),
            OPTION(enable_early_optimizations),
            OPTION(enable_scalar_optimizations),
            OPTION(enable_loop_optimizations),
            OPTION(enable_vector_pipeline),
            OPTION(remove_ni),
            OPTION(cleanup),
            OPTION(warn_missed_transformations),
            OPTION(sanitize_memory),
            OPTION(sanitize_memory_origins),
            OPTION(sanitize_thread),
            OPTION(sanitize_address),
#undef OPTION
        };
        while (!name.empty()) {
            StringRef option;
            std::tie(option, name) = name.split(';');
            bool enable = !option.consume_front("no_");
            auto it = option_pointers.find(option);
            if (it == option_pointers.end()) {
                if (option.consume_front("level=")) {
                    int level = 2;
                    if (option.getAsInteger(0, level)) {
                        assert(false && "Non-integer passed to julia level!");
                    }
                    switch (std::min(std::max(level, 0), 3)) {
                        case 0:
                            O = OptimizationLevel::O0;
                            break;
                        case 1:
                            O = OptimizationLevel::O1;
                            break;
                        case 2:
                            O = OptimizationLevel::O2;
                            break;
                        case 3:
                            O = OptimizationLevel::O3;
                            break;
                    }
                } else {
                    errs() << "Unable to find julia option '" << option << "'!";
                    assert(false && "Invalid option passed to julia pass!");
                }
            } else {
                *it->second = enable;
            }
        }
        return {{O, options}};
    }
    return std::nullopt;
}

bool verifyLLVMIR(const Module &M) JL_NOTSAFEPOINT {
    JL_TIMING(VERIFY_IR, VERIFY_Module);
    if (verifyModule(M, &errs())) {
        errs() << "Failed to verify module '" << M.getModuleIdentifier() << "', dumping entire module!\n\n";
        errs() << M << "\n";
        return true;
    }
    return false;
}

bool verifyLLVMIR(const Function &F) JL_NOTSAFEPOINT {
    JL_TIMING(VERIFY_IR, VERIFY_Function);
    if (verifyFunction(F, &errs())) {
        errs() << "Failed to verify function '" << F.getName() << "', dumping entire module!\n\n";
        errs() << *F.getParent() << "\n";
        return true;
    }
    return false;
}

bool verifyLLVMIR(const Loop &L) JL_NOTSAFEPOINT {
    JL_TIMING(VERIFY_IR, VERIFY_Loop);
    if (verifyFunction(*L.getHeader()->getParent(), &errs())) {
        errs() << "Failed to verify loop '" << L << "', dumping entire module!\n\n";
        errs() << *L.getHeader()->getModule() << "\n";
        return true;
    }
    return false;
}

// new pass manager plugin

// NOTE: Instead of exporting all the constructors in passes.h we could
// forward the callbacks to the respective passes. LLVM seems to prefer this,
// and when we add the full pass builder having them directly will be helpful.
static void registerCallbacks(PassBuilder &PB) JL_NOTSAFEPOINT {
    auto PIC = PB.getPassInstrumentationCallbacks();
    if (PIC) {
        adjustPIC(*PIC);
    }
    PB.registerPipelineParsingCallback(
        [](StringRef Name, FunctionPassManager &PM,
           ArrayRef<PassBuilder::PipelineElement> InnerPipeline) {
#define FUNCTION_PASS(NAME, CREATE_PASS) if (Name == NAME) { PM.addPass(CREATE_PASS); return true; }
#include "llvm-julia-passes.inc"
#undef FUNCTION_PASS
            if (Name.consume_front("GCInvariantVerifier")) {
                if (Name.consume_front("<") && Name.consume_back(">")) {
                    bool strong = true;
                    if (Name.consume_front("no-")) {
                        strong = false;
                    }
                    if (Name == "strong") {
                        PM.addPass(GCInvariantVerifierPass(strong));
                        return true;
                    }
                }
                return false;
            }
            return false;
        });

    PB.registerPipelineParsingCallback(
        [](StringRef Name, ModulePassManager &PM,
           ArrayRef<PassBuilder::PipelineElement> InnerPipeline) {
#define MODULE_PASS(NAME, CREATE_PASS) if (Name == NAME) { PM.addPass(CREATE_PASS); return true; }
#include "llvm-julia-passes.inc"
#undef MODULE_PASS
            if (Name.consume_front("LowerPTLSPass")) {
                if (Name.consume_front("<") && Name.consume_back(">")) {
                    bool imaging_mode = true;
                    if (Name.consume_front("no-")) {
                        imaging_mode = false;
                    }
                    if (Name == "imaging") {
                        PM.addPass(LowerPTLSPass(imaging_mode));
                        return true;
                    }
                }
                return false;
            }
            if (Name.consume_front("JuliaMultiVersioning")) {
                if (Name.consume_front("<") && Name.consume_back(">")) {
                    bool external_use = true;
                    if (Name.consume_front("no-")) {
                        external_use = false;
                    }
                    if (Name == "external") {
                        PM.addPass(MultiVersioningPass(external_use));
                        return true;
                    }
                }
                return false;
            }
            //Add full pipelines here
            auto julia_options = parseJuliaPipelineOptions(Name);
            if (julia_options) {
                ModulePassManager pipeline;
                buildPipeline(pipeline, nullptr, julia_options->first, julia_options->second);
                PM.addPass(std::move(pipeline));
                return true;
            }
            return false;
        });

    PB.registerPipelineParsingCallback(
        [](StringRef Name, LoopPassManager &PM,
           ArrayRef<PassBuilder::PipelineElement> InnerPipeline) {
#define LOOP_PASS(NAME, CREATE_PASS) if (Name == NAME) { PM.addPass(CREATE_PASS); return true; }
#include "llvm-julia-passes.inc"
#undef LOOP_PASS
            return false;
        });
}

extern "C" JL_DLLEXPORT_CODEGEN
void jl_register_passbuilder_callbacks_impl(void *PB) JL_NOTSAFEPOINT {
    registerCallbacks(*static_cast<PassBuilder*>(PB));
}

extern "C" JL_DLLEXPORT_CODEGEN
::llvm::PassPluginLibraryInfo llvmGetPassPluginInfo() JL_NOTSAFEPOINT {
      return {LLVM_PLUGIN_API_VERSION, "Julia", "1", registerCallbacks};
}

void addTargetPasses(legacy::PassManagerBase *PM, const Triple &triple, TargetIRAnalysis analysis)
{
    PM->add(new TargetLibraryInfoWrapperPass(triple));
    PM->add(createTargetTransformInfoWrapperPass(std::move(analysis)));
}
