// This file is a part of Julia. License is MIT: https://julialang.org/license

// Lower intrinsics that expose subtarget information to the language so
// that Julia code can dispatch on CPU features at compile time.
//
// Intrinsics:
// - julia.cpu.have_fma.$typ:  hardware FMA support for $typ (f16/f32/f64).
// - julia.cpu.supports.$feats: all LLVM target features in the comma-separated
//   list $feats (Base.@cpu_supports).
//
// Codegen (intrinsics.cpp) emits these as placeholder calls; this pass
// folds each using the call site's effective MCSubtargetInfo.

#include "llvm-version.h"
#include "llvm-codegen-shared.h"
#include "passes.h"

#include <llvm/ADT/Statistic.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/PassManager.h>
#include <llvm/IR/Verifier.h>
#include <llvm/ADT/StringMap.h>
#include <llvm/CodeGen/TargetSubtargetInfo.h>
#include <llvm/MC/MCSubtargetInfo.h>
#include <llvm/MC/TargetRegistry.h>
#include <llvm/Target/TargetMachine.h>
#include <llvm/Support/Debug.h>

#define DEBUG_TYPE "cpufeatures"

using namespace llvm;

STATISTIC(LoweredWithFMA, "Number of have_fma's that were lowered to true");
STATISTIC(LoweredWithoutFMA, "Number of have_fma's that were lowered to false");
STATISTIC(LoweredCPUSupports, "Number of cpu_supports calls lowered to a constant");

// True iff the triple guarantees FMA without needing multiversioning;
// used by MultiVersioning to skip clone emission for have_fma callers.
std::optional<bool> always_have_fma(Function &intr, const Triple &TT) JL_NOTSAFEPOINT
{
    if (TT.isAArch64()) {
        StringRef typ = intr.getName().substr(strlen("julia.cpu.have_fma."));
        if (typ == "f32" || typ == "f64")
            return true;
        // Half-precision FMA depends on the fullfp16 extension
    }
    return std::nullopt;
}

static bool have_fma(StringRef typ, const MCSubtargetInfo &STI, const Triple &TT) JL_NOTSAFEPOINT
{
    if (TT.isAArch64()) {
        if (typ == "f16")
            return STI.checkFeatures("+fullfp16");
        return typ == "f32" || typ == "f64";
    }
    if (TT.isARM()) {
        // ARMv8.2-A half-precision extension provides vfma.f16
        if (typ == "f16")
            return STI.checkFeatures("+fullfp16");
        // ARM (32-bit): VFPv4 provides FMA on supported types
        if (STI.checkFeatures("+vfp4"))
            return typ == "f32" || typ == "f64";
        if (STI.checkFeatures("+vfp4sp"))
            return typ == "f32";
        return false;
    }
    if (TT.isX86()) {
        if (typ == "f16")
            return STI.checkFeatures("+avx512fp16");
        if (STI.checkFeatures("+fma") || STI.checkFeatures("+fma4"))
            return typ == "f32" || typ == "f64";
        return false;
    }
    if (TT.isRISCV()) {
        if (typ == "f32")
            return STI.checkFeatures("+f");
        if (typ == "f64")
            return STI.checkFeatures("+d");
        if (typ == "f16")
            return STI.checkFeatures("+zfh");
        return false;
    }
    return false;
}

// Whether every name in the comma-separated list `features` is a known feature of
// `STI`'s target that `STI` enables
static bool subtarget_has_features(const MCSubtargetInfo &STI, StringRef features) JL_NOTSAFEPOINT
{
    if (features.empty())
        return false;
    SmallVector<StringRef, 32> names;
    features.split(names, ',');
    std::string query;
    for (StringRef name : names) {
        // checkFeatures aborts on names missing from the feature table
        if (!any_of(STI.getAllProcessorFeatures(), [&](const SubtargetFeatureKV &KV) { return KV.key() == name; }))
            return false;
        if (!query.empty())
            query += ',';
        query += '+';
        query += name;
    }
    return STI.checkFeatures(query);
}

// Per-(CPU, features) MCSubtargetInfo cache, used when the pass runs
// without a TargetMachine (e.g. `opt -passes=CPUFeatures`).
namespace {
struct STIBuilder {
    Triple TT;
    const Target *T = nullptr;
    StringMap<std::unique_ptr<MCSubtargetInfo>> cache;

    explicit STIBuilder(const Triple &TT) JL_NOTSAFEPOINT : TT(TT) {}

    const MCSubtargetInfo *get(const Function &F) JL_NOTSAFEPOINT {
        if (!T) {
            std::string Err;
            T = TargetRegistry::lookupTarget("", TT, Err);
            if (!T)
                return nullptr;
        }
        StringRef CPU = F.getFnAttribute("target-cpu").getValueAsString();
        StringRef FS = F.getFnAttribute("target-features").getValueAsString();
        SmallString<256> key(CPU);
        key += '\0';
        key += FS;
        auto &slot = cache[key];
        if (!slot) {
            slot.reset(T->createMCSubtargetInfo(TT, CPU, FS));
        }
        return slot.get();
    }
};
}

static const MCSubtargetInfo *getFunctionSubtarget(const Function &F, const TargetMachine *TM, STIBuilder &fallback) JL_NOTSAFEPOINT
{
    if (TM)
        return TM->getSubtargetImpl(F);
    return fallback.get(F);
}

static bool lowerCPUFeatures(Module &M, const TargetMachine *TM) JL_NOTSAFEPOINT
{
    Triple TT = Triple(M.getTargetTriple());
    SmallVector<Instruction*, 6> Materialized;
    STIBuilder fallback(TT);

    for (auto &F : M.functions()) {
        StringRef FN = F.getName();

        if (FN.starts_with("julia.cpu.have_fma.")) {
            StringRef typ = FN.substr(strlen("julia.cpu.have_fma."));
            for (Use &U : F.uses()) {
                CallInst *I = cast<CallInst>(U.getUser());
                const MCSubtargetInfo *STI = getFunctionSubtarget(*I->getFunction(), TM, fallback);
                bool result = STI && have_fma(typ, *STI, TT);
                if (result)
                    ++LoweredWithFMA;
                else
                    ++LoweredWithoutFMA;
                I->replaceAllUsesWith(ConstantInt::get(I->getType(), result ? 1 : 0));
                Materialized.push_back(I);
            }
        }
        else if (FN.starts_with("julia.cpu.supports.")) {
            StringRef feats = FN.substr(strlen("julia.cpu.supports."));
            for (Use &U : F.uses()) {
                CallInst *I = cast<CallInst>(U.getUser());
                const MCSubtargetInfo *STI = getFunctionSubtarget(*I->getFunction(), TM, fallback);
                bool result = STI && subtarget_has_features(*STI, feats);
                ++LoweredCPUSupports;
                I->replaceAllUsesWith(ConstantInt::get(I->getType(), result ? 1 : 0));
                Materialized.push_back(I);
            }
        }
        if (TT.isAArch64()) {
        Attribute FSAttr = F.getFnAttribute("target-features");
        StringRef FS =
            FSAttr.isValid() ? FSAttr.getValueAsString() : jl_ExecutionEngine->getTargetFeatureString();
        SmallVector<StringRef, 128> Features;
        FS.split(Features, ',');
        for (StringRef Feature : Features) {
            if (Feature == "sve")
                F.addFnAttr(llvm::Attribute::getWithVScaleRangeArgs(M.getContext(), 1, 16)); //Hardcode for now
        }
        }
    }

    if (Materialized.empty())
        return false;
    for (auto I : Materialized)
        I->eraseFromParent();
#ifdef JL_VERIFY_PASSES
    assert(!verifyLLVMIR(M));
#endif
    return true;
}

PreservedAnalyses CPUFeaturesPass::run(Module &M, ModuleAnalysisManager &AM)
{
    if (lowerCPUFeatures(M, TM))
        return PreservedAnalyses::allInSet<CFGAnalyses>();
    return PreservedAnalyses::all();
}
