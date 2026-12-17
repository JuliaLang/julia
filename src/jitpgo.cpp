// This file is a part of Julia. License is MIT: https://julialang.org/license

// Profile-guided optimization of JIT-compiled code.
//
// The objcache identifies a module by the hash of its unoptimized IR, which is
// the same in every session that compiles the same code. Profiles are keyed by
// that hash, so a profile is only ever applied to the module it was collected
// from, and no function needs to be matched by name across sessions.
//
// JULIA_PGO=gen JULIA_PGO_DIR=<dir>
//   Every module is tagged with JL_PGO_GEN_FLAG, which makes the pipeline
//   instrument it (and gives the instrumented object its own cache entry).
//   A JITLink plugin records where each module's profile data and names are
//   in memory, and at exit the counters of each module are merged into
//   <dir>/<hash>.profdata, an indexed profile that llvm-profdata can read.
//
// JULIA_PGO=use JULIA_PGO_DIR=<dir>
//   Every module with a profile in <dir> is tagged with JL_PGO_USE_FLAG, which
//   makes the pipeline annotate it with that profile. JL_PGO_USE_HASH_FLAG
//   puts the profile's contents into the cache key.
//
// The process has no compiler-rt profile runtime, so value profiling is
// disabled (in both modes, which must agree) and the counters are read from
// JIT memory directly.
//
// JULIA_PGO_VERBOSE=1 prints how many modules were tagged and written.

#include "llvm-version.h"
#include "platform.h"

#include <llvm/ADT/StringExtras.h>
#include <llvm/ExecutionEngine/JITLink/JITLink.h>
#include <llvm/ExecutionEngine/Orc/ObjectLinkingLayer.h>
#include <llvm/ProfileData/InstrProf.h>
#include <llvm/ProfileData/InstrProfReader.h>
#include <llvm/ProfileData/InstrProfWriter.h>
#include <llvm/Support/CommandLine.h>
#include <llvm/Support/FileSystem.h>
#include <llvm/Support/MemoryBuffer.h>
#include <llvm/Support/Path.h>
#include <llvm/Support/SHA1.h>

#include "jitlayers.h"
#include "julia.h"
#include "julia_internal.h"

using namespace llvm;

static bool pgo_verbose() JL_NOTSAFEPOINT
{
    const char *V = getenv("JULIA_PGO_VERBOSE");
    return V && *V && strcmp(V, "0") != 0;
}

static void setLLVMOption(StringRef Name, StringRef Value) JL_NOTSAFEPOINT
{
    auto &Opts = cl::getRegisteredOptions();
    if (cl::Option *O = Opts.lookup(Name))
        O->addOccurrence(0, Name, Value);
    else
        jl_safe_printf("WARNING: JULIA_PGO: LLVM has no option -%s\n", Name.str().c_str());
}

JITPGO::JITPGO(Mode M, std::string Dir) : PGOMode(M), Dir(std::move(Dir)) {}

JITPGO::~JITPGO() = default;

std::unique_ptr<JITPGO> JITPGO::create()
{
    const char *ModeStr = getenv("JULIA_PGO");
    if (!ModeStr || !*ModeStr || strcmp(ModeStr, "0") == 0)
        return nullptr;
    Mode M;
    if (strcmp(ModeStr, "gen") == 0) {
        M = Mode::Gen;
    }
    else if (strcmp(ModeStr, "use") == 0) {
        M = Mode::Use;
    }
    else {
        jl_safe_printf("WARNING: ignoring JULIA_PGO=%s (expected \"gen\" or \"use\")\n",
                       ModeStr);
        return nullptr;
    }
    const char *Dir = getenv("JULIA_PGO_DIR");
    if (!Dir || !*Dir) {
        jl_safe_printf("WARNING: ignoring JULIA_PGO, since JULIA_PGO_DIR is not set\n");
        return nullptr;
    }
    std::unique_ptr<JITPGO> PGO(new JITPGO(M, Dir));
    // Value profiling calls into the compiler-rt profile runtime
    // (__llvm_profile_instrument_target and friends), which we lack. Profile
    // use has to agree, or it expects value sites the profile does not have.
    setLLVMOption("disable-vp", "true");
    if (M == Mode::Gen) {
        if (std::error_code EC = sys::fs::create_directories(Dir)) {
            jl_safe_printf("WARNING: ignoring JULIA_PGO, cannot create %s: %s\n", Dir,
                           EC.message().c_str());
            return nullptr;
        }
    }
    else {
        std::error_code EC;
        for (sys::fs::directory_iterator It(Dir, EC), End; It != End && !EC;
             It.increment(EC)) {
            StringRef Name = sys::path::filename(It->path());
            if (Name.consume_back(".profdata"))
                PGO->Available.insert(Name);
        }
    }
    return PGO;
}

std::string JITPGO::profilePath(const ObjCache::Hash &H) const
{
    SmallString<256> Path(Dir);
    sys::path::append(Path, toHex(H, /*LowerCase=*/true) + ".profdata");
    return std::string(Path);
}

void JITPGO::prepareModule(Module &M, orc::MaterializationResponsibility &MR)
{
    // The hash of the module before it is tagged, which is the same in both modes
    ObjCache::Hash H = ObjCache::hashModule(M);
    if (PGOMode == Mode::Gen) {
        M.addModuleFlag(Module::Warning, JL_PGO_GEN_FLAG, 1);
        NumTagged.fetch_add(1, std::memory_order_relaxed);
        std::lock_guard<std::mutex> Lock(Mutex);
        Pending[&MR] = H;
        return;
    }
    if (!Available.contains(toHex(H, /*LowerCase=*/true)))
        return;
    std::string Path = profilePath(H);
    auto Buf = MemoryBuffer::getFile(Path);
    if (!Buf)
        return;
    auto ProfileHash = SHA1::hash(arrayRefFromStringRef((*Buf)->getBuffer()));
    LLVMContext &Ctx = M.getContext();
    M.addModuleFlag(Module::Warning, JL_PGO_USE_FLAG, MDString::get(Ctx, Path));
    M.addModuleFlag(Module::Warning, JL_PGO_USE_HASH_FLAG,
                    MDString::get(Ctx, toHex(ProfileHash, /*LowerCase=*/true)));
    NumTagged.fetch_add(1, std::memory_order_relaxed);
}

std::optional<ObjCache::Hash> JITPGO::takePending(orc::MaterializationResponsibility &MR)
{
    std::lock_guard<std::mutex> Lock(Mutex);
    auto It = Pending.find(&MR);
    if (It == Pending.end())
        return std::nullopt;
    ObjCache::Hash H = It->second;
    Pending.erase(It);
    return H;
}

class JITPGOPlugin : public orc::ObjectLinkingLayer::Plugin {
    JITPGO &PGO;

    static bool isProfSection(const jitlink::Section &Sec, InstrProfSectKind Kind,
                              Triple::ObjectFormatType OF) JL_NOTSAFEPOINT
    {
        // MachO section names carry the segment name in front
        return Sec.getName().ends_with(
            getInstrProfSectionName(Kind, OF, /*AddSegmentInfo=*/false));
    }

public:
    JITPGOPlugin(JITPGO &PGO) JL_NOTSAFEPOINT : PGO(PGO) {}

    void modifyPassConfig(orc::MaterializationResponsibility &MR, jitlink::LinkGraph &G,
                          jitlink::PassConfiguration &Config) override
    {
        auto H = PGO.takePending(MR);
        if (!H)
            return;
        auto OF = G.getTargetTriple().getObjectFormat();
        // Nothing refers to the profile data and names (the static linker
        // keeps them because of the section they are in), so keep them from
        // being dead-stripped.
        Config.PrePrunePasses.push_back([OF](jitlink::LinkGraph &G) {
            for (auto &Sec : G.sections()) {
                if (!isProfSection(Sec, IPSK_data, OF) && !isProfSection(Sec, IPSK_name, OF))
                    continue;
                for (auto *B : Sec.blocks())
                    G.addAnonymousSymbol(*B, 0, B->getSize(), false, true);
            }
            return Error::success();
        });
        Config.PostFixupPasses.push_back([this, H = *H, OF](jitlink::LinkGraph &G) {
            JITPGO::Regions R;
            for (auto &Sec : G.sections()) {
                decltype(R.Data) *Dst = isProfSection(Sec, IPSK_data, OF) ? &R.Data :
                                        isProfSection(Sec, IPSK_name, OF) ? &R.Names :
                                                                            nullptr;
                if (!Dst)
                    continue;
                for (auto *B : Sec.blocks())
                    Dst->push_back({B->getAddress().toPtr<const char *>(), B->getSize()});
            }
            if (!R.Data.empty()) {
                std::lock_guard<std::mutex> Lock(PGO.Mutex);
                PGO.Collected[H].push_back(std::move(R));
            }
            return Error::success();
        });
    }

    Error notifyFailed(orc::MaterializationResponsibility &MR) override
    {
        PGO.takePending(MR);
        return Error::success();
    }
    Error notifyRemovingResources(orc::JITDylib &JD, orc::ResourceKey K) override
    {
        return Error::success();
    }
    void notifyTransferringResources(orc::JITDylib &JD, orc::ResourceKey DstKey,
                                     orc::ResourceKey SrcKey) override
    {
    }
};

std::unique_ptr<orc::ObjectLinkingLayer::Plugin> JITPGO::createPlugin()
{
    return std::make_unique<JITPGOPlugin>(*this);
}

void JITPGO::writeProfiles()
{
    if (PGOMode != Mode::Gen)
        return;
    std::map<ObjCache::Hash, SmallVector<Regions, 1>> Modules;
    {
        std::lock_guard<std::mutex> Lock(Mutex);
        std::swap(Modules, Collected);
    }
    size_t NumWritten = 0, NumRecords = 0, NumFailed = 0;
    auto Warn = [&](Error E) { consumeError(std::move(E)); };
    using ProfileData = RawInstrProf::ProfileData<uint64_t>;
    for (auto &[H, Instances] : Modules) {
        InstrProfWriter Writer;
        consumeError(Writer.mergeProfileKind(InstrProfKind::IRInstrumentation));
        std::string Path = profilePath(H);
        // Accumulate the counts of earlier sessions
        if (auto Buf = MemoryBuffer::getFile(Path)) {
            auto Reader = IndexedInstrProfReader::create(std::move(*Buf));
            if (Reader) {
                for (const NamedInstrProfRecord &Rec : **Reader) {
                    NamedInstrProfRecord Copy = Rec;
                    Writer.addRecord(std::move(Copy), 1, Warn);
                }
            }
            else {
                consumeError(Reader.takeError());
            }
        }
        for (const Regions &R : Instances) {
            std::string Names;
            for (auto [Ptr, Size] : R.Names)
                Names.append(Ptr, Size);
            InstrProfSymtab Symtab;
            if (Error E = Symtab.create(StringRef(Names))) {
                consumeError(std::move(E));
                NumFailed++;
                continue;
            }
            for (auto [Ptr, Size] : R.Data) {
                for (size_t Off = 0; Off + sizeof(ProfileData) <= Size;
                     Off += sizeof(ProfileData)) {
                    auto *D = reinterpret_cast<const ProfileData *>(Ptr + Off);
                    StringRef Name = Symtab.getFuncOrVarName(D->NameRef);
                    if (Name.empty())
                        continue;
                    // CounterPtr is relative to the start of its record
                    auto *Counters = reinterpret_cast<const uint64_t *>(
                        reinterpret_cast<const char *>(D) + (int64_t)D->CounterPtr);
                    Writer.addRecord(
                        NamedInstrProfRecord(
                            Name, D->FuncHash,
                            std::vector<uint64_t>(Counters, Counters + D->NumCounters)),
                        1, Warn);
                    NumRecords++;
                }
            }
        }
        std::unique_ptr<MemoryBuffer> Out = Writer.writeBuffer();
        // Write to a temporary file and rename it into place, so that a
        // concurrent reader sees either the old or the new profile.
        std::string Tmp = Path + ".tmp" + std::to_string(uv_os_getpid());
        std::error_code EC;
        {
            raw_fd_ostream OS(Tmp, EC, sys::fs::OF_None);
            if (!EC) {
                OS << Out->getBuffer();
                OS.close();
                EC = OS.error();
            }
        }
        if (!EC)
            EC = sys::fs::rename(Tmp, Path);
        if (EC) {
            sys::fs::remove(Tmp);
            NumFailed++;
            continue;
        }
        NumWritten++;
    }
    if (pgo_verbose())
        jl_safe_printf("JULIA_PGO: wrote %zu profiles (%zu function records, %zu failed) to %s\n",
                       NumWritten, NumRecords, NumFailed, Dir.c_str());
}

void JITPGO::printStats()
{
    if (!pgo_verbose())
        return;
    if (PGOMode == Mode::Gen)
        jl_safe_printf("JULIA_PGO: instrumented %zu modules\n",
                       NumTagged.load(std::memory_order_relaxed));
    else
        jl_safe_printf("JULIA_PGO: optimized %zu modules with a profile (%zu profiles in %s)\n",
                       NumTagged.load(std::memory_order_relaxed), (size_t)Available.size(),
                       Dir.c_str());
}
