// This file is a part of Julia. License is MIT: https://julialang.org/license
#include "objcache.h"

#include <chrono>
#include <thread>

#include <llvm/Support/Endian.h>
#include <llvm/Support/FileSystem.h>
#include <llvm/Support/SHA1.h>
#include <llvm/Support/SmallVectorMemoryBuffer.h>
#include <llvm/Support/xxhash.h>

#include <jl_codegen_hash.inc>
#include "jitlayers.h"
#include "julia.h"
#include "julia_internal.h"

#ifdef __linux__
#include <sys/syscall.h>
#include <unistd.h>
#endif

namespace endian = llvm::support::endian;
using endianness = llvm::endianness;

static constexpr int OBJCACHE_SCHEMA = 1;

// part of every key, so that builds with another value format can share the database
static constexpr uint8_t OBJCACHE_VALUE_FORMAT = 2;

// Skip atime refreshes when the existing access time is within this many
// nanoseconds of the new one, to avoid excessive LRU bookkeeping writes.
static constexpr int64_t OBJCACHE_ATIME_GRANULARITY = 300;

static uint64_t parseEnvU64(const char *Name, uint64_t Default)
{
    const char *S = getenv(Name);
    if (!S || !*S)
        return Default;
    char *End;
    unsigned long long V = strtoull(S, &End, 0);
    if (*End != '\0') {
        fprintf(stderr, "objcache: invalid value for %s: %s\n", Name, S);
        return Default;
    }
    return (uint64_t)V;
}

// We'll use a smaller default cache size on 32 bit, since we have a lot less
// address space to spare.
#ifdef _P64
static constexpr size_t OBJCACHE_DEFAULT_CAPACITY = 512 << 20;
#else
static constexpr size_t OBJCACHE_DEFAULT_CAPACITY = 32 << 20;
#endif
static const size_t OBJCACHE_CAPACITY =
    parseEnvU64("JULIA_OBJCACHE_CAPACITY", OBJCACHE_DEFAULT_CAPACITY);

static constexpr size_t OBJCACHE_EVICT_PAGE_BUDGET = 128;
static constexpr size_t OBJCACHE_EVICT_ENTRY_BUDGET = 64;
static constexpr size_t OBJCACHE_EVICT_MAX_ENTRY_PAGES = 8192;
static constexpr size_t OBJCACHE_PRUNE_ENTRY_BUDGET = 256;

static size_t objectPageEstimate(size_t Bytes, size_t PageSize) JL_NOTSAFEPOINT
{
    return Bytes / PageSize + 4;
}

static FILE *getLogFile()
{
    const char *Path = getenv("JULIA_OBJCACHE_LOG");
    if (!Path)
        return nullptr;
    FILE *F = fopen(Path, "a");
    if (!F) {
        jl_safe_printf("objcache: failed to open log file %s\n", Path);
        return nullptr;
    }
    return F;
}

static FILE *LogFile = getLogFile();

// Linux LMDB uses robust process-shared mutexes to recover locks after an
// owner dies. QEMU user mode returns ENOSYS for both robust-list syscalls,
// but glibc still allows creating these mutexes, leaving dead owners' locks
// unrecoverable. Query the current thread without changing libc's robust list.
static bool robustMutexesAvailable() JL_NOTSAFEPOINT
{
#ifdef __linux__
    void *head = nullptr;
    size_t len = 0;
    return syscall(SYS_get_robust_list, 0, &head, &len) == 0;
#else
    return true;
#endif
}

static std::optional<std::string> getCachePath() JL_CANSAFEPOINT
{
    // Useful to be able to override the objcache path for testing, or to use
    // the cache during bootstrapping.
    if (const char *P = getenv("JULIA_OBJCACHE_PATH"))
        return {P};
    if (jl_base_module == nullptr)
        return {};
    jl_value_t *DepotPath = jl_get_global(jl_base_module, jl_symbol("DEPOT_PATH"));
    if (!DepotPath || !jl_is_array(DepotPath) || jl_array_len(DepotPath) < 1)
        return {};
    jl_value_t *DepotStr = jl_array_ptr_ref(DepotPath, 0);
    if (!jl_is_string(DepotStr))
        return {};

    // LMDB 1.0 cannot open data files created by LMDB 0.9, so use a
    // different directory than the LMDB 0.9 based versions of this code.
    // LMDB's data and lock layouts depend on the target ABI (including word
    // size and libc mutex layout). Separate targets that share a depot.
    return (llvm::Twine(jl_string_ptr(DepotStr)) + "/cache/v" +
            llvm::Twine(JULIA_VERSION_MAJOR) + "." + llvm::Twine(JULIA_VERSION_MINOR) +
            "/objcache-lmdb1/" + jl_ExecutionEngine->getTargetTriple().str())
        .str();
}

// Errors that mean the database is damaged, which MDB_NOSYNC allows after a system
// crash. MDB_BAD_TXN is one: mdb_cursor_init discards the error from reading a named
// database's root, and the next operation only sees the failed transaction.
static bool isFatalMDB(int Err) JL_NOTSAFEPOINT
{
    return Err == MDB_CORRUPTED || Err == MDB_PAGE_NOTFOUND || Err == MDB_PANIC ||
           Err == MDB_INVALID || Err == MDB_PROBLEM || Err == MDB_BAD_TXN;
}

// The first fatal LMDB error, which disables the cache for the rest of the process.
static std::atomic<int> Damaged = 0;
// LMDB frees its copy when mdb_env_open fails. Never destroyed, as the writer thread
// can outlive static destructors.
static std::string &DBPath = *new std::string;

#define checkMDB(Err) (checkMDB_(Err, __LINE__))

static int checkMDB_(int Err, int Line) JL_NOTSAFEPOINT
{
    if (Err == 0)
        return Err;
    if (!isFatalMDB(Err)) {
        jl_safe_printf("objcache error (%d): %s\n", Line, mdb_strerror(Err));
        return Err;
    }
    // Other processes may still have the database open, so leave removal to the user.
    int Expected = 0;
    if (Damaged.compare_exchange_strong(Expected, Err, memory_order_relaxed))
        jl_safe_printf("objcache: the database in %s appears to be corrupted (for example "
                       "by a system crash), so the cache is disabled; if this message "
                       "persists, remove that directory (%s)\n",
                       DBPath.c_str(), mdb_strerror(Err));
    return Err;
}

class MDBTxn {
public:
    MDBTxn() JL_NOTSAFEPOINT = default;
    MDBTxn(MDB_env *Env, unsigned Flags = 0) JL_NOTSAFEPOINT
    {
        if (checkMDB(mdb_txn_begin(Env, nullptr, Flags, &Txn)))
            Txn = nullptr;
    }
    ~MDBTxn() JL_NOTSAFEPOINT
    {
        if (Txn)
            mdb_txn_abort(Txn);
    }
    MDBTxn(const MDBTxn &) = delete;
    MDBTxn &operator=(const MDBTxn &) = delete;
    MDBTxn(MDBTxn &&RHS) JL_NOTSAFEPOINT
        : Txn(std::exchange(RHS.Txn, nullptr)), NewPages(RHS.NewPages) {}
    MDBTxn &operator=(MDBTxn &&RHS) JL_NOTSAFEPOINT
    {
        std::swap(Txn, RHS.Txn);
        std::swap(NewPages, RHS.NewPages);
        return *this;
    }
    void abort() JL_NOTSAFEPOINT
    {
        mdb_txn_abort(Txn);
        Txn = nullptr;
    }
    int commit() JL_NOTSAFEPOINT
    {
        int Ret = mdb_txn_commit(Txn);
        Txn = nullptr;
        return Ret;
    }
    MDB_txn *Txn{};
    size_t NewPages{}; // most pages that the writes so far can have added to the file
};

template<typename T>
MDB_val mdbVal(T &x) JL_NOTSAFEPOINT
{
    return {sizeof x, (void *)&x};
}

namespace {
class MDBMemoryBuffer : public llvm::MemoryBuffer {
public:
    MDBMemoryBuffer(MDBTxn Txn, llvm::StringRef Data) JL_NOTSAFEPOINT : Txn(std::move(Txn))
    {
        init(Data.begin(), Data.end(), false);
    }
    BufferKind getBufferKind() const override { return MemoryBuffer_MMap; }

private:
    MDBTxn Txn;
};
} // anonymous namespace

void ObjCache::initDB()
{
    // Read DEPOT_PATH before taking ObjCache::Lock so we can enter a GC-unsafe
    // region to read the global.
    jl_task_t *ct = jl_current_task;
    int8_t gc_state = jl_gc_unsafe_enter(ct->ptls);
    const char *Enable = getenv("JULIA_OBJCACHE");
    auto CachePath = getCachePath();
    jl_gc_unsafe_leave(ct->ptls, gc_state);

    std::unique_lock<std::mutex> Lock{Mutex};
    int OpenErr;

    if (Initialized.load(memory_order_acquire))
        return;

    if (Exiting.load(memory_order_acquire) ||
        !CachePath || (Enable && !strcmp(Enable, "0")))
        goto done;

    // Exiting processes with no live tasks can have mmap()ped files, which
    // triggers an assertion in rr if another process does a writev() to the fd.
    if (jl_running_under_rr(0))
        goto done;

    if (!robustMutexesAvailable()) {
        DisabledNotice = "robust mutex support could not be verified";
        goto done;
    }

    DBPath = std::move(*CachePath);
    llvm::sys::fs::create_directories(DBPath);
    if (checkMDB(mdb_env_create(&Env))) {
        Env = nullptr;
        goto done;
    }
    checkMDB(mdb_env_set_maxreaders(Env, 510));
    checkMDB(mdb_env_set_maxdbs(Env, 128));
    checkMDB(mdb_env_set_mapsize(Env, OBJCACHE_CAPACITY * 2));
    OpenErr = mdb_env_open(Env, DBPath.c_str(), MDB_NOSYNC | MDB_NOTLS, 0640);
    if (int Err = OpenErr) {
        // These are expected conditions, not errors: record them so the
        // REPL banner can explain why the cache is disabled.
        if (Err == MDB_REMOTE_FS)
            DisabledNotice = "the cache directory is on a network, cluster or FUSE "
                             "filesystem (JULIA_OBJCACHE_PATH can name a local directory)";
        else if (Err == MDB_PIDNS_MISMATCH)
            DisabledNotice = "it is in use by a process in a different pid namespace";
        // The data file was written by another LMDB version, or the lock region
        // was set up by an LMDB build with another version, lock layout or lock
        // backend (Apple and BSD builds used SysV semaphores or pthread mutexes
        // before flock() locks). A lock region mismatch lasts only while the
        // other build has it open.
        else if (Err == MDB_VERSION_MISMATCH)
            DisabledNotice = "it was created by, or is in use by, an incompatible build of LMDB";
        else if (Err == ENOSPC)
            DisabledNotice = "no space is left for its lock files";
        // EPERM/EACCES: sandboxes (e.g. sandbox-exec on macOS CI) may deny
        // access to the lock files LMDB uses; the cache cannot work in
        // such environments, so disable it quietly.
        else if (Err != ENOENT && Err != EPERM && Err != EACCES)
            checkMDB(Err);
        mdb_env_close(Env);
        goto cleanup;
    }

    // Every process starts here on its first lookup, so only take LMDB's
    // cross-process write lock when the databases still need to be created:
    // writers in other processes can hold it for a long time.
    for (unsigned TxnFlags : {(unsigned)MDB_RDONLY, 0u}) {
        MDBTxn Txn{Env, TxnFlags};
        if (!Txn.Txn)
            goto cleanup_env;
        unsigned DbiFlags = TxnFlags & MDB_RDONLY ? 0 : MDB_CREATE;
        int Err = mdb_dbi_open(Txn.Txn, "objcache", DbiFlags, &ObjCacheDbi);
        if (!Err)
            Err = mdb_dbi_open(Txn.Txn, "objmeta", DbiFlags, &ObjMetaDbi);
        if (Err == MDB_NOTFOUND && (TxnFlags & MDB_RDONLY))
            continue;
        if (checkMDB(Err))
            goto cleanup_env;

        MDB_stat Stat;
        if (checkMDB(mdb_stat(Txn.Txn, ObjCacheDbi, &Stat)))
            goto cleanup_env;
        PageSize = Stat.ms_psize;

        int Version = OBJCACHE_SCHEMA;
        MDB_val Key = mdbVal("schema");
        MDB_val Ver = mdbVal(Version);
        if (TxnFlags & MDB_RDONLY)
            Err = mdb_get(Txn.Txn, ObjMetaDbi, &Key, &Ver);
        else
            Err = mdb_put(Txn.Txn, ObjMetaDbi, &Key, &Ver, MDB_NOOVERWRITE);
        if (Err == MDB_NOTFOUND && (TxnFlags & MDB_RDONLY))
            continue;
        if (Err && Err != MDB_KEYEXIST) {
            checkMDB(Err);
            goto cleanup_env;
        }
        if (Ver.mv_size != sizeof Version || memcmp(Ver.mv_data, &Version, sizeof Version))
            goto cleanup_env;

        // Committing (also a read-only transaction) keeps the database
        // handles open for the environment.
        if (checkMDB(Txn.commit()))
            goto cleanup_env;
        break;
    }

#ifndef __clang_gcanalyzer__
    uv_thread_create(
        &WriterThread,
        [](void *arg) {
            auto *OC = static_cast<ObjCache *>(arg);
            OC->writerThread();
            OC->WriterExited.store(true, memory_order_release);
        },
        this);
#endif
    Started = true;
    goto done;

cleanup_env:
    mdb_env_close(Env);
cleanup:
    Env = nullptr;
done:
    Initialized.store(true, memory_order_release);
}

ObjCache::~ObjCache()
{
    if (!Env)
        return;
    mdb_dbi_close(Env, ObjCacheDbi);
    mdb_dbi_close(Env, ObjMetaDbi);
    mdb_env_close(Env);
}

bool ObjCache::enqueue(const Hash &H, std::unique_ptr<llvm::MemoryBuffer> Obj) JL_NOTSAFEPOINT
{
    {
        std::unique_lock<std::mutex> Lock{Mutex};
        if (Damaged.load(memory_order_relaxed))
            return false;
        ObjQueue.push_back({H, std::move(Obj)});
    }
    QueueCond.notify_one();
    return true;
}

void ObjCache::enqueueHit(const Hash &H, const StoredValue &Val) JL_NOTSAFEPOINT
{
    enqueue(H, nullptr);
    for (auto &Piece : Val.Pieces)
        enqueue(Piece, nullptr);
}

MDBTxn ObjCache::beginTxn(unsigned Flags) JL_NOTSAFEPOINT
{
    return MDBTxn{Env, Flags};
}

static std::atomic<size_t> NWrite = 0, NRead = 0, NMiss = 0, NHit = 0, NEvicted = 0;

// what the code generated from any IR depends on
static void hashCodegen(llvm::SHA1 &Hasher) JL_NOTSAFEPOINT
{
    Hasher.update(LLVM_VERSION_STRING);
    Hasher.update(JL_CODEGEN_SRC_HASH);
    Hasher.update(jl_gc_image_abi());
    // Compiled code needs to have the same jl_tls_offset value as the running
    // process (see LowerPTLSPass).
    Hasher.update({(uint8_t *)&jl_tls_offset, sizeof jl_tls_offset});
}

static ObjCache::Hash hashModule(const llvm::Module &M) JL_NOTSAFEPOINT
{
    llvm::raw_null_ostream OS;
    llvm::BitcodeWriter BW{OS};
    llvm::ModuleHash ModHash;
    llvm::SHA1 Hasher;

    BW.writeModule(M, false, nullptr, true, &ModHash);
    // These are mandatory to get a valid hash.
    BW.writeSymtab();
    BW.writeStrtab();

    Hasher.update(OBJCACHE_VALUE_FORMAT);
    hashCodegen(Hasher);
    Hasher.update({(uint8_t *)&ModHash[0], sizeof ModHash});
    return Hasher.final();
}

/*
 * The objcache is stored using two LMDB databases.  The "objcache" database
 * contains an entry for every cached object, with the key being an objkey
 * (O\0<hash>) and the value being the object file contents and their checksum
 * (LMDB does not notice when a system crash damages a value).  The "objmeta"
 * database contains two entries for every cached object, an objkey with the
 * access time (up-to-date to within OBJCACHE_ATIME_GRANULARITY seconds), and a
 * metakey (M\0<big endian time><hash>) with an empty value.  The purpose of
 * having two types of keys in the objmeta database is to make the two
 * fundamental operations fast:
 * - Given an hash, update or delete the access time.
 * - Retrieve the hashes of the N least recently used cache entries.
 *
 * objcache
 *   ObjKey(Hash1) => <data><checksum>
 *   ObjKey(Hash2) => <data><checksum>
 *
 * LMDB needs contiguous pages for a large value. Once the file can't grow any more, its
 * free pages are scattered, so a large value is then stored in pieces of one page each:
 *   ObjKey(Hash3)           => <tag><big endian size><checksum>
 *   ObjKey(piece hash 0)    => <data><checksum>
 *   ObjKey(piece hash 1)    => <data><checksum>
 * Each piece has its own access time, and may be evicted without the others.
 *
 * objmeta
 *   MetaKey(ATime2, Hash2)
 *   MetaKey(ATime1, Hash1)
 *   ObjKey(Hash1)          => ATime1
 *   ObjKey(Hash2)          => ATime2
 */

constexpr size_t OBJKEY_SIZE = 2 + sizeof(ObjCache::Hash);
constexpr size_t METAKEY_SIZE = 2 + sizeof(int64_t) + sizeof(ObjCache::Hash);

constexpr char OBJKEY_TAG = 'O';
constexpr char METAKEY_TAG = 'M';

static std::array<uint8_t, OBJKEY_SIZE> toObjKey(const ObjCache::Hash &Hash) JL_NOTSAFEPOINT
{
    std::array<uint8_t, OBJKEY_SIZE> Ret;
    Ret[0] = OBJKEY_TAG;
    Ret[1] = 0;
    memcpy(Ret.begin() + 2, Hash.begin(), Hash.size());
    return Ret;
}

static std::array<uint8_t, METAKEY_SIZE> toMetaKey(int64_t Time,
                                                   const ObjCache::Hash &Hash) JL_NOTSAFEPOINT
{
    std::array<uint8_t, METAKEY_SIZE> Ret;
    Ret[0] = METAKEY_TAG;
    Ret[1] = 0;
    endian::write(Ret.begin() + 2, Time, endianness::big);
    memcpy(Ret.begin() + 2 + sizeof Time, Hash.begin(), Hash.size());
    return Ret;
}

static std::pair<int64_t, ObjCache::Hash> fromMetaKey(const char *Key) JL_NOTSAFEPOINT
{
    assert(Key[0] == METAKEY_TAG && Key[1] == 0);
    ObjCache::Hash Hash;
    auto Time = endian::read<int64_t>(Key + 2, endianness::big);
    memcpy(Hash.begin(), Key + 2 + sizeof Time, sizeof Hash);
    return {Time, Hash};
}

int ObjCache::lookup(MDBTxn &Txn, const Hash &H, llvm::StringRef &Data) JL_NOTSAFEPOINT
{
    auto ObjKey = toObjKey(H);
    MDB_val Key = mdbVal(ObjKey);
    MDB_val Val;
    if (int Err = mdb_get(Txn.Txn, ObjCacheDbi, &Key, &Val))
        return Err;
    uint64_t Sum;
    if (Val.mv_size < sizeof Sum)
        return MDB_NOTFOUND;
    Data = {(const char *)Val.mv_data, Val.mv_size - sizeof Sum};
    memcpy(&Sum, Data.end(), sizeof Sum);
    return llvm::xxh3_64bits(Data) == Sum ? 0 : MDB_NOTFOUND;
}

static ObjCache::Hash hashPiece(const ObjCache::Hash &H, uint64_t Index) JL_NOTSAFEPOINT
{
    llvm::SHA1 Hasher;
    Hasher.update(llvm::StringRef("JLPC\0", 5));
    Hasher.update(H);
    uint8_t I[sizeof Index];
    endian::write(I, Index, endianness::big);
    Hasher.update(I);
    return Hasher.final();
}

namespace {
// stored under the key of a value that is in pieces
struct PiecesHead {
    ObjCache::Hash Tag; // specific to this key, so no other value starts with it
    uint8_t Size[sizeof(uint64_t)];
    uint8_t Sum[sizeof(uint64_t)]; // of the whole value, in case the pieces come from different writes
    PiecesHead(const ObjCache::Hash &H, llvm::StringRef Val) JL_NOTSAFEPOINT : Tag(hashPiece(H, UINT64_MAX))
    {
        endian::write(Size, uint64_t(Val.size()), endianness::big);
        endian::write(Sum, uint64_t(llvm::xxh3_64bits(Val)), endianness::big);
    }
};
} // anonymous namespace

int ObjCache::readValue(MDBTxn &Txn, const Hash &H, StoredValue &Val) JL_NOTSAFEPOINT
{
    if (int Err = lookup(Txn, H, Val.Data))
        return Err;
    PiecesHead Head(H, {});
    if (Val.Data.size() != sizeof Head || memcmp(Val.Data.data(), &Head.Tag, sizeof Head.Tag))
        return 0;
    memcpy(&Head, Val.Data.data(), sizeof Head);
    uint64_t Size = endian::read<uint64_t>(Head.Size, endianness::big);
    while (Val.Joined.size() < Size) {
        Val.Pieces.push_back(hashPiece(H, Val.Pieces.size()));
        llvm::StringRef Piece;
        if (int Err = lookup(Txn, Val.Pieces.back(), Piece))
            return Err;
        if (Piece.empty())
            return MDB_NOTFOUND;
        Val.Joined.append(Piece.begin(), Piece.end());
    }
    if (Val.Joined.size() != Size)
        return MDB_NOTFOUND;
    Val.Data = {Val.Joined.data(), Val.Joined.size()};
    if (llvm::xxh3_64bits(Val.Data) != endian::read<uint64_t>(Head.Sum, endianness::big))
        return MDB_NOTFOUND;
    return 0;
}

ObjCache::Hash ObjCache::envDigest(llvm::StringRef CPU, llvm::StringRef Features)
{
    llvm::SHA1 Hasher;
    hashCodegen(Hasher);
    // the options that change the IR of the same code (CPU and features are module flags)
    int8_t Opts[] = {jl_options.opt_level, jl_options.opt_level_min, jl_options.debug_level,
                     jl_options.check_bounds, jl_options.can_inline, jl_options.fast_math,
                     jl_options.polly, jl_options.depwarn, (int8_t)jl_is_debugbuild()};
    Hasher.update({(uint8_t *)Opts, sizeof Opts});
    Hasher.update({(uint8_t *)&jl_default_cgparams, sizeof jl_default_cgparams});
    uint64_t Len = CPU.size();
    Hasher.update({(uint8_t *)&Len, sizeof Len});
    Hasher.update(CPU);
    Hasher.update(Features);
    return Hasher.final();
}

std::unique_ptr<llvm::MemoryBuffer> ObjCache::getByKey(const Hash &Key)
{
    if (!Initialized.load(memory_order_acquire) || !isEnabled())
        return nullptr;
    MDBTxn Txn = beginTxn(MDB_RDONLY);
    if (!Txn.Txn)
        return nullptr;
    StoredValue Val;
    if (int Err = readValue(Txn, Key, Val)) {
        if (Err != MDB_NOTFOUND)
            checkMDB(Err);
        return nullptr;
    }
    // copied: the code may be linked much later, and an open read transaction keeps the
    // writer from reusing pages
    auto Buf = llvm::MemoryBuffer::getMemBufferCopy(Val.Data);
    Txn.abort();
    enqueueHit(Key, Val);
    NHit.fetch_add(1, memory_order_relaxed);
    NRead.fetch_add(Buf->getBufferSize(), memory_order_relaxed);
    return Buf;
}

std::unique_ptr<llvm::MemoryBuffer> ObjCache::get(llvm::Module &M, CompileFn Compile,
                                                  std::optional<Hash> *KeyOut) JL_CANSAFEPOINT_ENTER_LEAVE
{
    auto doCompile = [&]() JL_CANSAFEPOINT_ENTER_LEAVE
        -> std::unique_ptr<llvm::MemoryBuffer> {
#ifndef __clang_gcanalyzer__
        return Compile();
#else
        return nullptr;
#endif
    };

    if (!Initialized.load(memory_order_acquire))
        initDB();

    if (!isEnabled())
        return doCompile();

    size_t Weight = 0;
    if (LogFile) {
        for (auto &F : M.functions())
            for (auto &BB : F)
                Weight += BB.size();
    }

    uint64_t LookupStart = jl_hrtime();

    auto Hash = hashModule(M);
    if (KeyOut)
        *KeyOut = Hash;

    MDBTxn Txn = beginTxn(MDB_RDONLY);
    if (!Txn.Txn)
        return doCompile();

    StoredValue Val;
    if (int Err = readValue(Txn, Hash, Val)) {
        if (Err != MDB_NOTFOUND) {
            checkMDB(Err);
            return doCompile();
        }
        Txn.abort();

        double LookupMs = (jl_hrtime() - LookupStart) / 1.0e6;

        NMiss.fetch_add(1, memory_order_relaxed);
        uint64_t CompileStart = jl_hrtime();
        auto Obj = doCompile();
        double CompileMs = (jl_hrtime() - CompileStart) / 1.0e6;
        if (!Obj)
            return nullptr;

        if (LogFile) {
            std::unique_lock<std::mutex> Lock{LogMutex};
            fprintf(LogFile, "lookup,%s,%.3f,miss,%.3f,%zu,%zu\n",
                    llvm::toHex(Hash, true).c_str(), LookupMs, CompileMs,
                    Obj->getBufferSize(), Weight);
        }

        enqueue(Hash, llvm::MemoryBuffer::getMemBufferCopy(Obj->getBuffer()));

        return Obj;
    }

    enqueueHit(Hash, Val);

    std::unique_ptr<llvm::MemoryBuffer> Buf;
    if (Val.Pieces.empty())
        Buf = std::make_unique<MDBMemoryBuffer>(std::move(Txn), Val.Data);
    else
        Buf = std::make_unique<llvm::SmallVectorMemoryBuffer>(std::move(Val.Joined),
                                                              /*RequiresNullTerminator=*/false);
    NHit.fetch_add(1, memory_order_relaxed);
    NRead.fetch_add(Buf->getBufferSize(), memory_order_relaxed);

    double LookupMs = (jl_hrtime() - LookupStart) / 1.0e6;
    if (LogFile) {
        std::unique_lock<std::mutex> Lock{LogMutex};
        fprintf(LogFile, "lookup,%s,%.3f,hit,%zu,%zu\n", llvm::toHex(Hash, true).c_str(),
                LookupMs, Buf->getBufferSize(), Weight);
    }

    return Buf;
}

// Domain-separate KV entries from module-hash entries: the latter hash raw
// bitcode, the former hash a tagged (namespace, key) frame.
static ObjCache::Hash hashKVKey(const char *Ns, const uint8_t *Key,
                                size_t KeyLen) JL_NOTSAFEPOINT
{
    llvm::SHA1 Hasher;
    Hasher.update(llvm::StringRef("JLKV\0", 5));
    Hasher.update(OBJCACHE_VALUE_FORMAT);
    uint64_t NsLen = strlen(Ns);
    uint8_t Len[sizeof NsLen];
    endian::write(Len, NsLen, endianness::big);
    Hasher.update(Len);
    Hasher.update(llvm::StringRef(Ns, NsLen));
    Hasher.update({Key, KeyLen});
    return Hasher.final();
}

jl_value_t *ObjCache::kvGet(const char *Ns, const uint8_t *Key,
                            size_t KeyLen) JL_CANSAFEPOINT_ENTER_LEAVE
{
    return kvView(Ns, Key, KeyLen, [](StringRef Val) JL_CANSAFEPOINT {
        jl_array_t *Ret = jl_alloc_array_1d(jl_array_uint8_type, Val.size());
        memcpy(jl_array_data(Ret, uint8_t), Val.data(), Val.size());
        return (jl_value_t *)Ret;
    });
}

jl_value_t *ObjCache::kvView(const char *Ns, const uint8_t *Key, size_t KeyLen,
                             UseFn Use) JL_CANSAFEPOINT_ENTER_LEAVE
{
    if (!Initialized.load(memory_order_acquire))
        initDB();
    if (!isEnabled())
        return jl_nothing;

    auto Hash = hashKVKey(Ns, Key, KeyLen);

    jl_value_t *Ret = nullptr;
    size_t Size;
    StoredValue Val;
    {
        MDBTxn Txn = beginTxn(MDB_RDONLY);
        if (!Txn.Txn)
            return jl_nothing;

        if (int Err = readValue(Txn, Hash, Val)) {
            if (Err != MDB_NOTFOUND)
                checkMDB(Err);
            return jl_nothing;
        }

        // Use the memory map while the read transaction is alive.
        // This can run GC, which is fine: LMDB read txns only
        // pin a snapshot, they hold no lock that Julia code can contend on.
        Size = Val.Data.size();
        JL_GC_PUSH1(&Ret);
        jl_task_t *ct = jl_current_task;
        int8_t gc_state = jl_gc_unsafe_enter(ct->ptls);
        Ret = Use(Val.Data);
        jl_gc_unsafe_leave(ct->ptls, gc_state);
        JL_GC_POP();
    }
    NHit.fetch_add(1, memory_order_relaxed);
    NRead.fetch_add(Size, memory_order_relaxed);

    enqueueHit(Hash, Val);

    return Ret;
}

int64_t ObjCache::kvATime(const char *Ns, const uint8_t *Key, size_t KeyLen)
    JL_CANSAFEPOINT_ENTER_LEAVE
{
    if (!Initialized.load(memory_order_acquire))
        initDB();
    if (!isEnabled())
        return -1;
    auto ObjKey = toObjKey(hashKVKey(Ns, Key, KeyLen));
    MDBTxn Txn = beginTxn(MDB_RDONLY);
    if (!Txn.Txn)
        return -1;
    MDB_val MKey = mdbVal(ObjKey);
    MDB_val Data;
    if (int Err = mdb_get(Txn.Txn, ObjMetaDbi, &MKey, &Data)) {
        if (Err != MDB_NOTFOUND)
            checkMDB(Err);
        return -1;
    }
    int64_t Time;
    assert(Data.mv_size == sizeof Time);
    memcpy(&Time, Data.mv_data, sizeof Time);
    return Time;
}

int ObjCache::kvPut(const char *Ns, const uint8_t *Key, size_t KeyLen,
                    const uint8_t *Val, size_t ValLen) JL_CANSAFEPOINT_ENTER_LEAVE
{
    if (!Initialized.load(memory_order_acquire))
        initDB();
    if (!isEnabled())
        return 0;

    auto Hash = hashKVKey(Ns, Key, KeyLen);
    auto Buf = llvm::MemoryBuffer::getMemBufferCopy(
        llvm::StringRef((const char *)Val, ValLen));
    return enqueue(Hash, std::move(Buf));
}

int ObjCache::putNow(const Hash &Hash, StringRef Val, std::optional<StringRef> Old)
{
    MDBTxn Txn{Env};
    if (!Txn.Txn || !maybeEvictLRU(Txn, Val.size()))
        return 0;
    if (Old) {
        StoredValue Cur;
        int Err = readValue(Txn, Hash, Cur);
        if (Err != 0 && Err != MDB_NOTFOUND) {
            checkMDB(Err);
            return 0;
        }
        if ((Err == 0 ? Cur.Data : StringRef()) != *Old)
            return -1;
    }
    uv_timeval_t Tv;
    uv_gettimeofday(&Tv);
    if (!writeValue(Txn, Hash, Val, Tv.tv_sec))
        return 0;
    NWrite.fetch_add(Val.size(), memory_order_relaxed);
    return checkMDB(Txn.commit()) == 0;
}

int ObjCache::kvPutSync(const char *Ns, const uint8_t *Key, size_t KeyLen,
                        const uint8_t *Val, size_t ValLen, bool Check, const uint8_t *Old,
                        size_t OldLen) JL_CANSAFEPOINT_ENTER_LEAVE
{
    if (!Initialized.load(memory_order_acquire))
        initDB();
    if (!isEnabled() || PutTimedOut.load(memory_order_relaxed))
        return 0;

    auto P = std::make_shared<SyncPut>();
    P->Key = hashKVKey(Ns, Key, KeyLen);
    P->Val.assign((const char *)Val, ValLen);
    if (Check)
        P->Old.emplace(OldLen ? (const char *)Old : "", OldLen);

    // LMDB can't stop waiting for the write lock, and another process may be suspended while
    // it holds that. The writer thread can be left behind at exit.
    std::unique_lock<std::mutex> Lock{Mutex};
    SyncPuts.push_back(P);
    QueueCond.notify_one();
    if (!SyncPutDone.wait_for(Lock, std::chrono::seconds(1), [&] { return P->Ret.has_value(); })) {
        PutTimedOut.store(true, memory_order_relaxed);
        return 0;
    }
    return *P->Ret;
}

void ObjCache::runSyncPuts()
{
    std::unique_lock<std::mutex> Lock{Mutex};
    while (!SyncPuts.empty()) {
        auto P = std::move(SyncPuts.front());
        SyncPuts.pop_front();
        Lock.unlock();
        std::optional<StringRef> Old;
        if (P->Old)
            Old = *P->Old;
        int Ret = putNow(P->Key, P->Val, Old);
        Lock.lock();
        P->Ret = Ret;
        SyncPutDone.notify_all();
    }
}

int ObjCache::kvEnabled() JL_CANSAFEPOINT_ENTER_LEAVE
{
    if (!Initialized.load(memory_order_acquire))
        initDB();
    return isEnabled();
}

bool ObjCache::isEnabled() const
{
    return Env && !Damaged.load(memory_order_relaxed);
}

const char *ObjCache::disabledNotice()
{
    if (!Initialized.load(memory_order_acquire))
        initDB();
    if (Damaged.load(memory_order_relaxed))
        return "its database appears to be corrupted";
    return DisabledNotice;
}

int64_t ObjCache::prune(int64_t Cutoff)
{
    if (!Initialized.load(memory_order_acquire))
        initDB();
    if (!isEnabled())
        return 0;

    // Access times are only refreshed when they are older than the granularity,
    // so an entry used shortly after Cutoff may still record an earlier time.
    Cutoff -= OBJCACHE_ATIME_GRANULARITY;
    if (Cutoff <= 0)
        return 0;

    int64_t Removed = 0;
    // Entries that have been hit sort after all entries that have only been
    // written, so the two ranges are scanned separately.
    for (int64_t Hit : {(int64_t)0, (int64_t)1 << 62}) {
        while (true) {
            MDBTxn Txn{Env};
            MDB_cursor *MetaCur;
            if (!Txn.Txn || checkMDB(mdb_cursor_open(Txn.Txn, ObjMetaDbi, &MetaCur))) {
                Removed = -1;
                goto done;
            }
            auto LowMeta = toMetaKey(Hit, {});
            MDB_val MetaKey = mdbVal(LowMeta);
            int Ret = mdb_cursor_get(MetaCur, &MetaKey, nullptr, MDB_SET_RANGE);
            size_t InTxn = 0;
            while (Ret == 0 && InTxn < OBJCACHE_PRUNE_ENTRY_BUDGET &&
                   MetaKey.mv_size == METAKEY_SIZE &&
                   ((const char *)MetaKey.mv_data)[0] == METAKEY_TAG) {
                auto [Time, Hash] = fromMetaKey((const char *)MetaKey.mv_data);
                if (Time >= (Hit | Cutoff))
                    break;
                auto ObjKey = toObjKey(Hash);
                MDB_val Key = mdbVal(ObjKey);
                int Err = mdb_del(Txn.Txn, ObjCacheDbi, &Key, nullptr);
                if (Err == 0 || Err == MDB_NOTFOUND) {
                    Key = mdbVal(ObjKey);
                    Err = mdb_del(Txn.Txn, ObjMetaDbi, &Key, nullptr);
                }
                if (Err == 0 || Err == MDB_NOTFOUND)
                    Err = mdb_cursor_del(MetaCur, 0);
                if (Err) {
                    checkMDB(Err);
                    Removed = -1;
                    goto done;
                }
                ++InTxn;
                Ret = mdb_cursor_get(MetaCur, &MetaKey, nullptr, MDB_NEXT);
            }
            if (Ret != 0 && Ret != MDB_NOTFOUND) {
                checkMDB(Ret);
                Removed = -1;
                goto done;
            }
            if (InTxn == 0)
                break;
            if (checkMDB(Txn.commit())) {
                Removed = -1;
                goto done;
            }
            Removed += InTxn;
            if (LogFile) {
                std::unique_lock<std::mutex> Lock{LogMutex};
                fprintf(LogFile, "prune_batch,%zu\n", InTxn);
            }
        }
    }
done:
    return Removed;
}

std::string ObjCache::compact(const char *Dir)
{
    if (!Initialized.load(memory_order_acquire))
        initDB();
    if (!isEnabled())
        return "the native code cache is disabled";
    if (std::error_code EC = llvm::sys::fs::create_directories(Dir))
        return EC.message();
    // never replace an existing cache, whatever the platform
    std::string Path = (llvm::Twine(Dir) + "/data.mdb").str();
    if (llvm::sys::fs::exists(Path))
        return Path + " already exists";
    if (int Err = mdb_env_copy2(Env, Dir, MDB_CP_COMPACT)) {
        if (isFatalMDB(Err))
            checkMDB(Err);
        return mdb_strerror(Err);
    }
    return {};
}

void ObjCache::shutdown()
{
    if (Exiting.exchange(true, memory_order_acq_rel))
        return;

    if (Started) {
        {
            std::unique_lock<std::mutex> Lock{Mutex};
            // Cache writes are opportunistic; do not drain queued work at exit.
            ObjQueue.clear();
        }
        QueueCond.notify_one();
        // The writer checks Exiting between steps, but it cannot be
        // interrupted while it waits for LMDB's write lock, which other
        // processes may hold for a long time, or while it commits. Leave it
        // to process exit in that case: an unfinished transaction is never
        // published, and LMDB recovers the lock from a dead owner.
        // Poll rather than wait on a condition variable: after a fatal signal
        // this may run on a thread interrupted inside a condition variable
        // wait, and FreeBSD aborts that thread's next one. Yield first: the
        // writer normally exits within microseconds, and a sleep costs a timer
        // tick.
        using namespace std::chrono;
        auto Start = steady_clock::now();
        while (!WriterExited.load(memory_order_acquire)) {
            auto Elapsed = steady_clock::now() - Start;
            if (Elapsed >= milliseconds(100))
                break;
            if (Elapsed < milliseconds(1))
                std::this_thread::yield();
            else
                uv_sleep(1);
        }
        if (WriterExited.load(memory_order_acquire)) {
            uv_thread_join(&WriterThread);
            Started = false;
        }
    }

    if (LogFile) {
        std::unique_lock<std::mutex> Lock{LogMutex};
        jl_safe_printf(
            "cache read:  %zu\ncache write: %zu\ncache hit:   %zu\ncache miss:  %zu\ncache evict: %zu\n",
            NRead.load(memory_order_relaxed), NWrite.load(memory_order_relaxed),
            NHit.load(memory_order_relaxed), NMiss.load(memory_order_relaxed),
            NEvicted.load(memory_order_relaxed));
    }
}

void ObjCache::writerThread()
{
    std::vector<std::pair<Hash, std::unique_ptr<llvm::MemoryBuffer>>> LocalQueue;
    while (1) {
        LocalQueue.clear();
        {
            std::unique_lock Lock{Mutex};
            QueueCond.wait(Lock, [this]() {
                return Exiting.load(memory_order_relaxed) || !ObjQueue.empty() || !SyncPuts.empty();
            });
            if (Exiting.load(memory_order_relaxed))
                return;
            if (Damaged.load(memory_order_relaxed)) {
                ObjQueue.clear();
                return;
            }
            std::swap(LocalQueue, ObjQueue);
        }
        runSyncPuts();
        if (LocalQueue.empty())
            continue;

        MDBTxn Txn{Env};
        if (!Txn.Txn)
            continue;
        if (Exiting.load(memory_order_acquire))
            return;

        uv_timeval_t Tv;
        uv_gettimeofday(&Tv);
        auto I = LocalQueue.begin();
        size_t InTxn = 0;
        for (; I < LocalQueue.end(); ++I) {
            if (Exiting.load(memory_order_acquire))
                return;
            auto &[H, Obj] = *I;
            if (Obj) {
                // Cache miss - write object
                if (objectPageEstimate(Obj->getBufferSize(), PageSize) >
                    OBJCACHE_EVICT_MAX_ENTRY_PAGES) {
                    Obj.reset();
                    continue;
                }
                if (!maybeEvictLRU(Txn, Obj->getBufferSize()))
                    goto abort;
                if (!writeValue(Txn, H, Obj->getBuffer(), Tv.tv_sec))
                    goto abort;
                NWrite.fetch_add(Obj->getBufferSize(), memory_order_relaxed);
                Obj.reset();
            }
            else {
                // Cache hit - update use time.  We set bit 62 to sort entries
                // that have been hit at least once after entries that have only
                // been written, so never-read entries will always be evicted
                // first.
                if (!updateATime(Txn, H, Tv.tv_sec | (1LL << 62), false))
                    goto abort;
            }
            if (++InTxn == OBJCACHE_EVICT_ENTRY_BUDGET && I + 1 != LocalQueue.end()) {
                if (Exiting.load(memory_order_acquire))
                    return;
                int Err = Txn.commit();
                if (Err) {
                    if (Err != MDB_MAP_FULL && Err != MDB_TXN_FULL)
                        checkMDB(Err);
                    goto abort;
                }
                runSyncPuts();
                Txn = MDBTxn{Env};
                if (!Txn.Txn)
                    goto abort;
                InTxn = 0;
            }
        }
        if (Exiting.load(memory_order_acquire))
            return;
        if (int Err = Txn.commit()) {
            if (Err != MDB_MAP_FULL && Err != MDB_TXN_FULL)
                checkMDB(Err);
        }
        continue;
abort:;
        if (Exiting.load(memory_order_acquire))
            return;
        std::unique_lock Lock{Mutex};
        if (Exiting.load(memory_order_relaxed))
            return;
        std::move(++I, LocalQueue.end(), std::back_inserter(ObjQueue));
    }
}

bool ObjCache::writeEntry(MDBTxn &Txn, const Hash &H, llvm::StringRef Data, int64_t Time)
{
    auto ObjKey = toObjKey(H);
    MDB_val Key = mdbVal(ObjKey);
    uint64_t Sum = llvm::xxh3_64bits(Data);
    MDB_val Val{Data.size() + sizeof Sum, nullptr};
    if (int Err = mdb_put(Txn.Txn, ObjCacheDbi, &Key, &Val, MDB_RESERVE)) {
        // If this fails because of MDB_MAP_FULL, we can't find
        // enough contiguous pages in the database.  Skip it.
        if (Err != MDB_MAP_FULL)
            checkMDB(Err);
        return false;
    }
    memcpy(Val.mv_data, Data.data(), Data.size());
    memcpy((char *)Val.mv_data + Data.size(), &Sum, sizeof Sum);
    Txn.NewPages += objectPageEstimate(Val.mv_size, PageSize);
    return updateATime(Txn, H, Time, true);
}

// leaves room in the page for its header and the checksum
size_t ObjCache::maxPieceSize() const
{
    return PageSize - 64;
}

bool ObjCache::canGrowBy(MDBTxn &Txn, size_t Size)
{
    MDB_envinfo Info;
    if (checkMDB(mdb_env_info(Env, &Info)))
        return false;
    // the last page is from before this transaction
    return (Info.me_last_pgno + 1 + Txn.NewPages + objectPageEstimate(Size, PageSize)) * PageSize <=
        Info.me_mapsize;
}

bool ObjCache::writeValue(MDBTxn &Txn, const Hash &H, llvm::StringRef Val, int64_t Time)
{
    if (Val.size() <= maxPieceSize() || canGrowBy(Txn, Val.size()))
        return writeEntry(Txn, H, Val, Time);
    PiecesHead Head(H, Val);
    if (!writeEntry(Txn, H, {(const char *)&Head, sizeof Head}, Time))
        return false;
    for (uint64_t I = 0; !Val.empty(); I++) {
        if (!writeEntry(Txn, hashPiece(H, I), Val.take_front(maxPieceSize()), Time))
            return false;
        Val = Val.substr(maxPieceSize());
    }
    return true;
}

bool ObjCache::updateATime(MDBTxn &Txn, const Hash &Hash, int64_t Time, bool Fresh)
{
    auto ObjKey = toObjKey(Hash);
    MDB_val Key = mdbVal(ObjKey);
    MDB_val OldData;
    if (int Err = mdb_get(Txn.Txn, ObjMetaDbi, &Key, &OldData)) {
        if (Err != MDB_NOTFOUND) {
            checkMDB(Err);
            return false;
        }
        // This is possible if the atime update was queued, but we have
        // evicted the cache entry in the meantime.  We should not abort the
        // transaction in that case.
        if (!Fresh)
            return true;
    }
    else {
        assert(OldData.mv_size == sizeof(int64_t));
        int64_t OldTime;
        memcpy(&OldTime, OldData.mv_data, sizeof OldTime);
        if (Time < OldTime + OBJCACHE_ATIME_GRANULARITY)
            return true;

        auto MetaKey = toMetaKey(OldTime, Hash);
        MDB_val Key2 = mdbVal(MetaKey);
        if (int Err = mdb_del(Txn.Txn, ObjMetaDbi, &Key2, nullptr)) {
            if (Err != MDB_MAP_FULL)
                checkMDB(Err);
            return false;
        }
    }

    MDB_val TimeData{sizeof Time, &Time};
    if (int Err = mdb_put(Txn.Txn, ObjMetaDbi, &Key, &TimeData, 0)) {
        if (Err != MDB_MAP_FULL)
            checkMDB(Err);
        return false;
    }

    auto MetaKey = toMetaKey(Time, Hash);
    MDB_val Key2 = mdbVal(MetaKey);
    MDB_val EmptyData{0, nullptr};
    if (int Err = mdb_put(Txn.Txn, ObjMetaDbi, &Key2, &EmptyData, 0)) {
        if (Err != MDB_MAP_FULL)
            checkMDB(Err);
        return false;
    }
    return true;
}

bool ObjCache::maybeEvictLRU(MDBTxn &Txn, size_t RoomFor)
{
    RoomFor = LLT_ALIGN(RoomFor, PageSize);
    auto Used = [&]() JL_NOTSAFEPOINT {
        return dbiSize(Txn, ObjCacheDbi) + dbiSize(Txn, ObjMetaDbi) + RoomFor;
    };
    auto ShouldEvict = [&]() JL_NOTSAFEPOINT {
        size_t Threshold = OBJCACHE_CAPACITY * 3 / 4;
        return Used() > Threshold;
    };

    if (Used() <= OBJCACHE_CAPACITY)
        return true;

    // Keep eviction separate from earlier queue writes so a failed retry does
    // not roll unrelated cache work back with it.
    if (Exiting.load(memory_order_acquire))
        return false;
    if (int Err = Txn.commit()) {
        if (Err != MDB_MAP_FULL && Err != MDB_TXN_FULL)
            checkMDB(Err);
        return false;
    }
    Txn = MDBTxn{Env};
    if (!Txn.Txn)
        return false;

    size_t EntryLimit = OBJCACHE_EVICT_ENTRY_BUDGET;
    bool ForceSingleton = false;
    while (ShouldEvict()) {
        if (Exiting.load(memory_order_acquire))
            return false;

        MDB_cursor *MetaCur;
        if (checkMDB(mdb_cursor_open(Txn.Txn, ObjMetaDbi, &MetaCur)))
            return false;

        auto LowMeta = toMetaKey(0, {});
        MDB_val MetaKey = mdbVal(LowMeta);
        int Ret = mdb_cursor_get(MetaCur, &MetaKey, nullptr, MDB_SET_RANGE);
        std::vector<Hash> Evicted;
        size_t EstimatedPages = 0;
        int BatchErr = 0;

        while (Ret == 0 && ShouldEvict() && MetaKey.mv_size == METAKEY_SIZE &&
               ((const char *)MetaKey.mv_data)[0] == METAKEY_TAG) {
            if (Exiting.load(memory_order_acquire))
                return false;

            auto Parsed = fromMetaKey((const char *)MetaKey.mv_data);
            const Hash &Hash = Parsed.second;
            auto ObjKey = toObjKey(Hash);
            MDB_val Key = mdbVal(ObjKey);
            MDB_val Data;
            int Err = mdb_get(Txn.Txn, ObjCacheDbi, &Key, &Data);
            if (Err != 0 && Err != MDB_NOTFOUND) {
                checkMDB(Err);
                return false;
            }
            // The value dominates the pages freed by an entry. A little extra
            // room accounts for its object and metadata tree nodes.
            size_t EntryPages = Err == MDB_NOTFOUND ? 4 :
                objectPageEstimate(Data.mv_size, PageSize);
            if (EntryPages > OBJCACHE_EVICT_MAX_ENTRY_PAGES) {
                Ret = mdb_cursor_get(MetaCur, &MetaKey, nullptr, MDB_NEXT);
                continue;
            }
            if (!Evicted.empty() &&
                (ForceSingleton || Evicted.size() >= EntryLimit ||
                 EntryPages > OBJCACHE_EVICT_PAGE_BUDGET - EstimatedPages))
                break;
            if (Evicted.empty() && !ForceSingleton &&
                EntryPages > OBJCACHE_EVICT_PAGE_BUDGET) {
                ForceSingleton = true;
                Txn.abort();
                break;
            }

            Key = mdbVal(ObjKey);
            Err = mdb_del(Txn.Txn, ObjCacheDbi, &Key, nullptr);
            if (Err != 0 && Err != MDB_NOTFOUND) {
                BatchErr = Err;
                break;
            }
            Key = mdbVal(ObjKey);
            Err = mdb_del(Txn.Txn, ObjMetaDbi, &Key, nullptr);
            if (Err != 0 && Err != MDB_NOTFOUND) {
                BatchErr = Err;
                break;
            }
            if ((BatchErr = mdb_cursor_del(MetaCur, 0)))
                break;

            EstimatedPages += EntryPages;
            Evicted.push_back(Hash);
            if (ForceSingleton)
                break;
            Ret = mdb_cursor_get(MetaCur, &MetaKey, nullptr, MDB_NEXT);
        }

        if (!Txn.Txn) {
            Txn = MDBTxn{Env};
            if (!Txn.Txn)
                return false;
            continue;
        }
        if (Ret != 0 && Ret != MDB_NOTFOUND) {
            checkMDB(Ret);
            return false;
        }
        if (Evicted.empty()) {
            if (BatchErr)
                checkMDB(BatchErr);
            return false;
        }

        int Err = BatchErr ? BatchErr : Txn.commit();
        if (BatchErr)
            Txn.abort();
        if (Err == MDB_MAP_FULL || Err == MDB_TXN_FULL) {
            if (ForceSingleton)
                return false;
            if (Evicted.size() == 1)
                ForceSingleton = true;
            else
                EntryLimit = std::max<size_t>(1, Evicted.size() / 2);
            Txn = MDBTxn{Env};
            if (!Txn.Txn)
                return false;
            continue;
        }
        if (Err) {
            checkMDB(Err);
            return false;
        }

        NEvicted.fetch_add(Evicted.size(), memory_order_relaxed);
        if (LogFile) {
            std::unique_lock<std::mutex> Lock{LogMutex};
            for (const Hash &Hash : Evicted)
                fprintf(LogFile, "evict,%s,,,,,\n", llvm::toHex(Hash, true).c_str());
            fprintf(LogFile, "evict_batch,%zu\n", Evicted.size());
        }
        if (Exiting.load(memory_order_acquire))
            return false;
        Txn = MDBTxn{Env};
        if (!Txn.Txn)
            return false;
        EntryLimit = OBJCACHE_EVICT_ENTRY_BUDGET;
        ForceSingleton = false;
    }

    return true;
}

size_t ObjCache::dbiSize(MDBTxn &Txn, MDB_dbi Dbi)
{
    // zero on an error, so that nothing is evicted; the next write fails as well
    MDB_stat Stat{};
    checkMDB(mdb_stat(Txn.Txn, Dbi, &Stat));
    return (Stat.ms_leaf_pages + Stat.ms_branch_pages + Stat.ms_overflow_pages) *
           Stat.ms_psize;
}
