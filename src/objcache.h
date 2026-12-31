// This file is a part of Julia. License is MIT: https://julialang.org/license

#ifndef JL_OBJCACHE_H
#define JL_OBJCACHE_H

#include <atomic>
#include <condition_variable>
#include <deque>
#include <optional>

#include <llvm/ADT/FunctionExtras.h>
#include <llvm/Bitcode/BitcodeWriter.h>
#include <llvm/IR/Module.h>
#include <llvm/Support/MemoryBuffer.h>
#include <lmdb.h>
#include <uv.h>

#include "analyzer_annotations.h"

/*
 * Environment variable knobs:
 *
 * JULIA_OBJCACHE       Set to 0 to disable the objcache.
 * JULIA_OBJCACHE_LOG   When set, logs cache hits/misses to the provided path.
 * JULIA_OBJCACHE_PATH  When unset, the cache is stored in the depot, under
 *                      /cache/<Julia version>.  It is useful to set this when
 *                      bootstrapping Julia, since the depot path is not yet
 *                      available.
 */

using CompileFn = llvm::unique_function<std::unique_ptr<llvm::MemoryBuffer>()>;

class MDBTxn;

typedef struct JL_GC_TRACKED_TYPE _jl_value_t jl_value_t;

class ObjCache {
public:
    ObjCache() = default;
    ~ObjCache() JL_NOTSAFEPOINT;
    using Hash = std::array<uint8_t, 20>;

    // sets *KeyOut to the key of M's object, if the cache is enabled
    std::unique_ptr<llvm::MemoryBuffer>
    get(llvm::Module &M, CompileFn Compile,
        std::optional<Hash> *KeyOut = nullptr) JL_CANSAFEPOINT_ENTER_LEAVE;
    std::unique_ptr<llvm::MemoryBuffer> getByKey(const Hash &Key) JL_NOTSAFEPOINT;
    // what the key of an object depends on besides its module
    static Hash envDigest(llvm::StringRef CPU, llvm::StringRef Features) JL_NOTSAFEPOINT;
    // Generic key/value interface for other compilation caches (e.g. GPU
    // kernels) that want to share the objcache's storage and LRU eviction.
    // Keys are content hashes: entries written with kvPut are write-once and
    // must be immutable, so `ns` (a consumer namespace, e.g. the package UUID)
    // and `key` must cover every input of the cached computation.  kvGet returns a
    // Vector{UInt8} with a copy of the value, or jl_nothing on a miss.
    // kvPut queues the write (asynchronous, and dropped if still pending at
    // exit); a get in the same session may still miss right after a put.
    jl_value_t *kvGet(const char *Ns, const uint8_t *Key,
                      size_t KeyLen) JL_CANSAFEPOINT_ENTER_LEAVE;
    // Like kvGet, but returns what Use makes of the stored value, which is only valid during
    // the call.
    using UseFn = llvm::function_ref<jl_value_t *(llvm::StringRef)>;
    jl_value_t *kvView(const char *Ns, const uint8_t *Key, size_t KeyLen,
                       UseFn Use) JL_CANSAFEPOINT_ENTER_LEAVE;
    int kvPut(const char *Ns, const uint8_t *Key, size_t KeyLen, const uint8_t *Val,
              size_t ValLen) JL_CANSAFEPOINT_ENTER_LEAVE;
    // Like kvPut, but the entry is written on return, and may replace an older value.
    // With Check, it is written only if the stored value is still Old (OldLen 0: no value),
    // and -1 is returned otherwise.
    // Gives up, returning 0, if this takes long, as when another process holds the write lock.
    // Later calls then do nothing.
    int kvPutSync(const char *Ns, const uint8_t *Key, size_t KeyLen, const uint8_t *Val,
                  size_t ValLen, bool Check = false, const uint8_t *Old = nullptr,
                  size_t OldLen = 0) JL_CANSAFEPOINT_ENTER_LEAVE;
    // When the entry was last used, as the eviction order sees it, or -1 if there is none
    int64_t kvATime(const char *Ns, const uint8_t *Key, size_t KeyLen) JL_CANSAFEPOINT_ENTER_LEAVE;
    // Whether the cache is operational (initializes it if needed).  Lets KV
    // consumers fall back to their own storage when the objcache is disabled
    // (JULIA_OBJCACHE=0, network filesystem, ...).
    int kvEnabled() JL_CANSAFEPOINT_ENTER_LEAVE;
    bool isEnabled() const JL_NOTSAFEPOINT;
    // If the cache had to be disabled for a reason the user may want to know
    // about, returns a short description of that reason (for display in the
    // REPL banner); otherwise returns null.  Forces initialization.
    const char *disabledNotice() JL_CANSAFEPOINT_ENTER_LEAVE;
    // Removes the entries last used before Cutoff (seconds since the epoch).
    // Returns the number of entries removed, or -1 on error.
    int64_t prune(int64_t Cutoff) JL_CANSAFEPOINT_ENTER_LEAVE;
    // Writes a copy of the database without its free pages to Dir/data.mdb,
    // which must not exist yet. Returns an empty string or a description of the error.
    std::string compact(const char *Dir) JL_CANSAFEPOINT_ENTER_LEAVE;
    void shutdown() JL_NOTSAFEPOINT;

protected:
    void writerThread();
    void initDB() JL_CANSAFEPOINT_ENTER_LEAVE;
    bool updateATime(MDBTxn &Txn, const Hash &H, int64_t Time, bool Fresh) JL_NOTSAFEPOINT;
    bool maybeEvictLRU(MDBTxn &Txn, size_t RoomFor) JL_NOTSAFEPOINT;
    size_t dbiSize(MDBTxn &Txn, MDB_dbi Dbi) JL_NOTSAFEPOINT;
    int putNow(const Hash &H, llvm::StringRef Val, std::optional<llvm::StringRef> Old) JL_NOTSAFEPOINT;
    void runSyncPuts() JL_NOTSAFEPOINT;
    MDBTxn beginTxn(unsigned Flags = 0) JL_NOTSAFEPOINT;
    // Finds the value of an entry. Returns MDB_NOTFOUND if it does not match its
    // checksum, so that the caller writes the entry again.
    int lookup(MDBTxn &Txn, const Hash &H, llvm::StringRef &Data) JL_NOTSAFEPOINT;
    struct StoredValue {
        llvm::StringRef Data;              // in the memory map, or in Joined
        llvm::SmallVector<char, 0> Joined; // the whole value, if it is stored in pieces
        llvm::SmallVector<Hash, 0> Pieces; // the keys of the pieces
        StoredValue() JL_NOTSAFEPOINT {}
        ~StoredValue() JL_NOTSAFEPOINT = default;
    };
    // Finds a whole value, which may be stored in pieces. MDB_NOTFOUND if any is missing.
    int readValue(MDBTxn &Txn, const Hash &H, StoredValue &Val) JL_NOTSAFEPOINT;
    bool writeEntry(MDBTxn &Txn, const Hash &H, llvm::StringRef Data, int64_t Time) JL_NOTSAFEPOINT;
    bool writeValue(MDBTxn &Txn, const Hash &H, llvm::StringRef Val, int64_t Time) JL_NOTSAFEPOINT;
    size_t maxPieceSize() const JL_NOTSAFEPOINT;
    bool canGrowBy(MDBTxn &Txn, size_t Size) JL_NOTSAFEPOINT;
    // Queues an object write or, for a null object, an access time update. Returns
    // false if a fatal error disabled the cache.
    bool enqueue(const Hash &H, std::unique_ptr<llvm::MemoryBuffer> Obj) JL_NOTSAFEPOINT;
    // Queues the access time updates for a value that was read
    void enqueueHit(const Hash &H, const StoredValue &Val) JL_NOTSAFEPOINT;

private:
    std::atomic<bool> Initialized = false;
    const char *DisabledNotice = nullptr;
    MDB_env *Env = nullptr;
    MDB_dbi ObjCacheDbi;
    MDB_dbi ObjMetaDbi;
    size_t PageSize;
    uv_thread_t WriterThread;
    bool Started = false;
    std::atomic<bool> Exiting = false;
    std::atomic<bool> WriterExited = false;
    std::atomic<bool> PutTimedOut = false;
    // Non-null MemoryBuffer -> cache miss, want to write new entry
    // Null MemoryBuffer     -> cache hit, want to update atime
    std::vector<std::pair<Hash, std::unique_ptr<llvm::MemoryBuffer>>> ObjQueue;
    // Writes that a caller waits for, which go before those in ObjQueue. Shared, as the caller
    // may give up first.
    struct SyncPut {
        Hash Key;
        std::string Val;
        std::optional<std::string> Old;
        std::optional<int> Ret;
    };
    std::deque<std::shared_ptr<SyncPut>> SyncPuts;
    std::condition_variable SyncPutDone;
    std::mutex Mutex;
    std::mutex LogMutex;
    std::condition_variable QueueCond;
};

#endif // JL_OBJCACHE_H
