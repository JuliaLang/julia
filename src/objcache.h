// This file is a part of Julia. License is MIT: https://julialang.org/license

#ifndef JL_OBJCACHE_H
#define JL_OBJCACHE_H

#include <atomic>
#include <condition_variable>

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
    std::unique_ptr<llvm::MemoryBuffer>
    get(llvm::Module &M, CompileFn Compile) JL_CANSAFEPOINT_ENTER_LEAVE;
    // Generic key/value interface for other compilation caches (e.g. GPU
    // kernels) that want to share the objcache's storage and LRU eviction.
    // Keys are content hashes: entries are write-once and must be immutable,
    // so `ns` (a consumer namespace, e.g. the package UUID) and `key` must
    // cover every input of the cached computation.  kvGet returns a
    // Vector{UInt8} with a copy of the value, or jl_nothing on a miss.
    // kvPut queues the write (asynchronous, and dropped if still pending at
    // exit); a get in the same session may still miss right after a put.
    jl_value_t *kvGet(const char *Ns, const uint8_t *Key,
                      size_t KeyLen) JL_CANSAFEPOINT_ENTER_LEAVE;
    int kvPut(const char *Ns, const uint8_t *Key, size_t KeyLen, const uint8_t *Val,
              size_t ValLen) JL_CANSAFEPOINT_ENTER_LEAVE;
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

    using Hash = std::array<uint8_t, 20>;

protected:
    void writerThread();
    void initDB() JL_CANSAFEPOINT_ENTER_LEAVE;
    bool updateATime(MDBTxn &Txn, const Hash &H, int64_t Time, bool Fresh);
    bool maybeEvictLRU(MDBTxn &Txn, size_t RoomFor);
    size_t dbiSize(MDBTxn &Txn, MDB_dbi Dbi);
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
    bool writeEntry(MDBTxn &Txn, const Hash &H, llvm::StringRef Data, int64_t Time);
    bool writeValue(MDBTxn &Txn, const Hash &H, llvm::StringRef Val, int64_t Time);
    size_t maxPieceSize() const;
    bool canGrowBy(MDBTxn &Txn, size_t Size);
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
    // Non-null MemoryBuffer -> cache miss, want to write new entry
    // Null MemoryBuffer     -> cache hit, want to update atime
    std::vector<std::pair<Hash, std::unique_ptr<llvm::MemoryBuffer>>> ObjQueue;
    std::mutex Mutex;
    std::mutex LogMutex;
    std::condition_variable QueueCond;
};

#endif // JL_OBJCACHE_H
