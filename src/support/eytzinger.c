// This file is a part of Julia. License is MIT: https://julialang.org/license

#include "eytzinger.h"
#include <assert.h>
#include <stdlib.h>
#include <string.h>

// Lay out the sorted boundaries `vals` (with their `data`) as an Eytzinger tree
static size_t eytzinger(const uintptr_t *vals, const uintptr_t *data, uintptr_t *tree,
                        uintptr_t *idxs, size_t i, size_t k, size_t n) JL_NOTSAFEPOINT
{
    if (k <= n) {
        i = eytzinger(vals, data, tree, idxs, i, 2 * k, n);
        tree[k - 1] = vals[i];
        idxs[k - 1] = data[i];
        i++;
        i = eytzinger(vals, data, tree, idxs, i, 2 * k + 1, n);
    }
    return i;
}

// The snapshot of a tree with no ranges
static uintptr_t eyt_empty_tree[1] = {1};
static uintptr_t eyt_empty_idxs[1] = {(uintptr_t)EYT_NOTFOUND};
static eyt_snapshot_t eyt_empty_snapshot = {0, 0, 0, eyt_empty_tree, eyt_empty_idxs, 0, NULL, NULL, NULL};

// Allocate a snapshot for `nranges` ranges, with its arrays in the same block
static eyt_snapshot_t *snapshot_alloc(size_t nranges) JL_NOTSAFEPOINT
{
    size_t n = 2 * nranges;
    size_t sz = sizeof(eyt_snapshot_t) + (2 * (n + 1) + 2 * n) * sizeof(uintptr_t) + nranges * sizeof(eyt_range_t);
    eyt_snapshot_t *s = (eyt_snapshot_t*)malloc_s(sz);
    s->n = n;
    s->nranges = nranges;
    s->tree = (uintptr_t*)(s + 1);
    s->idxs = s->tree + n + 1;
    s->sorted = s->idxs + n + 1;
    s->sorted_data = s->sorted + n;
    s->ranges = (eyt_range_t*)(s->sorted_data + n);
    return s;
}

// Encode the boundaries of a range so that the strictly-less-than predecessor search in
// _eyt_obj_idx answers (start, end] containment queries (see _eyt_addr_query for the
// convention), including for abutting ranges. All boundaries are 4-byte aligned, so the
// low two bits are free; we offset a start boundary by +2 and an end boundary by +1:
//   start(s) -> s + 2   (s % 4 == 0, so this is even; low bit 0)
//   end(e)   -> e + 1   (odd; low bit 1)
// This gives three useful properties:
// 1. A start and an end never encode to the same value, so all boundaries
//    are distinct (required to build the Eytzinger tree).
// 2. When a range ends exactly where the next one starts (abutting),
//    the shared address resolves to the *earlier* range — where a
//    trailing zero-size singleton's value pointer lands.
// 3. The low bit distinguishes starts (even, in-range) from ends (odd,
//    out-of-range), which eyt_tree_is_in_range tests directly.
// We assume there are no 0-size ranges, which is safe since nothing could
// be stored there anyway. See _eyt_obj_idx for how the query value for a
// given address is chosen to match this encoding.
static uintptr_t encode_start(uintptr_t start) JL_NOTSAFEPOINT
{
    assert(start % 4 == 0 && "Range boundary not 4-byte aligned!");
    return start + 2;
}

static uintptr_t encode_end(uintptr_t end) JL_NOTSAFEPOINT
{
    assert(end % 4 == 0 && "Range boundary not 4-byte aligned!");
    return end + 1;
}

// Build the snapshot `s`, which has the ranges of `old` and `r`, from the sorted
// boundaries of `old`, inserting those of `r`: the ranges do not overlap, so the end of
// `r` directly follows its start. O(n), where sorting all boundaries again would be
// O(n log n) for every range added.
static void rebuild_tree(eyt_snapshot_t *s, const eyt_snapshot_t *old, const eyt_range_t *r) JL_NOTSAFEPOINT
{
    size_t end = s->n;
    size_t oldn = old->n;
    assert(end == oldn + 2);
    uintptr_t start_val = encode_start(r->start), end_val = encode_end(r->end);
    // the number of boundaries of `old` below the new range
    size_t lo = 0, hi = oldn;
    while (lo < hi) {
        size_t mid = lo + (hi - lo) / 2;
        if (old->sorted[mid] < start_val)
            lo = mid + 1;
        else
            hi = mid;
    }
    assert((lo == 0 || (old->sorted[lo - 1] & 1)) && "Overlapping ranges in the Eytzinger tree");
    assert((lo == oldn || end_val < old->sorted[lo]) && "Overlapping ranges in the Eytzinger tree");
    uintptr_t *sorted = s->sorted, *data = s->sorted_data;
    if (lo > 0) {
        memcpy(sorted, old->sorted, lo * sizeof(uintptr_t));
        memcpy(data, old->sorted_data, lo * sizeof(uintptr_t));
    }
    sorted[lo] = start_val;
    data[lo] = (uintptr_t)r->data;
    sorted[lo + 1] = end_val;
    data[lo + 1] = (uintptr_t)EYT_NOTFOUND;
    if (oldn > lo) {
        memcpy(sorted + lo + 2, old->sorted + lo, (oldn - lo) * sizeof(uintptr_t));
        memcpy(data + lo + 2, old->sorted_data + lo, (oldn - lo) * sizeof(uintptr_t));
    }

    // Sentinel: outside any range
    s->idxs[end] = (uintptr_t)EYT_NOTFOUND;
    s->tree[end] = 1;
    s->min_addr = sorted[0];
    s->max_addr = sorted[end - 1] + 1;
    eytzinger(sorted, data, s->tree, s->idxs, 0, 1, end);
#ifndef NDEBUG
    // every boundary is found where the search looks for it
    for (size_t i = 0; i < end; i++) {
        size_t eyt_idx = _eyt_obj_idx(sorted[i] + 1, s->tree, end, s->min_addr, s->max_addr);
        assert(eyt_idx < end);
        assert(s->tree[eyt_idx] == sorted[i] && "Eytzinger tree failed to find boundary!");
        assert(s->idxs[eyt_idx] == data[i]);
    }
#endif
}


JL_DLLEXPORT void eyt_tree_init(eyt_tree_t *t, void (*retire)(void *snapshot)) JL_NOTSAFEPOINT
{
    memset(t, 0, sizeof(*t));
    jl_atomic_store_relaxed(&t->snapshot, &eyt_empty_snapshot);
    uv_mutex_init(&t->writelock);
    t->retire = retire;
}

JL_DLLEXPORT size_t eyt_tree_add_range(eyt_tree_t *t, uintptr_t start, uintptr_t end, void *data) JL_NOTSAFEPOINT
{
    assert(start % 4 == 0 && "Range start not 4-byte aligned");
    assert(end % 4 == 0 && "Range end not 4-byte aligned");
    assert(start < end && "Empty range");

    uv_mutex_lock(&t->writelock);

    // build the new version beside the current one, which readers keep using
    eyt_snapshot_t *old = jl_atomic_load_relaxed(&t->snapshot);
    size_t i = old->nranges;
    eyt_snapshot_t *s = snapshot_alloc(i + 1);
    if (i > 0)
        memcpy(s->ranges, old->ranges, i * sizeof(eyt_range_t));
    s->ranges[i] = (eyt_range_t){start, end, data};
    rebuild_tree(s, old, &s->ranges[i]);

    jl_atomic_store_release(&t->snapshot, s);
    if (old != &eyt_empty_snapshot && t->retire)
        t->retire(old);

    uv_mutex_unlock(&t->writelock);
    return i;
}
