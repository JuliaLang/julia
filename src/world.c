// This file is a part of Julia. License is MIT: https://julialang.org/license

// World age segments. See the overview above JL_WORLD_IDX_BITS in julia_internal.h.

#include "julia.h"
#include "julia_internal.h"
#include "support/hashing.h"

#ifdef __cplusplus
extern "C" {
#endif

// The materialized segments by id. Entries are only ever added, and are NULL for
// segments that are not materialized.
static _Atomic(jl_world_segment_t*) world_segments[JL_WORLD_MAX_SEGMENTS];
static uint32_t world_nsegments_ = 1; // protected by world_counter_lock
static uint32_t world_nruns = 0;      // number of RUN segments; protected by world_counter_lock

// Hash table to find the segments of an image by their identity
#define WORLD_IMAGE_BUCKETS 1024
static _Atomic(jl_world_segment_t*) world_image_segments[WORLD_IMAGE_BUCKETS];

static size_t world_image_bucket(uint64_t image_id, uint32_t run) JL_NOTSAFEPOINT
{
    return int64hash(image_id + run) % WORLD_IMAGE_BUCKETS;
}

JL_DLLEXPORT jl_world_segment_t *jl_world_get_segment(size_t seg) JL_NOTSAFEPOINT
{
    if (seg >= JL_WORLD_MAX_SEGMENTS)
        return NULL;
    return jl_atomic_load_acquire(&world_segments[seg]);
}

// Is `seg` one of the segments that the world counter has traversed, in this
// process or before the system image was saved?
static int world_seg_on_spine(jl_world_segment_t *seg) JL_NOTSAFEPOINT
{
    return seg == NULL || seg->kind == JL_WORLD_SEG_RUN || seg->kind == JL_WORLD_SEG_BOOT;
}

JL_DLLEXPORT uint32_t jl_world_nsegments(void) JL_NOTSAFEPOINT
{
    return world_nsegments_;
}

JL_DLLEXPORT int jl_world_seg_reaches(size_t sa, size_t sb) JL_NOTSAFEPOINT
{
    if (sa == sb)
        return 1;
    jl_world_segment_t *seg = sb < JL_WORLD_MAX_SEGMENTS ?
        jl_atomic_load_acquire(&world_segments[sb]) : NULL;
    if (seg == NULL)
        return sa < sb; // not materialized, so just continues the previous segment
    return sa < seg->anc_nbits && ((seg->anc_row[sa >> 6] >> (sa & 63)) & 1);
}

// Requires world_counter_lock. Create a segment whose parents are the segments
// of `parent_worlds`: the first one continues its trunk, and the others are side
// branches that are merged at its first world.
static jl_world_segment_t *world_new_segment_locked(size_t *parent_worlds, size_t nparents)
{
    uint32_t id = world_nsegments_;
    assert(id < JL_WORLD_MAX_SEGMENTS);
    size_t nwords = (id + 63) / 64;
    jl_world_segment_t *seg = (jl_world_segment_t*)calloc_s(sizeof(jl_world_segment_t) + nwords * sizeof(uint64_t));
    seg->id = id;
    seg->anc_nbits = id; // ancestors always have smaller ids
    seg->kind = JL_WORLD_SEG_OTHER;
    jl_atomic_store_relaxed(&seg->end_idx, JL_WORLD_IDX_MASK);
    seg->nparents = (uint32_t)nparents;
    seg->parents = nparents ? (size_t*)malloc_s(nparents * sizeof(size_t)) : NULL;
    for (size_t i = 0; i < nparents; i++) {
        size_t pw = parent_worlds[i];
        seg->parents[i] = pw;
        size_t psid = jl_world_seg(pw);
        assert(psid < id && "parent segment must precede the new segment");
        jl_world_segment_t *pseg = jl_atomic_load_relaxed(&world_segments[psid]);
        if (pseg) {
            seg->anc_row[psid >> 6] |= (uint64_t)1 << (psid & 63);
            size_t pwords = (pseg->anc_nbits + 63) / 64;
            for (size_t w = 0; w < pwords; w++)
                seg->anc_row[w] |= pseg->anc_row[w];
        }
        else {
            // not materialized: its history consists of all segments up to itself
            for (size_t b = 0; b <= psid; b++)
                seg->anc_row[b >> 6] |= (uint64_t)1 << (b & 63);
        }
    }
    world_nsegments_ = id + 1;
    jl_atomic_store_release(&world_segments[id], seg);
    return seg;
}

// Create a segment whose parents are the segments of `parent_worlds`, without
// moving the world counter there. Returns its first world. The segment has kind
// OTHER, so package images cannot refer to it.
JL_DLLEXPORT size_t jl_world_new_segment(size_t *parent_worlds, size_t nparents) JL_CANSAFEPOINT
{
    JL_LOCK(&world_counter_lock);
    if (world_nsegments_ >= JL_WORLD_MAX_SEGMENTS) {
        JL_UNLOCK(&world_counter_lock);
        jl_error("world age segment limit exceeded");
    }
    jl_world_segment_t *seg = world_new_segment_locked(parent_worlds, nparents);
    JL_UNLOCK(&world_counter_lock);
    return JL_WORLD_PACK(seg->id, 0);
}

// Requires world_counter_lock. End the segment that the world counter is in, and
// continue the spine in a new one, which also merges the segments of
// `extra_parent_worlds`.
static jl_world_segment_t *world_advance_locked(size_t *extra_parent_worlds, size_t nextra)
{
    size_t cur = jl_atomic_load_relaxed(&jl_world_counter);
    size_t *parents = (size_t*)malloc_s((nextra + 1) * sizeof(size_t));
    parents[0] = cur;
    if (nextra)
        memcpy(&parents[1], extra_parent_worlds, nextra * sizeof(size_t));
    jl_world_segment_t *seg = world_new_segment_locked(parents, nextra + 1);
    free(parents);
    seg->kind = JL_WORLD_SEG_RUN;
    seg->run = world_nruns++;
    jl_world_segment_t *oldseg = jl_atomic_load_relaxed(&world_segments[jl_world_seg(cur)]);
    if (oldseg)
        jl_atomic_store_relaxed(&oldseg->end_idx, jl_world_idx(cur));
    if (nextra) {
        // record this merge point in all segments that become visible here
        size_t nwords = (seg->anc_nbits + 63) / 64;
        for (size_t w = 0; w < nwords; w++) {
            uint64_t bits = seg->anc_row[w];
            if (oldseg && w < (oldseg->anc_nbits + 63) / 64)
                bits &= ~oldseg->anc_row[w]; // merged earlier
            for (; bits; bits &= bits - 1) {
                uint32_t b = (uint32_t)(w * 64 + __builtin_ctzll(bits));
                jl_world_segment_t *bseg = jl_atomic_load_relaxed(&world_segments[b]);
                if (!world_seg_on_spine(bseg) && jl_atomic_load_relaxed(&bseg->spine_merge) == 0)
                    jl_atomic_store_release(&bseg->spine_merge, JL_WORLD_PACK(seg->id, 0));
            }
        }
    }
    jl_atomic_store_release(&jl_world_counter, JL_WORLD_PACK(seg->id, 0));
    return seg;
}

// Requires world_counter_lock. The world for the next event on the spine, which
// is normally jl_world_counter + 1. If the current segment has run out of indices,
// this first continues the spine in a new segment. That is only realistic on
// 32-bit platforms.
JL_DLLEXPORT size_t jl_world_next_locked(void) JL_CANSAFEPOINT
{
    size_t cur = jl_atomic_load_relaxed(&jl_world_counter);
    if (jl_world_idx(cur) >= JL_WORLD_IDX_MASK - 1) {
        if (world_nsegments_ >= JL_WORLD_MAX_SEGMENTS)
            jl_error("world age segment limit exceeded");
        world_advance_locked(NULL, 0);
        cur = jl_atomic_load_relaxed(&jl_world_counter);
    }
    return cur + 1;
}

// Is `w` on the spine, i.e. one of the worlds that the world counter goes through?
JL_DLLEXPORT int jl_world_on_spine(size_t w) JL_NOTSAFEPOINT
{
    return world_seg_on_spine(jl_world_get_segment(jl_world_seg(w)));
}

// The world on the trunk of segment `obs` at which `w` became visible: `w` itself
// if it is on that trunk, and otherwise the world at which its branch was merged.
// These worlds compare as integers. Returns `w` if it is not visible to `obs`.
static size_t world_pos(size_t w, jl_world_segment_t *obs) JL_NOTSAFEPOINT
{
    size_t ws = jl_world_seg(w);
    // Walk down the trunk to its earliest segment that still sees `w`.
    while (obs != NULL && ws != obs->id) {
        if (world_seg_on_spine(obs)) {
            // The rest of the trunk is the spine, and its merge points are recorded.
            jl_world_segment_t *wseg = jl_world_get_segment(ws);
            size_t merge = wseg ? jl_atomic_load_acquire(&wseg->spine_merge) : 0;
            return merge && jl_world_seg_reaches(jl_world_seg(merge), obs->id) ? merge : w;
        }
        if (obs->nparents == 0)
            break;
        size_t trunk = jl_world_seg(obs->parents[0]);
        if (!jl_world_seg_reaches(ws, trunk))
            return jl_world_seg_reaches(ws, obs->id) ? JL_WORLD_PACK(obs->id, 0) : w;
        obs = jl_world_get_segment(trunk);
    }
    return w;
}

// The last world of the segment containing `w`: the latest world that `w`'s
// own branch is known to have reached. In the segment that the counter is
// currently in, that is the counter itself.
JL_DLLEXPORT size_t jl_world_branch_end(size_t w) JL_NOTSAFEPOINT
{
    size_t cur = jl_atomic_load_acquire(&jl_world_counter);
    if (jl_world_seg(cur) == jl_world_seg(w))
        return cur >= w ? cur : w;
    jl_world_segment_t *seg = jl_world_get_segment(jl_world_seg(w));
    size_t end = seg ? jl_atomic_load_relaxed(&seg->end_idx) : JL_WORLD_IDX_MASK;
    if (end == JL_WORLD_IDX_MASK)
        end--; // never closed: stay clear of the last index, whose successor is in the next segment
    if (end < jl_world_idx(w))
        end = jl_world_idx(w);
    return JL_WORLD_PACK(jl_world_seg(w), end);
}

// The world just before the event at world `event`, on the same branch
static size_t world_before(size_t event) JL_NOTSAFEPOINT
{
    if (jl_world_idx(event) == 0) {
        jl_world_segment_t *seg = jl_world_get_segment(jl_world_seg(event));
        if (seg && seg->nparents)
            return seg->parents[0];
    }
    return event - 1;
}

// The cap for a result computed at `observer`, given that the event at world
// `event` is not visible there but would change the result. The returned world
// is reachable from `observer`, and no world that precedes it sees `event`.
JL_DLLEXPORT size_t jl_world_cap_before(size_t event, size_t observer) JL_NOTSAFEPOINT
{
    assert(!jl_world_reaches(event, observer));
    size_t before = world_before(event);
    if (jl_world_reaches(observer, before))
        return before; // `observer`'s own future leads up to the event
    // The event is on another branch, which `observer`'s descendants may merge
    // at any point, so nothing is known beyond the observer's own segment.
    return jl_world_branch_end(observer);
}

// The last world on the spine that does not see the event at world `event`,
// which must be visible from the spine.
JL_DLLEXPORT size_t jl_world_spine_before(size_t event) JL_NOTSAFEPOINT
{
    jl_world_segment_t *seg = jl_world_get_segment(jl_world_seg(event));
    size_t merge = seg ? jl_atomic_load_acquire(&seg->spine_merge) : 0;
    return world_before(merge ? merge : event);
}

// Combine two upper validity bounds of results used at `observer`: the
// returned world precedes both. Returns 0 (an empty range) if there is no such
// world to be found, which requires one of the bounds not to cover `observer`.
JL_DLLEXPORT size_t jl_world_meet(size_t a, size_t b, size_t observer) JL_NOTSAFEPOINT
{
    if (b == ~(size_t)0 || jl_world_reaches(a, b))
        return a;
    if (a == ~(size_t)0 || jl_world_reaches(b, a))
        return b;
    if (!jl_world_reaches(observer, a) || !jl_world_reaches(observer, b))
        return 0;
    // Two different continuations of the observer's branch. Neither can be in
    // the observer's own segment, so both come after all of it.
    return jl_world_branch_end(observer);
}

// Combine two lower validity bounds of results used at `observer`: the returned
// world sees both `a` and `b`. This is the later of the two if one can see the
// other, and otherwise the later of the worlds at which they became visible on
// the observer's trunk.
JL_DLLEXPORT size_t jl_world_join(size_t a, size_t b, size_t observer) JL_NOTSAFEPOINT
{
    if (jl_world_reaches(a, b))
        return b;
    if (jl_world_reaches(b, a))
        return a;
    jl_world_segment_t *obs = jl_world_get_segment(jl_world_seg(observer));
    size_t pa = world_pos(a, obs);
    size_t pb = world_pos(b, obs);
    return pa > pb ? pa : pb;
}

// Whether `a` comes before `b`, or is the same, from the point of view of
// `observer`. Everything in a side branch comes after what precedes its merge
// point on the observer's trunk, and before what follows. Two worlds that were
// merged at the same point are ordered in the same way by the side branch.
JL_DLLEXPORT int jl_world_ordered_before(size_t a, size_t b, size_t observer) JL_NOTSAFEPOINT
{
    if (a == b)
        return 1;
    if (jl_world_reaches(a, b))
        return 1;
    if (jl_world_reaches(b, a))
        return 0;
    jl_world_segment_t *obs = jl_world_get_segment(jl_world_seg(observer));
    size_t pa = world_pos(a, obs);
    size_t pb = world_pos(b, obs);
    if (pa != pb)
        return pa < pb;
    // merged at the same point: ask the side branch
    jl_world_segment_t *pseg = jl_world_get_segment(jl_world_seg(pa));
    if (pseg != NULL) {
        for (uint32_t i = 1; i < pseg->nparents; i++) {
            size_t pw = pseg->parents[i];
            int ra = jl_world_reaches(a, pw);
            int rb = jl_world_reaches(b, pw);
            if (ra && rb) {
                assert(jl_world_seg(pw) != jl_world_seg(observer) && "side branch cannot be the observer's segment");
                return jl_world_ordered_before(a, b, pw);
            }
            if (ra || rb)
                return ra; // side branches merged together order by parent position
        }
    }
    // not both visible to `observer`, so any consistent order will do
    return a < b;
}

// Continue the spine in a new segment, which merges the segments of
// `extra_parent_worlds`, such as those of an image that was just loaded. Returns
// its first world, which is also the new value of the world counter.
JL_DLLEXPORT size_t jl_world_advance_into_segment(size_t *extra_parent_worlds, size_t nextra) JL_CANSAFEPOINT
{
    JL_LOCK(&world_counter_lock);
    if (world_nsegments_ >= JL_WORLD_MAX_SEGMENTS) {
        JL_UNLOCK(&world_counter_lock);
        jl_error("world age segment limit exceeded");
    }
    jl_world_segment_t *seg = world_advance_locked(extra_parent_worlds, nextra);
    size_t w = JL_WORLD_PACK(seg->id, 0);
    JL_UNLOCK(&world_counter_lock);
    return w;
}

static void world_register_image_segment(jl_world_segment_t *seg) JL_NOTSAFEPOINT
{
    _Atomic(jl_world_segment_t*) *bucket = &world_image_segments[world_image_bucket(seg->image_id, seg->run)];
    seg->image_next = jl_atomic_load_relaxed(bucket);
    jl_atomic_store_release(bucket, seg);
}

// Recreate a segment of the process that saved the system image, under the same
// id. Segments must be restored in order of their ids, before
// jl_world_init_runs. Those that are skipped stay unmaterialized.
void jl_world_restore_boot_segment(const jl_world_segment_t *saved)
{
    JL_LOCK(&world_counter_lock);
    assert(world_nsegments_ <= saved->id && world_nruns == 0);
    world_nsegments_ = saved->id;
    jl_world_segment_t *seg = world_new_segment_locked(saved->parents, saved->nparents);
    seg->kind = saved->kind == JL_WORLD_SEG_RUN ? JL_WORLD_SEG_BOOT : saved->kind;
    jl_atomic_store_relaxed(&seg->end_idx, jl_atomic_load_relaxed(&saved->end_idx));
    jl_atomic_store_relaxed(&seg->spine_merge, jl_atomic_load_relaxed(&saved->spine_merge));
    seg->keeps_history = saved->keeps_history;
    seg->run = saved->run;
    seg->image_id = saved->image_id;
    seg->image_final = saved->image_final;
    if (seg->kind == JL_WORLD_SEG_IMAGE)
        world_register_image_segment(seg);
    JL_UNLOCK(&world_counter_lock);
}

// Called once after loading the system image, with jl_world_counter at the last
// world of the process that saved it. The worlds up to there become the boot
// prefix, and the spine continues in a new segment. No worlds are added to the
// boot prefix from then on, so it is the same in every process.
JL_DLLEXPORT void jl_world_init_runs(void) JL_CANSAFEPOINT
{
    JL_LOCK(&world_counter_lock);
    size_t cur = jl_atomic_load_relaxed(&jl_world_counter);
    uint32_t reserve = (uint32_t)jl_world_seg(cur) + 1;
    if (world_nsegments_ < reserve)
        world_nsegments_ = reserve;
    assert(world_nruns == 0 && "spine runs already initialized");
    world_advance_locked(NULL, 0);
    JL_UNLOCK(&world_counter_lock);
}

// The first world of run `run` of the image identified by `image_id`, or
// ~(size_t)0 if that image has no such run or has not been loaded.
JL_DLLEXPORT size_t jl_world_image_run(uint64_t image_id, uint32_t run) JL_NOTSAFEPOINT
{
    jl_world_segment_t *seg = jl_atomic_load_acquire(&world_image_segments[world_image_bucket(image_id, run)]);
    for (; seg != NULL; seg = seg->image_next) {
        if (seg->image_id == image_id && seg->run == run)
            return JL_WORLD_PACK(seg->id, 0);
    }
    return ~(size_t)0;
}

// Record what is known about an image once all of its runs exist. This has to
// happen before any object with a world in those runs becomes reachable.
void jl_world_finish_image(uint64_t image_id, uint32_t nruns, size_t final_world, int keeps_history) JL_NOTSAFEPOINT
{
    for (uint32_t run = 0; run < nruns; run++) {
        jl_world_segment_t *seg = jl_world_get_segment(jl_world_seg(jl_world_image_run(image_id, run)));
        assert(seg);
        seg->image_final = final_world;
        seg->keeps_history = (uint8_t)keeps_history;
    }
}

// If `w` belongs to a package image, the last world of that image's history,
// at which all of its definitions are visible. Otherwise 0.
JL_DLLEXPORT size_t jl_world_image_final(size_t w) JL_NOTSAFEPOINT
{
    jl_world_segment_t *seg = jl_world_get_segment(jl_world_seg(w));
    return seg && seg->kind == JL_WORLD_SEG_IMAGE ? seg->image_final : 0;
}

// Does `w` belong to a package image that contains world tokens?
JL_DLLEXPORT int jl_world_image_keeps_history(size_t w) JL_NOTSAFEPOINT
{
    jl_world_segment_t *seg = jl_world_get_segment(jl_world_seg(w));
    return seg && seg->kind == JL_WORLD_SEG_IMAGE && seg->keeps_history;
}

// The world in which to run the generator of a method with this primary world,
// for a call at `world`: the one in which the method became available to
// `world`'s branch. If a package image was loaded there, this is the point at
// which it was merged, so that the generator sees everything in the image, and
// the methods of packages that were loaded before it. Packages rely on that.
JL_DLLEXPORT size_t jl_world_generator_age(size_t primary_world, size_t world) JL_NOTSAFEPOINT
{
    return world_pos(primary_world, jl_world_get_segment(jl_world_seg(jl_world_clamp(world))));
}

// Was `w` created by this process, rather than by the system image or a package image?
JL_DLLEXPORT int jl_world_in_session(size_t w) JL_NOTSAFEPOINT
{
    jl_world_segment_t *seg = jl_world_get_segment(jl_world_seg(w));
    return seg && seg->kind == JL_WORLD_SEG_RUN;
}

// Create the segment for run `run` of the image identified by `image_id`. Its
// parents are the segments of `parent_worlds`, and its last index is `end_idx`.
// Returns its first world. The image becomes visible on the spine when the
// caller merges its last run with jl_world_advance_into_segment.
JL_DLLEXPORT size_t jl_world_new_image_run(uint64_t image_id, uint32_t run, size_t end_idx, size_t *parent_worlds, size_t nparents) JL_CANSAFEPOINT
{
    JL_LOCK(&world_counter_lock);
    if (world_nsegments_ >= JL_WORLD_MAX_SEGMENTS) {
        JL_UNLOCK(&world_counter_lock);
        jl_error("world age segment limit exceeded");
    }
    jl_world_segment_t *seg = world_new_segment_locked(parent_worlds, nparents);
    seg->image_id = image_id;
    seg->run = run;
    jl_atomic_store_relaxed(&seg->end_idx, end_idx);
    seg->kind = JL_WORLD_SEG_IMAGE;
    world_register_image_segment(seg);
    size_t w = JL_WORLD_PACK(seg->id, 0);
    JL_UNLOCK(&world_counter_lock);
    return w;
}

#ifdef __cplusplus
}
#endif
