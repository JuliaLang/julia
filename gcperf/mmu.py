"""How much of every stretch of time a thread gets for the program, and who took the rest. See MMU_SPEC.md.

A worker's run is a list of breakpoints with cumulative time in G, B and Q (R is the remainder). Between
two breakpoints each state grows linearly. The true order inside such an interval is unknown. `curves` reports
`low`, the least utilization that any order allows.
"""
import glob, os, struct
import numpy as np

WINDOWS_MS = (1, 2, 5, 10, 20, 50, 100, 200, 500, 1000)
WAIT_BEGIN, WAIT_END, COLLECT_BEGIN, COLLECT_END = 8, 9, 19, 20
ARM, RELEASE = 1, 7
G, B, Q = range(3)


class BadTrace(Exception):
    """The trace is incomplete, so nothing may be concluded from it."""


def read_trace(path, lost):
    if lost:
        raise BadTrace(f"{lost} events lost")
    # Stable: the order in the buffer decides between events with equal times
    return sorted(struct.iter_unpack("<QIIQQ", open(path, "rb").read()), key=lambda e: e[0])


def pack_samples(run):
    """Replace the workers' raw samples by a lossless copy of about a quarter of the size."""
    for path in sorted(glob.glob(run + "/worker*.bin")):
        s = np.fromfile(path, np.int64).reshape(-1, 5)
        np.savez_compressed(path[:-4] + ".npz", first=s[0], step=np.diff(s[:, :4], axis=0).astype(np.int32 if abs(np.diff(s[:, :4], axis=0)).max() < 2**31 else np.int64),
                            core=s[:, 4].astype(np.uint8))
        if not np.array_equal(load_samples(path[:-4]), s):
            raise RuntimeError("packing lost data")
        os.remove(path)


def load_samples(stem):
    """Rows of (time, CPU time, instructions, cycles, core)."""
    if os.path.exists(stem + ".bin") and not os.path.exists(stem + ".npz"):
        return np.fromfile(stem + ".bin", np.int64).reshape(-1, 5)
    z = np.load(stem + ".npz")
    s = np.empty((len(z["core"]), 5), np.int64)
    s[0, :4] = z["first"][:4]
    s[1:, :4] = z["first"][:4] + np.cumsum(z["step"], 0, dtype=np.int64)
    s[:, 4] = z["core"]
    return s


def holds(events, tid, t0, t1):
    """[(state, begin, end, cpu at begin, cpu at end)] of one thread, clipped later. Rejects anything unmatched."""
    out, open_, seen = [], None, False
    for t, kind, who, a, cpu in events:
        if who != tid or kind not in (WAIT_BEGIN, WAIT_END, COLLECT_BEGIN, COLLECT_END):
            continue
        if kind in (WAIT_BEGIN, COLLECT_BEGIN):
            seen = True
            if open_:
                if kind == WAIT_BEGIN and open_[0] == WAIT_BEGIN:
                    open_[3] += 1  # an epoch wait inside which the thread meets a safepoint
                    continue
                raise BadTrace(f"thread {tid}: event {kind} at {t} inside one that began at {open_[1]}")
            open_ = [kind, t, cpu, 1]
        else:
            if not open_ and not seen and t < t0:
                seen = True
                continue  # the wait was under way when tracing began, before the run
            if not open_ or open_[0] != kind - 1:
                raise BadTrace(f"thread {tid}: event {kind} at {t} has no beginning")
            open_[3] -= 1
            if open_[3] == 0:
                out.append((B if kind == WAIT_END else G, open_[1], t, open_[2], cpu))
                open_ = None
    if open_ and open_[1] < t1:
        raise BadTrace(f"thread {tid}: event {open_[0]} at {open_[1]} never ends")
    return [h for h in out if h[2] > t0 and h[1] < t1]


def timeline(times, cpu, held, arms=()):
    """Breakpoints and cumulative [G, B, Q] from samples of (time, CPU time) and the holds of one thread.

    `arms` are the (arm, release) pairs of pauses. Off-core time while a stop is arriving is B: the
    thread has hit the safepoint and the kernel is delivering that fault, before the runtime can log a wait.
    """
    times, cpu = np.asarray(times, np.int64), np.asarray(cpu, np.int64)
    if (np.diff(times) <= 0).any():
        raise BadTrace("samples out of order")
    held = [h for h in held if h[1] >= times[0] and h[2] <= times[-1]]
    # merge the holds' own samples in: their CPU time was read at the same moment
    ht = np.array([x for h in held for x in (h[1], h[2])], np.int64)
    hc = np.array([x for h in held for x in (h[3], h[4])], np.int64)
    hk = np.array([x for h in held for x in (h[0], -1)], np.int64)  # state from this point on
    t = np.concatenate([times, ht]); c = np.concatenate([cpu, hc])
    k = np.concatenate([np.full(len(times), -1), hk])
    order = np.argsort(t, kind="stable"); t, c, k = t[order], c[order], k[order]
    dt, dc = np.diff(t), np.diff(c)
    off = np.clip(dt - dc, 0, dt)
    state = k[:-1]
    step = np.zeros((3, len(dt)))
    step[B] = np.where(state == B, dt, 0)               # including the CPU spent going to sleep and waking
    step[G] = np.where(state == G, dt - off, 0)
    step[Q] = np.where(state == B, 0, off)
    if len(arms):
        a = np.sort(np.array([x[0] for x in arms], np.int64)); nxt = np.searchsorted(a, t[:-1])
        # runs up to a hold that the thread began because of a stop armed since the last point
        arriving = (k[1:] == B) & (state == -1)
        near = np.maximum(a[np.clip(np.searchsorted(a, t[1:], "right") - 1, 0, len(a) - 1)], t[:-1])
        late = np.where(arriving & (near < t[1:]) & (near >= a[0]), np.minimum(step[Q], t[1:] - near), 0)
        step[B] += late; step[Q] -= late
    lost = step.sum(0)
    slack = lost * (dt - lost) / np.maximum(dt, 1)
    cum = np.concatenate([np.zeros((3, 1)), np.cumsum(step, 1)], 1)
    return t, cum, slack


def slow_core_loss(times, line, slow, fast_ns):
    """The same timeline with the slowness of slow cores also counted as lost.

    `slow[i]` tells whether sample interval i touched a slow core, and `fast_ns` is the CPU time that the work of one
    interval takes on a fast core. Run time beyond that is lost. It is added to Q: for that time a fast core was missing.
    """
    t, cum, slack = line
    step = np.diff(cum, axis=1)
    run = np.diff(t) - step.sum(0)
    i = np.clip(np.searchsorted(times, t[:-1], "right") - 1, 0, len(slow) - 1)
    whole = np.bincount(i, run, len(slow))
    extra = np.where(slow, np.maximum(0, whole - fast_ns), 0) / np.maximum(whole, 1)
    step[Q] += run * extra[i]
    return t, np.concatenate([np.zeros((3, 1)), np.cumsum(step, 1)], 1), slack


def worst(t, run, w, lo, hi, slack=None):
    """(least run time in any window of length w, its start, a lower bound). Exact: run is piecewise linear in time.

    `slack[i]` is how far the true run time can be from the straight line between points i and i + 1."""
    starts = np.concatenate([t, t - w, [lo, hi - w]])
    starts = starts[(starts >= lo) & (starts <= hi - w)].astype(float)
    got = np.interp(starts + w, t, run) - np.interp(starts, t, run)
    i = int(np.argmin(got))
    low = float(got[i])
    if slack is not None:  # a breakpoint itself is exact, so only the other edge can be inside an interval
        def at(x):
            j = np.clip(np.searchsorted(t, x, "right") - 1, 0, len(slack) - 1)
            return np.where(t[j] == x, 0, slack[j])
        low = float((got - at(starts) - at(starts + w)).min())
    return float(got[i]), float(starts[i]), max(0.0, low)


def curves(workers, lo, hi, windows_ms=WINDOWS_MS, grid_ns=100_000):
    """`workers` is a list of `timeline` results. Returns one record per window length."""
    runs = [(t, (t - t[0]) - cum.sum(0), cum, slack) for t, cum, slack in workers]
    every = np.unique(np.concatenate([t for t, _, _, _ in runs]))
    total = sum(np.interp(every, t, r) for t, r, _, _ in runs)
    out = []
    for ms in windows_ms:
        w = ms * 1_000_000
        if w > hi - lo:
            continue
        each = [worst(t, r, w, lo, hi, slack) for t, r, _, slack in runs]
        i = min(range(len(runs)), key=lambda k: each[k][0])
        least, at, _ = each[i]
        t, _, cum, _ = runs[i]
        took = [float(np.interp(at + w, t, c) - np.interp(at, t, c)) / w for c in cum]
        starts = np.arange(lo, hi - w + 1, grid_ns, dtype=float)
        util = np.concatenate([np.interp(starts + w, t, r) - np.interp(starts, t, r) for t, r, _, _ in runs]) / w
        prog, prog_at, _ = worst(every, total, w, lo, hi)
        out.append(dict(ms=ms, thread=max(0.0, least / w), at=at, worker=i, G=took[G], B=took[B], Q=took[Q],
                        program=max(0.0, prog / w / len(runs)), program_at=prog_at,
                        p1=float(np.quantile(util, .01)), p50=float(np.quantile(util, .5)), low=min(e[2] for e in each) / w))
    return out


def shares(workers, lo, hi):
    """Share of worker time in G, B and Q over the whole run."""
    at = lambda t, c: np.interp(hi, t, c) - np.interp(lo, t, c)
    return [float(sum(at(t, cum[s]) for t, cum, _ in workers)) / (hi - lo) / len(workers) for s in (G, B, Q)]
