#!/usr/bin/env python3
"""Known answers from MMU_SPEC.md, run through the code that analyzes real runs. usage: test_mmu.py"""
import numpy as np
import mmu
from mmu import WAIT_BEGIN, WAIT_END, COLLECT_BEGIN, COLLECT_END, B, G, Q

MS = 1_000_000
LEN = 2000


def worker(tid, lost, every=20_000):
    """Samples and events of a thread that loses [(state, begin ms, end ms)] and runs otherwise."""
    lost = sorted((int(a * MS), int(b * MS), s) for s, a, b in lost)
    def cpu(t):  # B and Q are off a core; G is on one
        return t - sum(max(0, min(t, b) - a) for a, b, s in lost if s != G and a < t)
    times, t = [], 0
    while t <= LEN * MS:
        hit = next((b for a, b, s in lost if a <= t < b), None)
        t = hit if hit is not None else t  # no sample can be taken while the thread is held
        times.append(t); t += every
    ev = []
    for a, b, s in lost:
        if s != Q:
            k = WAIT_BEGIN if s == B else COLLECT_BEGIN
            ev += [(a, k, tid, 0, cpu(a)), (b, k + 1, tid, 0, cpu(b))]
    return times, [cpu(t) for t in times], ev


def analyze(per_thread, drop=None):
    data = [worker(i, x) for i, x in enumerate(per_thread)]
    ev = sorted(e for _, _, es in data for e in es)
    if drop is not None:
        del ev[drop]
    hi = LEN * MS
    tl = [mmu.timeline(t, c, mmu.holds(ev, i, 0, hi)) for i, (t, c, _) in enumerate(data)]
    return {r["ms"]: r for r in mmu.curves(tl, 20 * MS, hi - 20 * MS)}


def check(name, got, want, tol=1e-9):
    ok = abs(got - want) <= tol
    print(f"{'ok  ' if ok else 'FAIL'} {name}: {got:.6f}, expected {want:.6f}")
    return ok


def main():
    ok = True
    def each(name, r, want, key="thread", tol=1e-9):
        nonlocal ok
        for w, v in want.items():
            ok &= check(f"{name}, {key} MMU at {w} ms", r[w][key], v, tol)

    stop = {w: max(0, 1 - 50 / w) for w in mmu.WINDOWS_MS}
    r = analyze([[(B, 500, 550)]] * 4)
    each("all 4 stopped 50 ms", r, stop); each("all 4 stopped 50 ms", r, stop, "program")
    r = analyze([[(B, 500, 550)], [], [], []])
    each("1 of 4 parked 50 ms", r, stop)
    each("1 of 4 parked 50 ms", r, {w: 1 - min(50, w) / (4 * w) for w in mmu.WINDOWS_MS}, "program")
    r = analyze([[(B, 500 + 4 * k, 502 + 4 * k) for k in range(10)]] * 4)
    want = {2: 0, 20: .5, 100: .8}
    # A 20 ms window can start with a stop and end with one only if it holds 5 stops and 5 gaps: 0.5.
    each("ten 2 ms stops", r, want); each("ten 2 ms stops", r, want, "program")
    r = analyze([[(G, 100 + 4 * k, 101 + 4 * k) for k in range(400)]] * 2)
    each("1 ms of assist in every 4 ms", r, {1: 0, 20: .75, 100: .75})
    ok &= check("  all of it G", r[20]["G"], .25) and check("  none of it Q", r[20]["Q"], 0)
    alt = lambda first: [(Q, a, a + 10) for a in range(first, LEN - 10, 20)]
    r = analyze([alt(100), alt(110)])
    # Losing a core leaves no event, so its place is known to one sample of 20 us. The bound must cover it.
    each("two workers share a core", r, {10: 0, 20: .5, 100: .5}, tol=.002)
    each("two workers share a core", r, {20: .5, 100: .5}, "program", tol=.001)
    ok &= check("  all of it Q", r[20]["Q"], .5, .001) and check("  none of it B", r[20]["B"], 0)
    for w, v in {10: 0, 20: .5, 100: .5}.items():
        good = r[w]["low"] - 1e-9 <= v; ok &= good
        print(f"{'ok  ' if good else 'FAIL'}   lower bound at {w} ms: {r[w]['low']:.6f} is not above {v}")
    # Half speed on a slow core for 50 ms: no time is lost by the definition, half of it in fast-core terms
    times = np.arange(0, LEN * MS, 20_000); slow = (times[:-1] >= 500 * MS) & (times[:-1] < 550 * MS)
    line = mmu.timeline(times, times, [])
    plain, fair = ({x["ms"]: x for x in mmu.curves([l], 0, int(times[-1]))} for l in (line, mmu.slow_core_loss(times, line, slow, 10_000)))
    each("50 ms on a slow core", plain, {20: 1, 100: 1})
    each("50 ms on a slow core, in fast-core terms", fair, {20: .5, 50: .5, 100: .75})
    for lost, name in ((1, "end"), (0, "begin")):
        try:
            analyze([[(B, 500, 550)]] * 1, drop=lost)
            print(f"FAIL a lost {name} event was accepted"); ok = False
        except mmu.BadTrace as e:
            print(f"ok   lost {name} event rejected: {e}")
    early = [(5, WAIT_END, 0, 0, 0), (20, WAIT_BEGIN, 0, 0, 0), (30, WAIT_END, 0, 0, 0)]
    good = len(mmu.holds(early, 0, 10, 100)) == 1; ok &= good
    print(f"{'ok  ' if good else 'FAIL'} a wait that began before tracing and ended before the run is ignored")
    try:
        mmu.holds(early, 0, 0, 100); print("FAIL the same inside the run was accepted"); ok = False
    except mmu.BadTrace:
        print("ok   the same inside the run is rejected")
    for r_ in r.values():
        ok &= abs(r_["thread"] + r_["G"] + r_["B"] + r_["Q"] - 1) < 1e-9
    print("all known answers match" if ok else "FAILED")
    return not ok


if __name__ == "__main__":
    raise SystemExit(main())
