#!/usr/bin/env python3
"""Reduce raw-mmu/ to one record per run: mmu-results.json.   usage: analyze_mmu.py [raw-dir] [--all]

A run whose trace is incomplete is rejected here, and one the runner rejected stays rejected. Both are listed.
"""
import array, bisect, concurrent.futures, glob, json, os, struct, sys
import numpy as np
import analyze as A, mac, mmu

HERE = os.path.dirname(os.path.abspath(__file__))
MS, MIB = 1e6, 2**20


def q(xs, p):
    return A.quantile(sorted(xs), p)


def stops(events):
    out, arm = [], None
    for t, kind, *_ in events:
        if kind == mmu.ARM:
            arm = t
        elif kind == mmu.RELEASE and arm is not None:
            out.append((arm, t)); arm = None
    return out


def speed(samples, marking, ops):
    """How fast the program runs while it runs, on fast cores: quiet, and during concurrent marking."""
    out = {}
    d = [(s, np.diff(s, axis=0)) for s in samples]
    for name, want in (("quiet", False), ("marking", True)):
        ns, cy, ins = [], [], []
        for s, x in d:
            clean = (s[:-1, 4] >= mac.SLOW_CORES) & (s[1:, 4] >= mac.SLOW_CORES) & (x[:, 0] - x[:, 1] < 2000)
            edges = np.array([v for iv in marking for v in iv], np.int64)
            i, j = np.searchsorted(edges, s[:-1, 0], "right"), np.searchsorted(edges, s[1:, 0], "right")
            keep = clean & (i == j) & ((i % 2 == 1) == want)
            ns.append(x[keep, 1]); cy.append(x[keep, 3]); ins.append(x[keep, 2])
        ns, cy, ins = map(np.concatenate, (ns, cy, ins))
        out[name] = dict(us_per_op=float(np.mean(ns)) / ops / 1e3, cycles_per_op=float(np.mean(cy)) / ops, instructions_per_op=float(np.mean(ins)) / ops,
                         n=len(ns)) if len(ns) > 200 else None
    return out


def reduce(d):
    trial = json.load(open(d + "/trial.json"))
    rec = {k: trial.get(k) for k in ("id", "suite", "arm", "seed", "workers", "room_mb", "opts", "attempt", "foreign", "cpu", "cpu_fast", "ready", "thermal", "squeezed_mib", "sender_late_ms", "rejected")}
    try:
        m = json.load(open(d + "/meta.json"))
    except FileNotFoundError:
        rec["rejected"] = rec["rejected"] or "no result"
        return rec
    lo, hi = m["t0"], m["t1"]
    rec.update(ops_s=m["ops_s"], pauses=m["pauses"], full=m["full"], alloc_mb_s=m["allocd"] / MIB / ((hi - lo) / 1e9), collector=m["collector"], planted=m["planted"])
    mem = A.load(d + "/mem.bin", "Q")
    pts = [mem[i + 1] - m.get("probe_bytes", 0) for i in range(0, len(mem) - 1, 2) if lo <= mem[i] <= hi]
    if pts:
        rec["mem_mb"], rec["mem_peak_mb"] = sum(pts) / len(pts) / MIB, max(pts) / MIB
    if m["events"]:
        sched = list(struct.iter_unpack("<QII", open(d + "/schedule.bin", "rb").read()))
        ev = A.load(d + "/events.bin", "Q"); n = len(sched); due = [lo + s[0] for s in sched]
        late = sorted(s - x for s, x in zip(A.load(d + "/sent.bin", "Q"), due))
        lat = sorted(((ev[n + i] or hi) - due[i]) / MS for i in range(n))  # unfinished ones count as waiting until the end
        rec["lat"] = dict(n=n, pending=sum(not ev[n + i] for i in range(n)), **{k: A.quantile(lat, p) for k, p in (("p50", .5), ("p90", .9), ("p99", .99), ("p999", .999))},
                          max=lat[-1], sender_p99=A.quantile(late, .99) / MS, sender_max=late[-1] / MS)
    if not glob.glob(d + "/worker1.*") or not os.path.exists(d + "/trace.bin"):
        return rec  # a run without instruments, for their cost
    try:
        ev = mmu.read_trace(d + "/trace.bin", m["trace_lost"])
        samples = [mmu.load_samples(f"{d}/worker{i + 1}") for i in range(len(m["background_tids"]))]
        pauses = stops(ev)
        held = [mmu.holds(ev, t, lo, hi) for t in m["background_tids"]]
        tl = [mmu.timeline(s[:, 0], s[:, 1], h, pauses) for s, h in zip(samples, held)]
    except mmu.BadTrace as e:
        rec["rejected"] = rec["rejected"] or f"bad trace: {e}"
        return rec
    rec["mmu"] = mmu.curves(tl, lo, hi)
    rec["G"], rec["B"], rec["Q"] = mmu.shares(tl, lo, hi)
    # the same, with time on slow cores counted at its worth in fast-core time
    on_slow = [(s[:-1, 4] < mac.SLOW_CORES) | (s[1:, 4] < mac.SLOW_CORES) for s in samples]
    fast_ns = float(np.median(np.concatenate([np.diff(s[:, 1])[~o] for s, o in zip(samples, on_slow)])))
    fair = [mmu.slow_core_loss(s[:, 0], l, o, fast_ns) for s, l, o in zip(samples, tl, on_slow)]
    for x, y in zip(rec["mmu"], mmu.curves(fair, lo, hi)):
        x.update({k + "_fast": y[k] for k in ("thread", "program", "p1")})
    rec["S"] = mmu.shares(fair, lo, hi)[mmu.Q] - rec["Q"]
    inside = [(a, r) for a, r in pauses if r > lo and a < hi]
    dur = [(r - a) / MS for a, r in inside]
    _, cycles, _, _ = A.parse_trace(d + "/trace.bin", hi)
    ps, _, _, _ = A.parse_trace(d + "/trace.bin", hi)
    ps = [p for p in ps if p["release"] > lo and p["arm"] < hi]
    safe = [(p["safe"] - p["arm"]) / 1e3 for p in ps]
    marking = [[a["release"], b["arm"]] for a, b in zip(ps, ps[1:]) if a["name"] == "initial mark"]
    holds = [(b - a) / MS for h in held for _, a, b, _, _ in h]
    rel = [r for _, r in pauses]
    wake = []  # from the release of a pause until the thread, on a core again, leaves its wait
    for h in held:
        for s, a, b, _, _ in h:
            i = bisect.bisect_right(rel, b) - 1
            if s == mmu.B and i >= 0 and rel[i] > a:
                wake.append((b - rel[i]) / 1e3)
    rec["gc"] = dict(cycles=sum(c["end"] > lo and c["t"] < hi for c in cycles), pauses=len(dur), pause_p50=q(dur, .5), pause_max=max(dur, default=None), stopped=sum(dur) / ((hi - lo) / MS),
                     kinds={k: dict(n=sum(p["name"] == k for p in ps), p50=q([(p["release"] - p["arm"]) / MS for p in ps if p["name"] == k], .5)) for k in {p["name"] for p in ps}},
                     safe_p50_us=q(safe, .5), safe_max_us=max(safe, default=None), hold_p50=q(holds, .5), hold_max=max(holds, default=None), wake_p50_us=q(wake, .5), wake_p99_us=q(wake, .99),
                     marking=sum(b - a for a, b in marking) / (hi - lo), goal_mb=q([c["goal"] for c in cycles if "goal" in c], .5) and q([c["live"] for c in cycles if "live" in c], .5) / MIB + trial["room_mb"],
                     live_mb=q([c["live"] for c in cycles if "live" in c], .5) and q([c["live"] for c in cycles if "live" in c], .5) / MIB)
    s = np.concatenate([x[(x[:, 0] >= lo) & (x[:, 0] <= hi)] for x in samples])
    rec["slow_core"] = float((s[:, 4] < mac.SLOW_CORES).mean())
    rec["ghz"] = float(sum(x[-1, 3] - x[0, 3] for x in samples) / sum(x[-1, 1] - x[0, 1] for x in samples))
    rec["resolution_us"] = float(np.median(np.concatenate([np.diff(x[:, 0]) for x in samples]))) / 1e3
    rec["speed"] = speed(samples, marking, m["ops_per_sample"])
    return rec


def main():
    args = [a for a in sys.argv[1:] if a != "--all"]
    raw = args[0] if args else HERE + "/raw-mmu"
    dirs = sorted(d for d in glob.glob(raw + "/*") if os.path.exists(d + "/trial.json"))
    with concurrent.futures.ProcessPoolExecutor(mac.CORES) as pool:
        recs = list(pool.map(reduce, dirs))
    out = args[1] if len(args) > 1 else HERE + "/mmu-results.json"
    json.dump(recs, open(out, "w"), separators=(",", ":"))
    bad = [r for r in recs if r["rejected"]]
    print(f"{len(recs)} runs, {len(bad)} rejected")
    for r in bad:
        print(" ", r["id"], r["arm"], r["rejected"])


if __name__ == "__main__":
    main()
