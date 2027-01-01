#!/usr/bin/env python3
"""Reduce raw-sweeps/ (from run_sweeps.py) to site-mmu/sweeps.js, in the form of build_site.py's data.js.

usage: build_sweeps_site.py [raw-dir]. Every value is [median, lowest, highest] over the accepted runs of one setting."""
import concurrent.futures, glob, json, os, re, statistics, sys
import numpy as np
import analyze as A, build_site as B, mac, mmu

HERE = B.HERE
ARMS, FIVE = B.ARMS, ["go", "v8", *B.ARMS]
RAW = sys.argv[1] if len(sys.argv) > 1 else HERE + "/raw-sweeps"
# run_sweeps.py --suite envelope --gcthreads 4 --no-keeper --out raw-sweeps-g4: as on Linux. Replaces that suite.
# The busy thread lengthens ConcurrentImmix's pauses, see crosscheck/mac-finalmark.md.
ENVELOPE = RAW + "-g4"


def arrival(d, p):
    """Delay below which a share p of requests stay that arrive at a random moment: x with sum(max(d - x, 0)) = (1 - p) sum(d)."""
    d = np.sort(d)[::-1]; want = (1 - p) * d.sum()
    over = np.cumsum(d) - d * np.arange(1, len(d) + 1)  # sum(max(d - x, 0)) at x = d[i]
    k = int(np.searchsorted(over, want))
    return float((d[:k].sum() - want) / k) if k else float(d[0])


def scale(t):
    d = np.fromfile(f"{RAW}/{t['id']}/ops.bin"); d = d[:len(d) // 2]  # ms per operation, in order
    at = np.concatenate([[0], np.cumsum(d)]) * 1e6
    done = np.concatenate([[0], np.cumsum(np.minimum(d, np.median(d)))]) * 1e6
    out = open(f"{RAW}/{t['id']}/stdout.txt", errors="replace").read()
    full = None
    if t["arm"] == "v8":
        full = out.split("MEASURE")[-1].count("Mark-Compact")
    elif " full " in out:
        full = int(out.split(" full ")[1].split()[0])
    elif "gcs " in out:
        full = int(out.split("gcs ")[1].split()[0])
    return dict(t, p99=arrival(d, .99), ops=len(d) / d.sum() * 1e3, longest=float(d.max()), stall=100 * float(d[d > 1].sum() / d.sum()), full=full,
                least=[100 * max(0.0, mmu.worst(at, done, w * 1e6, 0, at[-1])[0]) / (w * 1e6) for w in mmu.WINDOWS_MS])


def one(d):
    t = json.load(open(d + "/trial.json"))
    # ConcurrentImmix marks on 2 more threads, so the program does not always fit on the 4 fast cores.
    # Decided after seeing that this affects one section: up to 10% is accepted, for every collector, and counted.
    m = re.match(r"(\d+)% of CPU time on slow cores", t["rejected"] or "")
    t["spill"] = bool(m and int(m[1]) < 10)
    if t["rejected"] and not t["spill"]:
        return t
    try:
        if t["suite"] == "scale":
            return scale(t)
        r = B.load(d)
        if r is None:
            return dict(t, rejected="no result")
        if r["gc"]["lost_events"]:
            return dict(t, rejected="lost trace events")
        for k in ("_m", "_w", "_blocked", "cycles", "worst", "rss", "background"):
            if not (k in ("_m", "_w", "_blocked") and t["suite"] == "envelope" and t["float_mb"] == 256 and t["seed"] == 1):
                r.pop(k, None)
        return dict(r, rejected=None, spill=t["spill"], suite=t["suite"], mem_note=t["peak_mb"], slow=(t["cpu"] - t["cpu_fast"]) / max(.05, t["cpu"] - t["opts"].get("keep", 0)))
    except Exception as e:
        return dict(t, rejected=f"cannot be read: {e!r}")


def val(ts, f):
    xs = [x for x in map(f, ts) if x is not None]
    return [round(x, 4) for x in (statistics.median(xs), min(xs), max(xs))] if xs else None


def main():
    B.val = val  # medians, where build_site.py takes the first run
    dirs = [d for d in glob.glob(RAW + "/*") if not (os.path.isdir(ENVELOPE) and "/envelope-" in d)] + glob.glob(ENVELOPE + "/*")
    dirs = sorted(d for d in dirs if os.path.exists(d + "/trial.json") and ".rejected" not in d)
    with concurrent.futures.ProcessPoolExecutor(int(os.environ.get("JOBS", mac.CORES))) as pool:
        recs = list(pool.map(one, dirs))
    good = [r for r in recs if not r["rejected"]]

    def pick(suite, **want):
        out = {}
        for r in good:
            flat = {**(r.get("opts") or {}), **{k: v for k, v in r.items() if k != "opts"}}
            if r["suite"] == suite and all(flat.get(k) == v for k, v in want.items()):
                out.setdefault(r["arm"], []).append(r)
        return {a: out[a] for a in FIVE if a in out}

    O = {k: f for k, _, _, _, f in B.OUTCOMES}
    out = dict(arms=ARMS, loads=[], memory={a: [] for a in ARMS}, rates={a: [] for a in ARMS}, survive={a: [] for a in ARMS}, speedup={a: [] for a in ARMS}, trigger={}, scaling={}, threads={}, windows=mmu.WINDOWS_MS)
    for mb, name in (("0:0", "None"), ("0:300", "300 MB/s"), ("0:1200", "1,200 MB/s"), ("0:4000", "4,000 MB/s")):
        a = pick("service", demand=mb)
        out["loads"].append(dict(name=name, outcomes=B.table(B.OUTCOMES, a), pauses=B.table(B.PAUSES, a),
                                 split={k: [round(100 * statistics.median(f(t) for t in v), 1) for f in (lambda t: t["gc"]["stopped_share"], lambda t: t["wait_share"])] for k, v in a.items()}))
    for f in (64, 128, 256, 512):
        e = pick("envelope", float_mb=f)
        for a, ts in e.items():
            out["memory"][a].append(dict(room=f, mem=val(ts, O["mem"]), p99=val(ts, O["p99"]), work=val(ts, O["work"]), cpu=val(ts, O["cpu"])))
        if f == 256:
            out["strips"] = {a: B.strip(t, 1000, 2000) for a, ts in e.items() for t in ts if "_blocked" in t}
    for r in (200, 400, 800, 1200, 1600, 2400):
        for a, ts in pick("load", rate=r).items():
            out["rates"][a].append(dict(rate=r, **{k: val(ts, O[k]) for k in ("p50", "p99", "late")}))
    for live in (64, 256):
        rows = [(f, pick("trigger", live=live, trigger=f).get("cimmix")) for f in (.1, .25, .5, .75, .9)]
        out["trigger"][live] = [dict(at=f, work=val(ts, O["work"]), p99=val(ts, O["p99"]), blocked=val(ts, lambda t: 100 * t["blocked_share"])) for f, ts in rows if ts]
    for s in (.02, .2, .8):
        for a, ts in pick("generational", survive=s).items():
            out["survive"][a].append(dict(share=s, time=val(ts, lambda t: t["elapsed_s"]), cpu=val(ts, lambda t: t["cpu_s"])))
    for key, live in (("empty", 0), ("live", 128)):
        out["threads"][key] = {a: [round(100 * statistics.median(t["gc"]["pause_work"][k] / t["gc"]["pause_work"]["capacity_ms"] for t in ts), 1) for k in ("working_ms", "searching_ms", "parked_ms")]
                               for a, ts in pick("tracing", live=live, gcthreads=2).items()}
    out["empty_pause"] = {a: val(ts, lambda t: t["gc"]["pause_ms"]["p50"]) for a, ts in pick("tracing", live=0, gcthreads=2).items()}
    for n in (1, 2, 4):
        for a, ts in pick("tracing", live=128, gcthreads=n).items():
            out["speedup"][a].append([n, *val(ts, lambda t: t["gc"]["pause_ms"]["p50"])])
    for a in FIVE:
        for g in sorted({r["gib"] for r in good if r["suite"] == "scale"}):
            ts = pick("scale", gib=g).get(a)
            if ts:
                full = [t["full"] for t in ts if t["full"] is not None]
                out["scaling"].setdefault(a, []).append(dict(gib=g, p99=val(ts, lambda t: t["p99"]), longest=val(ts, lambda t: t["longest"]), ops=val(ts, lambda t: t["ops"] / 1000), peak=val(ts, lambda t: t["peak_mb"]),
                    cpu=val(ts, lambda t: t["cpu"]), slow=val(ts, lambda t: 100 * (1 - t["cpu_fast"] / t["cpu"])), stall=val(ts, lambda t: t["stall"])[0], least=[val(ts, lambda t, i=i: t["least"][i]) for i in range(len(mmu.WINDOWS_MS))],
                    full=min(full) if full else None, runs=len(ts)))
    slow = [r["slow"] for r in good if r["suite"] in ("service", "load", "envelope", "trigger")]
    out["quality"] = dict(trials=len(good), rejected=[dict(id=r["id"], arm=r["arm"], why=r["rejected"], gib=r.get("gib")) for r in recs if r["rejected"]], retried=len(glob.glob(RAW + "/*.rejected*") + glob.glob(ENVELOPE + "/*.rejected*")),
                          slow=100 * max(slow, default=0), spill=sum(bool(r.get("spill")) for r in good), foreign=max((r["foreign"] for r in good), default=0))
    with open(HERE + "/site-mmu/sweeps.js", "w") as f:
        f.write("window.S=" + json.dumps(out, separators=(",", ":")) + ";\n")
    print(len(good), "accepted,", len(recs) - len(good), "rejected")
    for r in out["quality"]["rejected"]:
        print(" ", r)


if __name__ == "__main__":
    main()
