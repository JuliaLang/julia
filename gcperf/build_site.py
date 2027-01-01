#!/usr/bin/env python3
"""Reduce raw/ to the few comparisons shown on the page: site/data.js.

Points come from pass 1, which ran on a quiet machine, for every collector alike. `lo` and `hi` span all passes."""
import glob, json, os, re, sys
import analyze as A

HERE = os.path.dirname(os.path.abspath(__file__))
ARMS = ["stock", "sticky", "cimmix"]
MS, MIB = 1e6, 2**20


def load(d):
    t = A.reduce_trial(d)
    if t["failure"] or not t.get("gc"):
        return None
    m = json.load(open(d + "/meta.json"))
    t["_m"] = m
    t["_p"], t["_c"], t["_w"], _ = A.parse_trace(d + "/trace.bin", m["t1"])
    if t["arm"] == "stock" and t.get("float_mb"):
        for c in t["_c"]:  # stock records its limit before the headroom setting replaces it
            if "live" in c:
                c["goal"] = c["live"] + t["float_mb"] * MIB
    world = [[p["arm"], p["release"]] for p in t["_p"]]
    tids = [m["foreground_tid"], *m["background_tids"]]
    span = m["t1"] - m["t0"]
    # A thread cannot run its own code while it waits for the collector or the world is stopped.
    t["_blocked"] = {k: A.union([list(x) for x in t["_w"].get(k, [])] + [list(x) for x in world]) for k in tids}
    alls = sorted((b - a) / MS for v in t["_blocked"].values() for a, b in v)
    t["stall_p50"], t["stall_max"] = A.quantile(alls, .5), alls[-1]
    t["blocked_share"] = sum(b - a for v in t["_blocked"].values() for a, b in v) / span / len(tids)
    t["wait_share"] = max(0, t["blocked_share"] - t["gc"]["stopped_share"])
    return t


def pick(suite, **want):
    out = {}
    for d in sorted(glob.glob(f"{HERE}/raw/{suite}-*")):
        try:
            j = json.load(open(d + "/trial.json"))
        except FileNotFoundError:
            continue
        flat = {**j.get("opts", {}), **{k: v for k, v in j.items() if k != "opts"}}
        flat["gcthreads"] = flat.get("gcthreads") or 4
        if j["arm"] in ARMS and all(flat.get(k) == v for k, v in want.items()):
            t = load(d)
            if t:
                out.setdefault(j["arm"], []).append(t)
    for v in out.values():
        v.sort(key=lambda t: t["seed"])
    return out


def val(ts, f):
    xs = [f(t) for t in ts]
    if xs[0] is None:
        return None
    xs = [x for x in xs if x is not None]
    return [round(x, 4) for x in (xs[0], min(xs), max(xs))]


OUTCOMES = [
    ("work", "Background work completed", "%", 1, lambda t: t["background_done_share"] and 100 * t["background_done_share"]),
    ("p50", "Typical delay (p50)", "ms", 0, lambda t: t["lat"]["all"]["p50"]),
    ("p99", "Slow delay (p99)", "ms", 0, lambda t: t["lat"]["all"]["p99"]),
    ("late", "Events later than one 60 Hz frame", "%", 0, lambda t: 100 * t["lat"]["all"]["miss"][2]),
    ("mem", "Memory used, average", "MiB", 0, lambda t: t["mem"]["mean_mb"]),
    ("cpu", "CPU used, average cores", "", 0, lambda t: t["cpu_s"] / t["elapsed_s"]),
]
PAUSES = [
    ("ttsp50", "Time to safepoint, p50", "µs", 0, lambda t: 1000 * t["gc"]["to_safe_ms"]["p50"]),
    ("ttspmax", "Time to safepoint, longest", "µs", 0, lambda t: 1000 * t["gc"]["to_safe_ms"]["max"]),
    ("pause50", "Program stopped, p50 per pause", "ms", 0, lambda t: t["gc"]["pause_ms"]["p50"]),
    ("pausemax", "Program stopped, longest pause", "ms", 0, lambda t: t["gc"]["pause_ms"]["max"]),
    ("stallmax", "Longest block of a thread (estimate)", "ms", 0, lambda t: t["stall_max"]),
]


def table(rows, arms):
    return [dict(k=k, name=n, unit=u, more=m, v={a: val(ts, f) for a, ts in arms.items()}) for k, n, u, m, f in rows]


def minus(xs, ys):
    """Parts of the intervals xs that no interval in ys covers."""
    out = []
    for a, b in xs:
        for c, d in ys:
            if d <= a or c >= b:
                continue
            if c > a:
                out.append([a, c])
            a = max(a, d)
        if a < b:
            out.append([a, b])
    return out


def strip(t, ms0, ms1):
    t0 = t["_m"]["t0"]
    x = lambda v: round((v - t0) / MS - ms0, 2)
    inside = lambda iv: [[max(0, x(a)), min(ms1 - ms0, x(b))] for a, b in iv if x(b) > 0 and x(a) < ms1 - ms0]
    ends = {c["end"]: c for c in t["_c"]}
    pts, limit = [], []
    for p in t["_p"]:
        pts.append([x(p["arm"]), round(p["occ"] / MIB, 1)])
        c = ends.get(p["release"])
        pts.append([x(p["release"]), round((c["live"] if c and "live" in c else p["occ"]) / MIB, 1)])
        if c and "goal" in c:
            limit.append([x(p["release"]), round(c["goal"] / MIB, 1)])
    # every application thread blocked although the world is not stopped
    edges = sorted(e for v in t["_blocked"].values() for a, b in v for e in ((a, 1), (b, -1)))
    n, depth, since, every = len(t["_blocked"]), 0, None, []
    for at, d in edges:
        depth += d
        if depth == n and since is None:
            since = at
        elif depth < n and since is not None:
            every.append([since, at]); since = None
    world = [[p["arm"], p["release"]] for p in t["_p"]]
    mark = [[a["release"], b["arm"]] for a, b in zip(t["_p"], t["_p"][1:]) if a["name"] == "initial mark"]
    both = lambda iv: sum(b - a for a, b in iv) / (ms1 - ms0) * 100
    stops, waits = inside(world), minus(inside(every), inside(world))
    return dict(ms=ms1 - ms0, heap=pts, limit=limit, stop=stops, blocked=waits, mark=inside(mark),
                stopped=both(stops), waiting=both(waits), cycles=len({c["end"] for c in t["_c"] if 0 < x(c["end"]) < ms1 - ms0}))


def scaling():
    """Delay of a request that arrives at a random moment, against live data. Written by scaling/scale*.py."""
    got, name = {}, None
    for f in ("scale.txt", "scale2.txt"):
        for line in open(f"{HERE}/scaling/{f}") if os.path.exists(f"{HERE}/scaling/{f}") else []:
            if m := re.match(r"([\d.]+)GiB (\w+) rep\d exit=0 .*?peak_rss=([\d.]+)GiB(.*)", line):
                full = re.search(r"full (\d+)", m[4])
                name = (float(m[1]), m[2], float(m[3]), int(full[1]) if full else None)
            elif name and (m := re.search(r"ops/s=(\d+).*random arrival p50=([\d.]+) p90=([\d.]+) p99=([\d.]+).*share of time ([\d.]+)%", line)):
                got.setdefault(name[1], {}).setdefault(name[0], []).append((*[float(x) for x in m.groups()], name[2], name[3]))
                name = None
    out = {}
    for a, by in got.items():
        out[a] = []
        for gib, rs in sorted(by.items()):
            mid = lambda i: round(sum(r[i] for r in rs) / len(rs), 3)
            out[a].append(dict(gib=gib, p99=[mid(3), min(r[3] for r in rs), max(r[3] for r in rs)], ops=mid(0), stall=mid(4), rss=mid(5),
                               full=None if rs[0][6] is None else min(r[6] for r in rs), runs=len(rs)))
    return out


def busy():
    """Every core busy, from scaling/go-saturation/sat.py: mean, lowest and highest over its runs."""
    path = HERE + "/scaling/go-saturation/results.json"
    rs = json.load(open(path)) if os.path.exists(path) else []
    out = {}
    for a in ("go", *ARMS):
        out[a] = []
        for kind, room in (("compute", 1), ("alloc", .25), ("alloc", 1), ("alloc", 4)):
            ts = [r for r in rs if (r["arm"], r["kind"], r["room"]) == (a, kind, room)]
            if ts:
                f = lambda k: [round(x, 4) for x in (sum(r[k] or 0 for r in ts) / len(ts), min(r[k] or 0 for r in ts), max(r[k] or 0 for r in ts))]
                out[a].append(dict(kind=kind, room=room, **{k: f(k) for k in ("ops", "r_in", "r_out", "active", "gc_cores", "assist", "p50", "p99", "mb", "longest", "hold", "held")}))
    return out


def main():
    out = dict(arms=ARMS, loads=[])
    for mb, name in (("0:0", "None"), ("0:300", "300 MB/s"), ("0:1200", "1,200 MB/s"), ("0:4000", "4,000 MB/s")):
        a = pick("service", demand=mb)
        out["loads"].append(dict(name=name, outcomes=table(OUTCOMES, a), pauses=table(PAUSES, a),
                                 split={k: [round(100 * v[0]["gc"]["stopped_share"], 1), round(100 * v[0]["wait_share"], 1)] for k, v in a.items()}))
    out["memory"] = {a: [] for a in ARMS}
    for f in (64, 128, 256, 512):
        e = pick("envelope", float_mb=f, gcthreads=4)
        for a, ts in e.items():
            out["memory"][a].append(dict(room=f, mem=val(ts, OUTCOMES[4][4]), p99=val(ts, OUTCOMES[2][4]), work=val(ts, OUTCOMES[0][4]), cpu=val(ts, OUTCOMES[5][4])))
        if f == 256:
            out["strips"] = {a: strip(ts[0], 1000, 2000) for a, ts in e.items()}
    s = {}
    for key, live in (("empty", 0), ("live", 128)):
        q = pick("tracing", live=live, gcthreads=4, survive=0)
        s[key] = {}
        for a, ts in q.items():
            ts = [t for t in ts if t["opts"].get("shape") != "narrow"]
            w = ts[0]["gc"]["pause_work"]
            s[key][a] = [round(100 * w[k] / w["capacity_ms"], 1) for k in ("working_ms", "searching_ms", "parked_ms")]
    out["threads"] = s
    out["speedup"] = {a: [] for a in ARMS}
    for n in (1, 2, 4):
        for a, ts in pick("tracing", live=128, gcthreads=n, survive=0).items():
            ts = [t for t in ts if t["opts"].get("shape") != "narrow"]
            out["speedup"][a].append([n, *val(ts, lambda t: t["gc"]["pause_ms"]["p50"])])
    out["scaling"] = scaling()
    out["busy"] = busy()
    out["rates"] = {a: [] for a in ARMS}
    for r in (200, 400, 800, 1200, 1600, 2400):
        for a, ts in pick("load", rate=r).items():
            out["rates"][a].append(dict(rate=r, **{k: val(ts, f) for k, _, _, _, f in OUTCOMES if k in ("p50", "p99", "late")}))
    out["survive"] = {a: [] for a in ARMS}
    for s in (.02, .2, .8):
        for a, ts in pick("generational", survive=s, mutations=0).items():
            out["survive"][a].append(dict(share=s, time=val(ts, lambda t: t["elapsed_s"]), cpu=val(ts, lambda t: t["cpu_s"])))
    out["trigger"] = {}
    for live in (64, 256):
        rows = [(f, pick("trigger", live=live, trigger=f).get("cimmix")) for f in (.1, .25, .5, .75, .9)]
        out["trigger"][live] = [dict(at=f, work=val(ts, OUTCOMES[0][4]), p99=val(ts, OUTCOMES[2][4]), blocked=val(ts, lambda t: 100 * t["blocked_share"])) for f, ts in rows if ts]
    alltr = [json.load(open(p)) for p in glob.glob(HERE + "/raw/*/trial.json")]
    one = [t for t in alltr if t["seed"] == 1 and t["arm"] in ARMS]
    out["quality"] = dict(trials=sum(t["arm"] in ARMS for t in alltr), failed=sum(bool(t.get("failure")) for t in alltr if t["arm"] in ARMS),
                          pass1=len(one), busy=sum((t.get("foreign") or 0) > .25 for t in one))
    os.makedirs(HERE + "/site", exist_ok=True)
    with open(HERE + "/site/data.js", "w") as f:
        f.write("window.D=" + json.dumps(out, separators=(",", ":")) + ";\n")
    return out


if __name__ == "__main__":
    o = main()
    print({k: o[k] for k in ("threads", "speedup", "scaling", "quality")})
