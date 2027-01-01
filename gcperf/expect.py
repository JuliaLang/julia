#!/usr/bin/env python3
"""python3 expect.py <dir with data.js> [<dir with measured data.js>]

Integrity must hold for any data. Fidelity compares simulated with measured data. Both set the exit status.
Hypotheses are what the page is expected to show. Real data may contradict them, so they are only reported."""
import json, math, sys

read = lambda d: json.loads(open(d + "/data.js").read()[9:].rstrip().rstrip(";"))
D = read(sys.argv[1]); ARMS = D["arms"]; bad = 0


def metric(d, load, k):
    return next(({a: v and v[0] for a, v in r["v"].items()} for r in d["loads"][load]["outcomes"] + d["loads"][load]["pauses"] if r["k"] == k))


def check(kind, name, f, counts=True):
    global bad
    try: ok = f()
    except Exception as e: ok = None; name += f" ({e!r})"
    bad += counts and not ok
    print(f"{kind:11}{'yes' if ok else 'NO '} {name}")


solid = lambda a: [p for p in D["scaling"][a] if not p.get("guess") and p["full"] != 0]
grow = lambda a: solid(a)[-1]["p99"][0] / solid(a)[0]["p99"][0]
size = lambda a: solid(a)[-1]["gib"] / solid(a)[0]["gib"]
overlap = lambda xs, ys: any(min(b, d) - max(a, c) > .02 for a, b in xs for c, d in ys)

rows = [r for l in D["loads"] for r in l["outcomes"] + l["pauses"]]
check("integrity", "every collector has every metric at every load", lambda: all(set(r["v"]) == set(ARMS) for r in rows) and len(D["loads"]) == 4)
check("integrity", "only work without background load is missing", lambda: all(v or r["k"] == "work" for r in rows for v in r["v"].values()))
check("integrity", "percentages lie in 0-100 and values lie inside their ranges", lambda: all(v[1] <= v[0] <= v[2] and (r["unit"] != "%" or 0 <= v[1] and v[2] <= 100) for r in rows for v in r["v"].values() if v))
check("integrity", "median <= p99 and longest", lambda: all(metric(D, i, a)[c] <= metric(D, i, b)[c] for i in range(4) for a, b in (("p50", "p99"), ("ttsp50", "ttspmax"), ("pause50", "pausemax"), ("pausemax", "stallmax")) for c in ARMS))
check("integrity", "all four headroom settings, five trigger settings and three measured heap sizes are present", lambda: all(len(D["memory"][a]) == 4 for a in ARMS) and all(len(v) == 5 for v in D["trigger"].values()) and all(len(solid(a)) >= 2 for a in D["scaling"]))
check("integrity", "timeline bands do not overlap and match their captions", lambda: all(not overlap(s["stop"], s["blocked"]) and abs(sum(b - a for a, b in s["stop"]) / 10 - s["stopped"]) < .5 for s in D["strips"].values()))

if len(sys.argv) > 2:
    M = read(sys.argv[2])
    limit = dict(work=1.35, p99=1.8, mem=1.2, cpu=1.35, pausemax=1.6, stallmax=1.6)
    for k, tol in limit.items():
        off = [(max(x / y, y / x), D["loads"][i]["name"], a) for i in range(4) for a in ARMS if (x := metric(D, i, k)[a]) and (y := metric(M, i, k)[a])]
        check("fidelity", f"{k}: within {tol}x at every load; worst {max(off)[0]:.2f}x ({max(off)[2]}, {max(off)[1]})", lambda: max(off)[0] <= tol)
    for k in ("p99", "work", "mem", "cpu"):
        def rank(d, i):  # pairs that differ by more than 15%
            v = metric(d, i, k); return {(a, b) for a in ARMS for b in ARMS if v[a] is not None and v[a] > 1.15 * v[b]}
        flips = [(D["loads"][i]["name"], p) for i in range(4) for p in rank(D, i) if p[::-1] in rank(M, i)]
        check("fidelity", f"{k}: no ranking reversed {flips or ''}", lambda: not flips)
    lost = lambda d, i, a: sum(d["loads"][i]["split"][a])
    check("fidelity", "time threads could not run: within 15 points at every load", lambda: max(abs(lost(D, i, a) - lost(M, i, a)) for i in range(4) for a in ARMS) <= 15)

H = lambda n, f: check("hypothesis", n, f, False)
H("stock has the lowest p99 delay at every load", lambda: all(min(m, key=m.get) == "stock" for m in (metric(D, i, "p99") for i in range(4))))
H("the longest time to safepoint is under 2% of the longest pause", lambda: all(metric(D, i, "ttspmax")[a] / 1000 < .02 * metric(D, i, "pausemax")[a] for i in range(4) for a in ARMS))
H("ConcurrentImmix has the shortest typical pause, yet blocks threads for the largest share of time under load", lambda: all(min(m, key=m.get) == "cimmix" for m in (metric(D, i, "pause50") for i in range(4))) and all(max(ARMS, key=lambda a: sum(D["loads"][i]["split"][a])) == "cimmix" for i in range(4)))
H("both MMTk collectors finish at least 2x more work with the most headroom than with the least", lambda: all(D["memory"][a][-1]["work"][0] > 2 * D["memory"][a][0]["work"][0] for a in ("sticky", "cimmix")))
H("stock's typical delay stays under 1 ms up to the highest request rate, and both MMTk collectors slow down at least 10x", lambda: all(p["p50"][0] < 1 for p in D["rates"]["stock"]) and all(D["rates"][a][-1]["p50"][0] > 10 * D["rates"][a][0]["p50"][0] for a in ("sticky", "cimmix")))
H("StickyImmix matches stock when few new objects survive, and nears ConcurrentImmix when many do", lambda: D["survive"]["sticky"][0]["time"][0] < 1.5 * D["survive"]["stock"][0]["time"][0] and D["survive"]["sticky"][-1]["time"][0] > .6 * D["survive"]["cimmix"][-1]["time"][0])
H("ConcurrentImmix finishes more work the later it starts marking", lambda: all(v[-1]["work"][0] > 1.5 * v[0]["work"][0] for v in D["trigger"].values()))
H("p99 wait grows with live data on every Julia collector, at least with its square root", lambda: all(grow(a) > size(a) ** .5 for a in ARMS))
H("Go's and V8's p99 wait grows less than 3x over the same sizes", lambda: grow("go") < 3 and grow("v8") < 3)
H("StickyImmix gains most from more GC threads", lambda: max(ARMS, key=lambda a: D["speedup"][a][0][1] / D["speedup"][a][-1][1]) == "sticky")
sys.exit(bool(bad))
