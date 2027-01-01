# Test of share = held / max(B/demand, held + B/peak), B = memory allocated per cycle (from the trace).   usage: linux-formula.py RUN_DIR...
# peak is fitted once, on the float-256, 2-GC-thread runs, and used everywhere else unchanged.
import sys, json, struct, os, statistics as st
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..")); sys.path.insert(0, ".")
import analyze as A
def cyc(d):
    out, c, arm, live, goal, prev = [], None, None, None, None, None
    for t, k, tid, a, b in sorted(struct.iter_unpack("<QIIQQ", open(d + "/trace.bin", "rb").read())):
        if k == A.ARM:
            arm, occ = t, b
            if c: c["mark"] = (t - c["rel"]) / 1e6; c["occ_end"] = b
            else: ini = t
        elif k == A.POLICY: live, goal = a, b
        elif k == A.RELEASE and arm:
            if c:
                c["stop"] = (t - arm) / 1e6; c["end"] = t
                if c["rq"] is not None and c["live0"]: c["held"] = (t - c["rel"]) / 1e6 - c["rq"] + c["ini"]; c["live"], c["goal"] = live, goal; out.append(c)
                c = None
            elif b: c = dict(start=ini, rel=t, ini=(t - ini) / 1e6, rq=None, live0=live, room=(goal - occ) / 2**20 if goal else None)
            arm = None
        elif k == A.REQUEST and c and c["rq"] is None: c["rq"] = (t - c["rel"]) / 1e6
    for x, y in zip(out, out[1:]): x["period"], x["B"] = (y["start"] - x["start"]) / 1e6, (y["occ_end"] - x["live"]) / 2**20
    return [c for c in out if "period" in c and c["period"] < 20 * st.median(z["period"] for z in out if "period" in z)]
g = {}
for d in sys.argv[1:]:
    m = json.load(open(d + "/trial.json"))
    if not m["arm"].startswith("cimmix") or m["arm"] in ("cimmix-counted", "cimmix-fixed"): continue
    dem = float(m["opts"]["demand"].split(":")[1]); g.setdefault((m["arm"], m.get("gcthreads", 4), m.get("float_mb") or 0, dem), []).append((cyc(d), m))
med = lambda cs, f: st.median(f(c) for c in cs)
fit = [c for k, v in g.items() if k[:3] == ("cimmix", 2, 256) for r, _ in v for c in r]
peak = float(os.environ.get("PEAK", 0)) or (med(fit, lambda c: c["B"]) / med(fit, lambda c: c["period"] - c["held"]))
print("peak %.2f MiB/ms" % peak)
print("arm gc float demand | runs cycles | room MiB, goal MiB, B MiB | held, period, stop ms | cut % | share measured / formula | limited by")
for k, v in sorted(g.items()):
    cs = [c for r, _ in v for c in r]
    if len(cs) < 3: print(*k, "| too few cycles", len(cs)); continue
    H, P, B = (med(cs, lambda c, n=n: c[n]) for n in ("held", "period", "B")); D, F = (B / (k[3] * 1e6 / 2**20 / 1000)) if k[3] else 0, B / peak
    got = sum(c["held"] for c in cs) / sum(c["period"] for c in cs)
    print(*k, "|", len(v), len(cs), "| %.0f %.0f %.0f | %.0f %.0f %.1f | %.0f | %.0f / %.0f | %s" % (med(cs, lambda c: c["room"]), med(cs, lambda c: c["goal"] / 2**20), B, H, P, med(cs, lambda c: c["stop"]), 100 * sum(c["mark"] < 5 for c in cs) / len(cs), 100 * got, 100 * H / max(D, H + F), "demand" if D > H + F else "GC"))
