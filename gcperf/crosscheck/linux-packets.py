# What each marking packet did (needs a build with mac-packets.patch).   usage: linux-packets.py RUN_DIR...
import os, sys, struct, collections, statistics as st
ORI = {0: "roots", 1: "satb", 2: "overflow"}
cyc = []
for d in sys.argv[1:]:
    ph = c = None; last = {}
    for t, k, tid, a, b in sorted(struct.iter_unpack("<QIIQQ", open(d + "/trace.bin", "rb").read())):
        if k == 1 and c: ph, c["arm"] = "final", t
        elif k == 7:
            if ph == "final": c["stop"] = (t - c["arm"]) / 1e6; cyc.append(c)
            c, ph = (dict(rel=t, p=[]), "conc") if b else (None, None)
        elif k == 21 and c: last[tid] = (t, a, b, ph, c)
        elif k == 22 and tid in last:
            t1, dur, w, p, o = last.pop(tid); o["p"].append((p, ORI[w >> 56], dur / 1e6, w & 0xffffffffff, (w >> 40) & 0xffff, a, (t1 - dur - o["rel"]) / 1e6))
print("cycles", len(cyc))
for nm, G in (("stop>12ms", [c for c in cyc if c["stop"] > 12]), ("stop<=12ms", [c for c in cyc if c["stop"] <= 12])):
    if not G: continue
    print(nm, "cycles", len(G))
    for key in sorted({(p[0], p[1]) for c in G for p in c["p"]}):
        s = [[p for p in c["p"] if p[:2] == key] for c in G]
        print("   %-5s %-8s ms/cycle %6.1f  packets %5.1f  newly marked objects %9.0f" % (*key, st.mean(sum(p[2] for p in x) for x in s), st.mean(len(x) for x in s), st.mean(sum(p[5] for p in x) for x in s)))
tot = [(sum(p[2] for p in c["p"]), sum(p[5] for p in c["p"])) for c in cyc]
print("all: ms/cycle %.0f, objects/cycle %.0f, ns/object %.1f" % (st.median(x[0] for x in tot), st.median(x[1] for x in tot), st.median(x[0] * 1e6 / x[1] for x in tot)))
c = cyc[len(cyc) // 2]; print("one cycle, packets over 1 ms: phase origin ms initial spilled marked start ns/object")
for p in sorted(c["p"], key=lambda p: -p[2]):
    if p[2] > 1: print("   %-5s %-8s %7.2f %6d %3d %9d %7.2f %6.1f" % (*p, p[2] * 1e6 / max(1, p[5])))
fast = [[p for p in c["p"] if p[2] > 1 and p[5] > 300000 and p[2] * 1e6 / p[5] < 80] for c in cyc]
print("tree blocks (over 300k objects, under 80 ns each): ms/cycle %.0f, objects %.0f, ns/object %.0f; everything else: ms/cycle %.0f, objects %.0f, ns/object %.0f" % (lambda a, b, x, y: (a, b, a * 1e6 / b, x, y, x * 1e6 / y))(
    st.median(sum(p[2] for p in f) for f in fast), st.median(sum(p[5] for p in f) for f in fast),
    st.median(sum(p[2] for p in c["p"]) - sum(p[2] for p in f) for c, f in zip(cyc, fast)), st.median(sum(p[5] for p in c["p"]) - sum(p[5] for p in f) for c, f in zip(cyc, fast))))
print("long stops, ms in the pause: stop | roots satb overflow")
for c in sorted(cyc, key=lambda c: -c["stop"]):
    if c["stop"] > 12: print("   %6.1f |" % c["stop"], *("%6.1f" % sum(p[2] for p in c["p"] if p[:2] == ("final", o)) for o in ORI.values()))
