# Share of cycles marked wholly in the pause, by the first worker's head start over the REQUEST.   usage: linux-lead.py RUN_DIR...
import sys, os, json, struct, collections
B = [-1e9, 0, 1, 2, 3, 4, 5, 7, 10, 1e9]
def cycles(d):
    out = []; c = None; arm = None
    for t, k, i, a, b in sorted(struct.iter_unpack("<QIIQQ", open(d + "/trace.bin", "rb").read())):
        if k == 1:
            arm = t
            if c and c["rq"]: c["mark"] = (t - c["rel"]) / 1e6; out.append(c); c = None
        elif k == 7 and arm: c = dict(rel=t, rq=None, w=None) if b else None; arm = None
        elif c and k == 14 and c["rq"] is None: c["rq"] = t
        elif c and k == 15 and c["w"] is None: c["w"] = t
    return out
g = collections.defaultdict(list)
for d in sys.argv[1:]:
    t = json.load(open(d + "/trial.json")); g[t["gcthreads"]] += cycles(d)
for n, cs in sorted(g.items()):
    lead = lambda c: -1 if c["w"] is None else (c["rq"] - c["w"]) / 1e3
    print("GC threads", n, "cycles", len(cs), "| head start us: cut/all |", "  ".join("%s: %d/%d" % ("<0" if lo < -1 else ">10" if hi > 1e8 else f"{lo}-{hi}", sum(c["mark"] < 5 for c in s), len(s)) for lo, hi in zip(B, B[1:]) for s in [[c for c in cs if lo <= lead(c) < hi]]))
