#!/usr/bin/env python3
"""Do workers that wake before the logged REQUEST find the bucket already closed?   usage: mac-empty.py RUN_DIR...

Counts cycles in which a worker woke and parked again without a packet before the REQUEST, by whether the cycle was cut.
Root packets are waiting at that time, so an idle wake-up means that the bucket was already disabled (or not yet visible).
"""
import collections, json, struct, sys
g = collections.defaultdict(collections.Counter)
for d in sys.argv[1:]:
    t = json.load(open(d + "/trial.json"))
    if t["arm"] != "cimmix": continue
    c = None
    for at, k, tid, a, b in sorted(struct.iter_unpack("<QIIQQ", open(d + "/trace.bin", "rb").read())):
        if k == 1:
            if c and c["req"]:
                early = [p for p in c["parks"] if p[0] < c["req"]]
                g[t["gcthreads"]]["cut" if at - c["rel"] < 5e6 else "not cut", "idle wake-up before REQUEST" if any(p[1] == 0 for p in early) else "none"] += 1
            c = None
        elif k == 7: c = dict(rel=at, req=None, up=set(), parks=[]) if b else None
        elif c and k == 14: c["req"] = c["req"] or at
        elif c and k == 15: c["up"].add(tid)
        elif c and k == 16 and tid in c["up"]: c["parks"].append((at, b))
for n, c in sorted(g.items()): print("GC threads", n, {" / ".join(k): v for k, v in sorted(c.items())})
