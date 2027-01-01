#!/usr/bin/env python3
"""Cut cycles against the time the bucket was really disabled. Needs runs of a build with mac-disable.patch.   usage: mac-disable.py RUN_DIR...

The head start of the first worker is counted to event 23, logged just before the bucket is disabled, and to REQUEST, logged
once the mutator holds the workers' lock.
"""
import collections, json, statistics as st, struct, sys

def cycles(path):
    c = None
    for t, k, tid, a, b in sorted(struct.iter_unpack("<QIIQQ", open(path, "rb").read())):
        if k == 1:
            if c and c["off"] and c["req"]: yield dict(c, cut=t - c["rel"] < 5e6)
            c = None
        elif k == 7: c = dict(rel=t, off=None, req=None, woke=None) if b else None
        elif c and k in (14, 15, 23):
            n = {14: "req", 15: "woke", 23: "off"}[k]; c[n] = c[n] or t

if __name__ == "__main__":
    g = collections.defaultdict(list)
    for d in sys.argv[1:]: g[json.load(open(d + "/trial.json"))["gcthreads"]] += cycles(d + "/trace.bin")
    for n, cs in sorted(g.items()):
        lag = sorted((c["req"] - c["off"]) / 1e3 for c in cs)
        print("GC threads", n, "cycles", len(cs), "| disabled us p50 %.1f | REQUEST logged later by, us: p10 %.1f p50 %.1f p90 %.1f max %.1f" % (st.median((c["off"] - c["rel"]) / 1e3 for c in cs), *(lag[int(p * (len(lag) - 1))] for p in (.1, .5, .9, 1))))
        for name, key in (("disabling", "off"), ("REQUEST", "req")):
            out = []
            for lo, hi in ((-1e9, 0), (0, 1), (1, 3), (3, 7), (7, 1e9)):
                s = [c for c in cs if lo <= ((c[key] - c["woke"]) / 1e3 if c["woke"] else -1) < hi]
                out.append(f"{'<0' if lo < 0 else '>7' if hi > 1e8 else f'{lo}-{hi}'}: {sum(c['cut'] for c in s)}/{len(s)}")
            print("   cut/all by head start over", name, "|", "  ".join(out))
