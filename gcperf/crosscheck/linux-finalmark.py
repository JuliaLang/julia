#!/usr/bin/env python3
"""ConcurrentImmix: where marking ran, per cycle. Exploratory; see linux-finalmark.md.

usage: linux-finalmark.py [raw-dir] [--suite envelope] [--json out.json]

A cycle runs from the release of the initial mark to the release of the final mark. Times are in ms.
  mark      initial-mark release to final-mark ARM
  stop      final-mark ARM to release
  asked     initial-mark release to the first REQUEST
  blocked   first REQUEST to the final release: the longest time a polling thread can be held
  con, inp  time GC workers spent in work packets before and inside the stop (wall time, includes preemption)
  kind      cut: mark < 5 ms. leftover: stop > 2 x the run group's 10th percentile. drained: the rest
Runs with lost trace events are rejected.
"""
import argparse, collections, glob, json, os, struct, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
import analyze as A

def q(v, p): return A.quantile(sorted(v), p)

def cycles(d):
    trial, meta = (json.load(open(f"{d}/{f}.json")) for f in ("trial", "meta"))
    if meta.get("trace_lost"): raise ValueError("lost trace events")
    out, c, rel, arm = [], None, None, None
    for t, k, tid, a, b in sorted(struct.iter_unpack("<QIIQQ", open(f"{d}/trace.bin", "rb").read())):
        if k == A.ARM:
            arm = t
            if c: c.update(mark=(t - rel) / 1e6, occ_arm=b / A.MB)
        elif k == A.RELEASE and arm:
            if c:
                c["stop"] = (t - arm) / 1e6
                if c["asked"] is not None:
                    c["blocked"] = (t - rel) / 1e6 - c["asked"]
                    out.append(c)
            c = dict(run=os.path.basename(d), gc=trial.get("gcthreads", 4), float_mb=trial.get("float_mb"), foreign=trial.get("foreign"),
                     con=0, inp=0, asked=None, occ=a / A.MB) if b else None
            rel, arm = t, None
        elif c and k == A.PARK: c["inp" if arm else "con"] += a / 1e6
        elif c and k == A.REQUEST and c["asked"] is None: c["asked"] = (t - rel) / 1e6
    return out

if __name__ == "__main__":
    ap = argparse.ArgumentParser(); ap.add_argument("raw", nargs="?", default="raw"); ap.add_argument("--suite", default="envelope"); ap.add_argument("--json")
    o = ap.parse_args(); groups, runs = collections.defaultdict(list), 0
    for d in sorted(glob.glob(f"{o.raw}/{o.suite}-*")):
        try:
            if not json.load(open(d + "/trial.json"))["arm"].startswith("cimmix"): continue
            cs = cycles(d); runs += 1
        except (OSError, ValueError, KeyError) as e:
            print("rejected", d, e, file=sys.stderr); continue
        for c in cs: groups[c["gc"], c["float_mb"]].append(c)
    print(f"{runs} runs\n gc float kind         n |  mark   stop  asked blocked | con+inp cpu | inp cpu | (con+inp)/gc / (mark+stop)")
    for key, cs in sorted(groups.items()):
        ran = [c["stop"] for c in cs if c["mark"] >= 5]; base = q(ran, .1) if ran else 0
        for c in cs: c["kind"] = "cut" if c["mark"] < 5 else "leftover" if c["stop"] > 2 * base else "drained"
        for kind in ("drained", "leftover", "cut"):
            s = [c for c in cs if c["kind"] == kind]
            if not s: continue
            m = lambda f: q([f(c) for c in s], .5)
            print(f"{key[0]:3} {key[1]:5} {kind:8} {len(s):5} | {m(lambda c: c['mark']):5.1f} {m(lambda c: c['stop']):6.1f} {m(lambda c: c['asked']):6.2f} {m(lambda c: c['blocked']):7.1f} |"
                  f" {m(lambda c: c['con'] + c['inp']):11.0f} | {m(lambda c: c['inp']):7.0f} | {m(lambda c: (c['con'] + c['inp']) / c['gc'] / (c['mark'] + c['stop'])):.2f}")
    if o.json: json.dump([c for cs in groups.values() for c in cs], open(o.json, "w"))
