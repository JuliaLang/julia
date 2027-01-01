#!/usr/bin/env python3
"""ConcurrentImmix with and without the final-mark fix, builds alternating. 2 GC threads, no busy thread.

usage: mac-fix.py PREFIX OUT_DIR [reps]   (trees PREFIXfix-cimmix and PREFIXnofix-cimmix)
"""
import os, statistics as st, sys
HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE + "/..", HERE]
import build_site as B, run_mmu as R, run_sweeps as S, importlib.util as iu
spec = iu.spec_from_file_location("share", HERE + "/linux-share.py"); share = iu.module_from_spec(spec); spec.loader.exec_module(share)
SETTINGS = [(256, None), (512, None), (256, .25)]  # headroom in MiB, share of it used when marking starts

if __name__ == "__main__":
    prefix, out, reps = sys.argv[1], sys.argv[2], int(sys.argv[3]) if len(sys.argv) > 3 else 3
    base = next(t for t in S.suites()["envelope"] if t["arm"] == "cimmix"); got = {}
    for s in range(1, reps + 1):
        for room, at in SETTINGS:
            for build in (("nofix", "fix") if s % 2 else ("fix", "nofix")):
                R.TREES = f"{prefix}{build}-"; d = f"{out}/envelope-{room}-{at}-{build}-s{s}"
                t = dict(base, suite="envelope", id=os.path.basename(d), seed=s, float_mb=room, gcthreads=2, opts=dict(base["opts"], keep=0), trigger=at)
                if at: t["env"] = {"JULIA_GC_TRIGGER_FRACTION": str(at)}
                r = S.run_once(t, d); c = share.cyc(d); b = B.load(d); m = lambda k: st.median(x[k] for x in c)
                got.setdefault((room, at or 0, build), []).append([m("rq"), m("held"), m("mark"), m("stop"), 100 * b["gc"]["stopped_share"], 100 * b["wait_share"], b["lat"]["all"]["p99"], r["peak_mb"]])
                print(os.path.basename(d), len(c), r["rejected"] or "ok", flush=True)
    print("\nheadroom, start, build: median (lowest-highest) over runs\n  request ms | held ms | mark ms | final stop ms | stopped % | blocked % | p99 ms | peak MiB")
    for k, v in sorted(got.items()):
        print(k, " | ".join("%.3g (%.3g-%.3g)" % (st.median(x), min(x), max(x)) for x in zip(*v)))
