#!/usr/bin/env python3
"""Linux: 2 GC threads, program on 4 cores and load generator on a fifth, one run at a time.

usage: linux-finalmark-run.py out-dir [reps] [arm]
Same trial as the envelope suite. Settings are interleaved, and no run is dropped: interference is recorded with each.
"""
import os, random, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
import run as R

out, reps, arm = sys.argv[1], int((sys.argv + [6])[2]) if len(sys.argv) > 2 else 6, sys.argv[3] if len(sys.argv) > 3 else "cimmix"
for seed in range(1, reps + 1):
    order = [64, 128, 256, 512]
    random.Random(f"finalmark{seed}").shuffle(order)
    for f in order:
        helper, *cpus = R.quietest(R.cpu_list("32-63"), 5)
        t = dict(arm=arm, float_mb=f, gcthreads=2, rate=200, suite="envelope", seed=seed, id=f"envelope-g2-f{f}-s{seed}",
                 opts=dict(mode="service", live=128, demand="0:1500", seconds=3))
        r = R.run_once(t, f"{out}/{t['id']}", cpus, helper)
        print(t["id"], r["failure"] or "ok", "foreign=%.3f sibling=%.3f" % (r["foreign"] or 0, r["sibling"] or 0), flush=True)
