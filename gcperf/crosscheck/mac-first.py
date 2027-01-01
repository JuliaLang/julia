#!/usr/bin/env python3
"""Is all marking left for the pause ("cut") exactly when no worker woke before the request?   usage: mac-first.py RUN_DIR..."""
import collections, importlib.util as iu, json, os, statistics as st, sys
spec = iu.spec_from_file_location("race", os.path.join(os.path.dirname(os.path.abspath(__file__)), "mac-race.py")); race = iu.module_from_spec(spec); spec.loader.exec_module(race)
g = collections.defaultdict(list)
for d in sys.argv[1:]:
    t = json.load(open(d + "/trial.json"))
    if t["arm"] == "cimmix":
        g[t["suite"], t["gcthreads"]] += race.cycles(d + "/trace.bin")
print("suite, GC threads | cycles | request us p50 | first worker woke us p10 p50 p90 | cut if it woke after the request | cut if before")
for k, cs in sorted(g.items()):
    n = collections.Counter((min(c["woke"].values()) > c["req"], (c["arm"] - c["rel"]) / 1e6 < 5) for c in cs)
    w = sorted(min(c["woke"].values()) for c in cs)
    print(*k, "|", len(cs), "| %.0f |" % st.median(c["req"] for c in cs), *("%.0f" % w[int(p * (len(w) - 1))] for p in (.1, .5, .9)), f"| {n[True, True]}/{n[True, True] + n[True, False]} | {n[False, True]}/{n[False, True] + n[False, False]}")
