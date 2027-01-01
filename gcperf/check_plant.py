#!/usr/bin/env python3
"""Planted faults in real runs against what the analysis reports. usage: check_plant.py <raw-dir>   (after run_mmu.py --suite plant)"""
import glob, json, os, sys
import analyze as A, analyze_mmu as Z

rs = [Z.reduce(d) for d in sorted(glob.glob(sys.argv[1] + "/plant-*")) if "rejected" not in d and json.load(open(d + "/trial.json"))["opts"].get("fault_ms") != 0]
ok, rows = True, []
loss = lambda r, key="thread": 200 * (1 - next(x for x in r["mmu"] if x["ms"] == 200)[key])
for r in rs:
    if r["rejected"]:
        print("FAIL", r["id"], r["arm"], r["opts"], r["rejected"]); ok = False; continue
    f = r["opts"]
    planted = (r["planted"][1] - r["planted"][0]) / 1e6
    own = 0
    if f["fault"] == "gcstop":  # the rest of the same pause: stopping the threads, and everything after the planted part
        d = f"{sys.argv[1]}/{r['id']}"; lo, hi = r["planted"]
        p = next(p for p in A.parse_trace(d + "/trace.bin", hi)[0] if p["arm"] < lo and p["release"] > hi)
        own = ((p["safe"] - p["arm"]) + (p["release"] - p.get("mark0", hi))) / 1e6
    want, got = planted + own, loss(r)
    share = loss(r, "program") / got  # of 4 workers
    good = abs(got - want) < 1 and abs(share - (1 if f["fault"] == "gcstop" else .25)) < .02
    ok &= good
    rows.append(dict(arm=r["arm"], fault=f["fault"], planted=planted, own=own, measured=got, share=share))
    print(f"{'ok  ' if good else 'FAIL'} {r['arm']:7}{f['fault']:7} planted {planted:.3f} ms + the collection itself {own:.3f} ms, measured {got:.3f} ms, share of the 4 workers held {share:.3f}")
json.dump(rows, open(Z.HERE + "/mmu-plant.json", "w"))
raise SystemExit(not ok)
