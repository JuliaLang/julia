#!/usr/bin/env python3
"""Prints the events of cycles whose marking ran wholly in the pause.   usage: mac-cut.py [-n MAX] RUN_DIR..."""
import json, struct, sys
NAME = {1: "ARM", 2: "ALL_SAFE", 7: "RELEASE", 14: "REQUEST", 15: "UNPARK", 16: "PARK", 17: "ALL_PARKED", 18: "DRAINED"}
args = sys.argv[1:]; left = int(args[args.index("-n") + 1]) if "-n" in args else 6
for d in [a for a in args if "/" in a]:
    if json.load(open(d + "/trial.json"))["arm"] != "cimmix": continue
    ev = sorted(struct.iter_unpack("<QIIQQ", open(d + "/trace.bin", "rb").read()))
    for i, (t, k, tid, a, b) in enumerate(ev):
        if k != 7 or not b or not left: continue
        arm = next((e[0] for e in ev[i:] if e[1] == 1), None)
        if arm is None or arm - t > 5e6: continue
        left -= 1; ids = {}; print("==", d.split("/")[-1], "ARM after %.0f us. Events from 20 us before the release, us:" % ((arm - t) / 1e3))
        for e in ev[max(0, i - 12):]:
            if e[0] > arm + 30e3: break
            if e[0] >= t - 20e3 and e[1] in NAME:
                w = ids.setdefault(e[2], len(ids)); x = f"worked {e[3] / 1e3:.1f} us, {e[4]} packets" if e[1] == 16 else f"found {e[4] if e[4] < 1e9 else 'all'}" if e[1] == 17 else ""
                print(f"  {(e[0] - t) / 1e3:8.1f} thread {w} {NAME[e[1]]} {x}")
