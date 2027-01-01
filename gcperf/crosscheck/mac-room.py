#!/usr/bin/env python3
"""How full the heap is when ConcurrentImmix starts marking, and how soon the final pause is asked for.   usage: mac-room.py RUN_DIR..."""
import collections, json, statistics as st, struct, sys
MIB = 2**20
rows = collections.defaultdict(list)
for d in sys.argv[1:]:
    t = json.load(open(d + "/trial.json"))
    if t["arm"] != "cimmix":
        continue
    goal = rel = None; occ = 0
    period = []
    for at, kind, tid, a, b in sorted(struct.iter_unpack("<QIIQQ", open(d + "/trace.bin", "rb").read()), key=lambda e: e[0]):
        if kind == 10: goal, live = b, a
        elif kind == 1: occ = b
        elif kind == 7:
            if b and goal: rel, first = at, (goal - occ) / MIB; period.append(at)
            elif not b: rel = None
        elif kind == 14 and rel:
            rows[t.get("float_mb"), t["gcthreads"]].append((first, (at - rel) / 1e3, live / MIB)); rel = None
print("float GCthreads cycles | room left when marking starts, MiB: p10 p50 p90 | first request, us: p10 p50 p90 | live MiB")
for k, v in sorted(rows.items(), key=str):
    q = lambda i: " ".join("%.1f" % x for x in (sorted(r[i] for r in v)[int(p * (len(v) - 1))] for p in (.1, .5, .9)))
    print(*k, len(v), "|", q(0), "|", q(1), "| %.0f" % st.median(r[2] for r in v))
