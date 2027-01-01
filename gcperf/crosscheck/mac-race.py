#!/usr/bin/env python3
"""Does the final pause of ConcurrentImmix get long when a marking worker wakes up only after the pause was requested?

usage: mac-race.py RUN_DIR...   (directories with trace.bin; needs no analyze.py)
Per cycle: first REQUEST and the time the last of the marking workers that took part woke up, both after the
InitialMark RELEASE, and the busy time of the workers inside the final pause.
"""
import collections, os, statistics as st, struct, sys

ARM, RELEASE, REQUEST, UNPARK, PARK, ALL_PARKED = 1, 7, 14, 15, 16, 17


def cycles(path):
    ev = sorted(struct.iter_unpack("<QIIQQ", open(path, "rb").read()), key=lambda e: e[0])
    out, c, phase = [], None, None
    for t, kind, tid, a, b in ev:
        if kind == RELEASE:
            if phase == "final":
                out.append(dict(c, stop=(t - c["arm"]) / 1e6))
            phase, c = ("conc", dict(rel=t, req=None, woke={}, conc=0, final=0)) if b else (None, None)
        elif c is None:
            continue
        elif kind == ARM:
            phase, c["arm"] = "final", t
        elif kind == REQUEST and c["req"] is None:
            c["req"] = (t - c["rel"]) / 1e3
        elif kind == UNPARK and phase == "conc":
            c["woke"].setdefault(tid, (t - c["rel"]) / 1e3)
        elif kind == PARK:
            c[phase] += a / 1e6
    return [c for c in out if c["req"] is not None and c["woke"]]


if __name__ == "__main__":
    print("run | cycles | request us | last worker woke us | final stop ms | long if woke after request | long if before | busy ms per cycle, all marking")
    total = collections.Counter()
    for d in sys.argv[1:]:
        cs = cycles(d + "/trace.bin")
        if not cs:
            continue
        workers = max(len(c["woke"]) for c in cs)
        late = lambda c: len(c["woke"]) < workers or max(c["woke"].values()) > c["req"]
        n = collections.Counter((late(c), c["stop"] > 20) for c in cs); total += n
        m = lambda f: st.median(map(f, cs))
        print(os.path.basename(d.rstrip("/")), "|", len(cs), "| %.0f | %.0f | %.1f |" % (m(lambda c: c["req"]), m(lambda c: max(c["woke"].values())), m(lambda c: c["stop"])),
              f"{n[True, True]}/{n[True, True] + n[True, False]} | {n[False, True]}/{n[False, True] + n[False, False]} | %.0f" % m(lambda c: c["conc"] + c["final"]))
    print("all: long after a late wake-up %d of %d, otherwise %d of %d" % (total[True, True], total[True, True] + total[True, False], total[False, True], total[False, True] + total[False, False]))
