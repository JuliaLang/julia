#!/usr/bin/env python3
"""Marking time inside and outside the two threads' live trees, from runs of a build with mac-packets.patch.   usage: mac-outside.py RUN_DIR..."""
import struct, sys
tree = [0, 0]; rest = [0, 0]; cycles = 0
for d in sys.argv[1:]:
    last = {}
    for t, k, tid, a, b in sorted(struct.iter_unpack("<QIIQQ", open(d + "/trace.bin", "rb").read())):
        if k == 7 and b: cycles += 1
        elif k == 21: last[tid] = a
        elif k == 22 and tid in last:
            ns = last.pop(tid)
            s = tree if 1_300_000 < a < 1_700_000 else rest  # one thread's 64 MiB is 1.398 M objects of 48 bytes
            s[0] += ns; s[1] += a
for n, (ns, objs) in (("trees", tree), ("everything else", rest)):
    print(f"{n}: {ns / cycles / 1e6:.0f} ms and {objs / cycles / 1e6:.2f} M objects per cycle, {ns / max(1, objs):.0f} ns each")
print(cycles, "cycles")
