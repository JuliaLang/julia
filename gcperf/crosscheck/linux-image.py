# Marking time and objects, system image against the rest (needs linux-image-count.patch).   usage: linux-image.py RUN_DIR...
import sys, struct, statistics as st
cyc = []
for d in sys.argv[1:]:
    c, last = None, {}; fin = False
    for t, k, i, a, b in sorted(struct.iter_unpack("<QIIQQ", open(d + "/trace.bin", "rb").read())):
        if k == 1: fin = c is not None
        elif k == 7:
            if c is not None and fin: cyc.append(c)
            c = [] if b else None
        elif k == 21: last[i] = a / 1e6
        elif k == 22 and i in last and c is not None: c.append((last.pop(i), a, b))   # ms, newly marked, scanned in image
# least squares over packets: ms = x * image objects + y * other objects
P = [p for c in cyc for p in c]; img = [p[2] for p in P]; oth = [max(0, p[1] - p[2]) for p in P]; ms = [p[0] for p in P]
aa, bb, ab = sum(x*x for x in img), sum(x*x for x in oth), sum(x*y for x, y in zip(img, oth)); ya, yb = sum(x*y for x, y in zip(img, ms)), sum(x*y for x, y in zip(oth, ms))
D = aa*bb - ab*ab; x, y = (ya*bb - yb*ab) / D, (yb*aa - ya*ab) / D
m = lambda f: st.median(f(c) for c in cyc)
print("cycles", len(cyc), "| per cycle: marking %.0f ms, image objects %.0f, other objects %.0f" % (m(lambda c: sum(p[0] for p in c)), m(lambda c: sum(p[2] for p in c)), m(lambda c: sum(max(0, p[1]-p[2]) for p in c))))
print("fit: image %.0f ns/object = %.0f ms per cycle; other %.0f ns/object = %.0f ms per cycle" % (x*1e6, x*m(lambda c: sum(p[2] for p in c)), y*1e6, y*m(lambda c: sum(max(0, p[1]-p[2]) for p in c))))
print("check without the fit, ms per cycle in packets by image share of their objects: over 90%%: %.0f, 10-90%%: %.0f, under 10%%: %.0f" % tuple(m(lambda c: sum(p[0] for p in c if lo <= p[2]/max(1, p[1], p[2]) <= hi)) for lo, hi in ((.9, 1), (.1, .8999999), (0, .0999999))))
