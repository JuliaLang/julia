#!/usr/bin/env python3
"""Simulated data for the page: python3 simulate_site.py <outdir> [<dir with measured data.js>]. The output is not a measurement.

The constants are fitted to the quiet first pass and to scaling/scale.txt. With a second argument, simulated and measured values
are printed side by side. Memory in MiB, time in ms, rates in MiB/ms."""
import json, math, os, random, sys

ARMS = ["stock", "sticky", "cimmix"]
LIVE = 200                                              # after a full collection: 128 MiB of data and the runtime
CAP = dict(stock=5.3, sticky=4.7, cimmix=3.8)           # allocation rate while the program runs flat out
OVERHEAD = dict(stock=245, sticky=250, cimmix=205)      # process memory outside the heap
TTSP = dict(stock=(.0026, 1.7), sticky=(.030, .95), cimmix=(.027, .95))  # median, log spread
MARK = [155, 170, 125, 125]                                              # one ConcurrentImmix marking phase, mostly the system image
LOADS = [(0, "None"), (300, "300 MB/s"), (1200, "1,200 MB/s"), (4000, "4,000 MB/s")]
# Per background load: allocation between collections, collections per full one, share of cycles that finish marking in the last pause.
ROOM = dict(stock=[35, 65, 108, 176], sticky=[77, 95, 137, 146], cimmix=[52, 112, 122, 130])
EVERY = dict(stock=[8, 10, 14, 20], sticky=[4, 4, 5, 7])
HEADROOM = [(64, 1, 20), (128, 10, 14), (256, 18, 8), (512, 10**9, 5)]  # MiB, collections per full one: StickyImmix, stock
IN_PAUSE = [.5, .7, .88, .4]
SLOW = [1.9, 3, 1.65, 1.79]                                   # ConcurrentImmix request service time, fitted to the measured delays


def pause(arm, room, full):
    if arm == "stock":
        return 53 if full else 1.05 * math.sqrt(room)
    return 110 + 128 / 1.15 if full else max(9, 1.55 * math.sqrt(room) - 3)


def run(arm, room, demand, ms, every=20, in_pause=.25, mark=125):
    rnd = random.Random(7)
    t = owed = done = old = 0.0
    n, stops, waits, tops, marks = 0, [], [], [], []
    live = LIVE + (min(90, .4 * room) if arm == "stock" else 10)
    pts, limit = [[0, live]], [[0, live + room]]

    def allocate(amount, until=1e18):
        """Run the program until it has allocated `amount` or reached `until`. Returns what is left."""
        nonlocal t, owed, done
        while amount > 1e-6 and t < min(ms, until) - 1e-9:
            rate = CAP[arm] if owed > 1e-6 else min(CAP[arm], demand)
            dt = min(amount / rate, min(ms, until) - t)
            if owed > 1e-6 and rate > demand:
                dt = min(dt, owed / (rate - demand) + 1e-6)
            owed = max(0.0, owed + (demand - rate) * dt); done += rate * dt; amount -= rate * dt; t += dt
        return amount

    def stop(d):
        nonlocal t, owed
        m, s = TTSP[arm]
        s = m * math.exp(rnd.gauss(0, s)); d += s
        stops.append([t, t + d, s]); t += d; owed += demand * d

    def wait(d):
        nonlocal t, owed
        waits.append([t, t + d]); t += d; owed += demand * d

    while t < ms:
        n += 1; wob = rnd.uniform(.88, 1.12); base = live + old; top = base + room
        if arm == "cimmix":
            if allocate(.93 * room) > 1e-6: break
            pts.append([t, base + .93 * room]); begun = t; stop(.7 * wob); pts.append([t, base + .93 * room])
            end = t + mark * wob; left = allocate(.07 * room, end); pts.append([t, top - left]); rest = max(0, end - t)
            if rnd.random() < in_pause:
                stop(rest + 2)
            else:
                if rest: wait(rest); pts.append([t, top - left])
                stop(2.5 * wob)
            marks.append([begun, t]); tops.append(top); pts.append([t, live])
        else:
            if allocate(room) > 1e-6: break
            tops.append(top); pts.append([t, top]); full = n % every == every // 2
            stop(pause(arm, room, full) * wob)
            old = 0 if full or arm == "stock" else min(400, old + .11 * room)
            pts.append([t, live + old]); limit.append([t, live + old + room])
    return dict(marks=marks, stops=stops, waits=waits, pts=pts, limit=limit, share=min(1, done / (demand * ms)), top=sum(tops) / len(tops))


def q(xs, p):
    return xs[min(len(xs) - 1, int(p * len(xs)))]


def service(arm, room, mbs, every=20, in_pause=.25, ms=8000, rate=360, slow=1, mark=125):
    """`mbs` is in MiB/s, as in workload.jl. The service itself allocates about 100 MiB/s."""
    demand = (mbs + 100) / 1000
    r = run(arm, room, demand, ms, every, in_pause, mark)
    busy = sorted([s[0], s[1]] for s in r["stops"] + r["waits"])
    rnd, free, lat, i = random.Random(2), 0.0, [], 0
    frames, dues, u = [k / .06 for k in range(int(ms * .06))], [], 0.0
    while (u := u + rnd.expovariate((rate - 60) / 1000)) < ms:
        dues.append(u)
    for due in sorted(frames + dues):  # Poisson requests and 60 frames per second, served in order
        at = max(due, free); left = slow * (.15 + rnd.expovariate(1 / .2))
        while i < len(busy) and busy[i][1] <= at: i += 1
        j = i
        while j < len(busy) and busy[j][0] < at + left:
            if busy[j][0] <= at: at = busy[j][1]
            else: left += busy[j][1] - busy[j][0]
            j += 1
        free = at + left; lat.append(free - due)
    lat.sort()
    stopped, waited = (sum(min(ms, s[1]) - s[0] for s in r[k]) / ms for k in ("stops", "waits"))
    joined = []
    for a, b in busy:
        if joined and a <= joined[-1][1]: joined[-1][1] = b
        else: joined.append([a, b])
    d, tt = sorted(s[1] - s[0] for s in r["stops"]), sorted(1000 * s[2] for s in r["stops"])
    tracing = min(1, len(r["stops"]) / 2 * mark / ms) if arm == "cimmix" else stopped
    return dict(work=100 * max(0, r["share"] * (mbs + 100) - 100) / mbs if mbs else None, p50=q(lat, .5), p99=q(lat, .99), late=100 * sum(x > 16.7 for x in lat) / len(lat),
                mem=OVERHEAD[arm] + r["top"], cpu=.3 + r["share"] * mbs * .00055 + 3 * tracing, ttsp50=q(tt, .5), ttspmax=tt[-1],
                pause50=q(d, .5), pausemax=d[-1], stallmax=max(b - a for a, b in joined), n=1000 * len(d) / ms,
                split=[100 * stopped, 100 * waited], **{k: r[k] for k in ("pts", "limit", "stops", "waits", "marks")})


NAMES = [("work", "Background work completed", "%", 1), ("p50", "Typical delay (p50)", "ms", 0), ("p99", "Slow delay (p99)", "ms", 0),
         ("late", "Events later than one 60 Hz frame", "%", 0), ("mem", "Memory used, average", "MiB", 0), ("cpu", "CPU used, average cores", "", 0)]
PAUSES = [("ttsp50", "Time to safepoint, p50", "µs", 0), ("ttspmax", "Time to safepoint, longest", "µs", 0), ("pause50", "Program stopped, p50 per pause", "ms", 0),
          ("pausemax", "Program stopped, longest pause", "ms", 0), ("stallmax", "Longest block of a thread (estimate)", "ms", 0)]


def spread(v, unit=""):
    """Same shape as real data, but a simulation has no range over runs."""
    return None if v is None else [round(v, 4)] * 3


def scaling(gib):
    """p99 wait in ms and share of time in stalls: fitted from 128 MiB to 4 GiB, and to 16 GiB where a run completed; extrapolated elsewhere."""
    L = gib * 1024; steps = math.log2(L / 128); x = math.sqrt(L / 128)
    return dict(go=(.07, .2), v8=(10.3 + 1.7 * steps, 39 + 3.2 * steps), stock=(15 + .223 * L, 29 + 1.5 * steps),
                cimmix=(200 + .32 * L, 74 + 1.3 * steps), sticky=(150 + .74 * L, 100 * x / (1 + x)))


def main(outdir, measured=None):
    out = dict(simulated=True, arms=ARMS, loads=[])
    for i, (mbs, name) in enumerate(LOADS):
        r = {a: service(a, ROOM[a][i], mbs, EVERY.get(a, [20] * 4)[i], IN_PAUSE[i], slow=SLOW[i] if a == "cimmix" else 1, mark=MARK[i]) for a in ARMS}
        t = lambda rows: [dict(k=k, name=n, unit=u, more=m, v={a: spread(r[a][k], u) for a in ARMS}) for k, n, u, m in rows]
        out["loads"].append(dict(name=name, outcomes=t(NAMES), pauses=t(PAUSES), split={a: r[a]["split"] for a in ARMS}))
    out["memory"], out["strips"] = {a: [] for a in ARMS}, {}
    for room, sticky, stock in HEADROOM:
        for a in ARMS:
            r = service(a, room, 1500, sticky if a == "sticky" else stock, ms=8000 if room > 64 else 3000, rate=260, slow=1.25 if a == "cimmix" else 1)
            out["memory"][a].append(dict(room=room, **{k: spread(r[k], "%" if k == "work" else "") for k in ("mem", "p99", "work", "cpu")}))
            if room == 256:
                x = lambda v: round(v - 1000, 2)
                iv = lambda rs: [[max(0, x(s[0])), min(1000, x(s[1]))] for s in rs if x(s[1]) > 0 and x(s[0]) < 1000]
                out["strips"][a] = dict(ms=1000, heap=[[x(u), round(v, 1)] for u, v in r["pts"]], limit=[[x(u), round(v, 1)] for u, v in r["limit"]],
                                        stop=iv(r["stops"]), blocked=iv(r["waits"]), mark=iv(r["marks"]))
                g = out["strips"][a]
                g.update(stopped=sum(q - p for p, q in g["stop"]) / 10, waiting=sum(q - p for p, q in g["blocked"]) / 10,
                         cycles=sum(0 < x(m[1]) < 1000 for m in r["marks"]) if a == "cimmix" else sum(0 < x(s[1]) < 1000 for s in r["stops"]))
    out["scaling"] = {}
    for gib in (.125, 1, 4, 16, 32):
        for a, (p99, stall) in scaling(gib).items():
            out["scaling"].setdefault(a, []).append(dict(gib=gib, p99=spread(p99), stall=stall, full=None, runs=None, guess=gib > dict(stock=1, v8=4).get(a, 16)))
    pieces = dict(stock=(1.95, .33), sticky=(2.6, 10), cimmix=(.8, 1.4))  # pause = fixed part + shared part / threads
    out["speedup"] = {a: [[n, *spread(f + w / n)] for n in (1, 2, 4)] for a, (f, w) in pieces.items()}
    out["threads"] = dict(empty=dict(stock=[59, 2, 39], sticky=[81, 1, 18], cimmix=[63, 1, 36]), live=dict(stock=[86, .5, 13.5], sticky=[85.5, .5, 14], cimmix=[88.5, .5, 11]))
    # Quiet first-pass trials, rounded. Marking earlier frees less per cycle for the same marking work.
    rows = {64: ((.1, 18, 1700, 76), (.25, 41, 510, 82), (.5, 66, 124, 74), (.75, 84, 116, 65), (.9, 99, 112, 62)),
            256: ((.1, 18, 1800, 88), (.25, 27, 1200, 85), (.5, 47, 430, 79), (.75, 55, 240, 80), (.9, 63, 220, 76))}
    out["trigger"] = {k: [dict(at=f, work=spread(w), p99=spread(p), blocked=spread(b)) for f, w, p, b in v] for k, v in rows.items()}
    # Quiet first-pass trials, smoothed: request rate against delay, and a fixed job against the share of new objects that survive.
    out["rates"], out["survive"] = {}, {}
    for a, p50, p99, late in (("stock", (.55, .55, .55, .55, .55, .55), (45, 45, 45, 45, 45, 46), (6, 6, 7, 8, 8, 9)),
                              ("sticky", (1.9, 4, 20, 40, 75, 262), (219, 220, 222, 225, 260, 479), (35, 38, 50, 55, 62, 92)),
                              ("cimmix", (90, 200, 800, 1060, 1320, 2050), (300, 450, 1180, 1430, 1600, 2240), (80, 87, 98, 99, 99, 99))):
        out["rates"][a] = [dict(rate=r, p50=spread(x), p99=spread(y), late=spread(z)) for r, x, y, z in zip((200, 400, 800, 1200, 1600, 2400), p50, p99, late)]
    for a, sec, cpu in (("stock", (.38, .58, .68), (1.1, 1.9, 2.3)), ("sticky", (.39, 1.9, 2.1), (1.1, 7.1, 7.8)), ("cimmix", (2.4, 2.1, 2.2), (7.5, 6.5, 7.0))):
        out["survive"][a] = [dict(share=s, time=spread(x), cpu=spread(y)) for s, x, y in zip((.02, .2, .8), sec, cpu)]
    out["quality"] = dict(trials=0, failed=0, pass1=0, busy=0)
    os.makedirs(outdir, exist_ok=True)
    open(outdir + "/data.js", "w").write("window.D=" + json.dumps(out, separators=(",", ":")) + ";\n")
    if measured:
        real = json.loads(open(measured + "/data.js").read()[9:].rstrip().rstrip(";"))
        cell = lambda s, m: f"{s:9.3g} /{m:9.3g}" if s is not None and m is not None else " " * 20
        print(f"{'simulated / measured':44}" + "".join(f"{a:>21}" for a in ARMS))
        for s, m in zip(out["loads"], real["loads"]):
            for x, y in zip(s["outcomes"] + s["pauses"], m["outcomes"] + m["pauses"]):
                print(f"{s['name'][:10]:11}{x['name'][:32]:33}" + " ".join(cell(x["v"][a] and x["v"][a][0], y["v"][a] and y["v"][a][0]) for a in ARMS))
        for i, room in enumerate((64, 128, 256, 512)):
            for k in ("mem", "p99", "work", "cpu"):
                print(f"room {room:<6}{k:33}" + " ".join(cell(out["memory"][a][i][k][0], real["memory"][a][i][k][0]) for a in ARMS))


if __name__ == "__main__":
    main(*sys.argv[1:])
