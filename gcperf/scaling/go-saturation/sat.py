#!/usr/bin/env python3
"""Every core busy: 3 background threads, 1 request thread and the GC share 4 cores (Go's request sender uses a fifth). One run at a time. Writes results.json."""
import array, bisect, json, os, re, subprocess, sys, tempfile
H = os.path.dirname(os.path.abspath(__file__)); sys.path[:0] = [H, H + "/../.."]
import analyze as A, gosat
TREES, SECS = 21920, 8     # 1 GiB in Julia, about 0.7 GiB in Go


def julia(cpus, arm, kind, room):
    with tempfile.TemporaryDirectory(dir=H) as d:
        p = subprocess.run(["nice", "numactl", "--physcpubind=" + ",".join(map(str, cpus[:4])), "--membind=0", os.path.expanduser(f"~/repos/julia/gcperf-{arm}/usr/bin/julia"),
                            "--startup-file=no", "-t4", "--gcthreads=4", f"--heap-target-increment={room}M", H + "/sat.jl", str(TREES), kind, str(SECS), d],
                           capture_output=True, text=True, timeout=120)
        if p.returncode: raise RuntimeError(p.stderr[-400:])
        o = json.loads(p.stdout); t0, t1 = o["t0"], o["t1"]; el = (t1 - t0) / 1e9
        pauses, cycles, waits, work = A.parse_trace(d + "/trace.bin", t1)
        gc = A.union([[max(t0, c["t"]), min(t1, c["end"])] for c in cycles if c["end"] > t0 and c["t"] < t1])
        stop = A.union([[max(t0, q["arm"]), min(t1, q["release"])] for q in pauses if q["release"] > t0 and q["arm"] < t1])
        x = array.array("Q"); x.frombytes(open(d + "/done.bin", "rb").read()); x = sorted(v for v in x if t0 <= v < t1)
        inside = sum(bisect.bisect_left(x, b) - bisect.bisect_left(x, a) for a, b in gc); tg = sum(b - a for a, b in gc) / 1e9
        busy = sum(ns * (min(b, t1) - max(a, t0)) / max(1, b - a) for v in work["spans"].values() for a, b, ns, _ in v if b > t0 and a < t1) / 1e9
        return dict(ops=len(x) / el, r_in=inside / tg if tg > .02 else None, r_out=(len(x) - inside) / (el - tg), active=tg / el, stopped=sum(b - a for a, b in stop) / 1e9 / el,
                    gc_cores=busy / el, assist=0, longest=max((b - a for a, b in stop), default=0) / 1e6, gcs=len(gc), mb=o["mb"], hold=o["hold"], held=o["held"], **{k: o[k] for k in ("p50", "p99", "p999", "max", "svc50", "svc99")})


def go(cpus, kind, gogc):
    os.chdir(H); o = gosat.one(cpus, TREES, 3, kind, gogc, SECS)
    return dict(ops=o["ops_s"], r_in=o["r_in"], r_out=o["r_out"], active=o["mark"], stopped=None, gc_cores=o["dedicated"] + o["assist"] + o["idle_mark"], assist=o["assist"], longest=o["stw"],
                gcs=o["gcs"], mb=o["sys_mb"], hold=o["hold"], held=o["held"], **{k: o[k] for k in ("p50", "p99", "p999", "max", "svc50", "svc99")})


if __name__ == "__main__":
    s = gosat.idle(); cpus = [c for _, c in s]; print("cores", s, flush=True); out = []
    for rep in range(int(sys.argv[1])):
        for kind, mult in (("alloc", 1), ("alloc", 4), ("alloc", .25)):
            for arm in ("stock", "sticky", "cimmix", "go"):
                try: r = go(cpus, kind, int(100 * mult)) if arm == "go" else julia(cpus, arm, kind, int(1024 * mult))
                except Exception as e: print(arm, kind, mult, "FAILED", repr(e)[:400], flush=True); continue
                out.append(dict(arm=arm, kind=kind, room=mult, rep=rep, **r)); json.dump(out, open(H + "/results.json", "w"))
                print(f"{arm:7}{kind:8}x{mult:<5}r{rep} " + " ".join(f"{k}={'-' if v is None else format(v, '.3g')}" for k, v in r.items()), flush=True)
