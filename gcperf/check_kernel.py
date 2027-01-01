#!/usr/bin/env python3
"""Compare the workers' self-measurement with the kernel's own record of the same run.

usage: check_kernel.py <arm> [workers]

Records one run with Xcode's System Trace, which needs no admin rights, and computes the time each worker was
off a core from both sources. The kernel says when a thread ran; the self-measurement knows wall minus CPU time.
"""
import glob, json, os, shutil, signal, subprocess, sys, tempfile
import xml.etree.ElementTree as ET
import numpy as np
import mmu, run_mmu as R


def states(path):
    """{tid: [(start, end, state)]} from an export of the thread-state table, whose values refer to earlier ones by id."""
    seen, out = {}, {}
    for _, row in ET.iterparse(path, events=("end",)):
        if row.tag != "row":
            continue
        for e in row.iter():
            if "id" in e.attrib:
                seen[e.attrib["id"]] = e
        get = lambda tag: next((seen[e.attrib["ref"]] if "ref" in e.attrib else e for e in row if e.tag == tag), None)
        th = get("thread")
        if th is not None:
            tid = next((seen[e.attrib["ref"]] if "ref" in e.attrib else e for e in th if e.tag == "tid"), None)
            a, d = int(get("start-time").text), int(get("duration").text)
            out.setdefault(int(tid.text) & 0xffffffff, []).append((a, a + d, get("thread-state").text))
    return out


NEED_GB = 6  # one check uses up to about 3 GB for a moment


def leftovers():
    """Files that xctrace leaves behind: a raw recording of up to 1.25 GB each time, and work folders after a crash."""
    place = lambda name: subprocess.check_output(["getconf", name], text=True).strip()
    return set(glob.glob(place("DARWIN_USER_TEMP_DIR") + "/instruments*.ktrace") +
               glob.glob(place("DARWIN_USER_CACHE_DIR") + "/com.apple.dt.InstrumentsCLI/path_manager/xrtmp__*"))


def stop(*_):
    raise SystemExit("FAILED: stopped")


def main():
    for s in (signal.SIGTERM, signal.SIGALRM, signal.SIGHUP):
        signal.signal(s, stop)  # so that the clean-up below also runs on a timeout
    signal.alarm(100)
    if shutil.disk_usage(R.HERE).free < NEED_GB * 1e9:
        raise SystemExit(f"FAILED: needs {NEED_GB} GB of free disk space")
    if subprocess.run(["pgrep", "-x", "xctrace|Instruments"], capture_output=True).stdout:
        raise SystemExit("FAILED: Instruments is in use, and its files could not be told from ours")
    before, tmp, children = leftovers(), tempfile.mkdtemp(prefix="gcperf-"), []
    try:
        return check(tmp, children)
    finally:
        signal.alarm(0)
        for p in children:
            if p.poll() is None:
                p.kill()
            p.wait()
        shutil.rmtree(tmp, ignore_errors=True)
        for p in leftovers() - before:
            shutil.rmtree(p, ignore_errors=True) if os.path.isdir(p) else os.remove(p)


def check(tmp, children):
    arm, workers = sys.argv[1], int(sys.argv[2]) if len(sys.argv) > 2 else 2
    run = tmp + "/run"; os.makedirs(run)
    t = dict(arm=arm, workers=workers, room_mb=256, live=256, seconds=12, warm=3)
    # The process must outlive the recording: threads of a process that is gone have no names in it
    with open(tmp + "/linger.jl", "w") as f:
        f.write(f'include("{R.HERE}/mmu.jl"); println("DONE"); flush(stdout); sleep(60)\n')
    command = [tmp + "/linger.jl" if c == R.HERE + "/mmu.jl" else c for c in R.command(t, run, 0)]
    julia = subprocess.Popen(command, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, text=True,
                             env=dict(os.environ, JULIA_LOAD_PATH="@:@stdlib", GCPERF_EVENT_FD="0"))
    children.append(julia)
    until = lambda word: next(l for l in julia.stdout if l.startswith(word))
    until("READY")
    # Attach once the run is ready. A recording of the whole process reaches the size limit of 1.25 GB and is cut off.
    record = subprocess.Popen(["xcrun", "xctrace", "record", "--template", "System Trace", "--no-prompt", "--time-limit", "5s",
                               "--output", tmp + "/k.trace", "--attach", str(julia.pid)], stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    children.append(record)
    said = record.communicate(timeout=80)[0]
    if not os.path.exists(tmp + "/k.trace"):
        raise SystemExit("FAILED: no recording: " + said[-400:])
    until("DONE")
    made = subprocess.Popen(["xcrun", "xctrace", "export", "--input", tmp + "/k.trace", "--output", tmp + "/s.xml", "--xpath",
                             '/trace-toc/run[@number="1"]/data/table[@schema="thread-state"]'], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    children.append(made); made.wait()
    kern = states(tmp + "/s.xml")
    m = json.load(open(run + "/meta.json")); ev = mmu.read_trace(run + "/trace.bin", m["trace_lost"])
    pauses, arm_at = [], None
    for e in ev:
        if e[1] == mmu.ARM: arm_at = e[0]
        elif e[1] == mmu.RELEASE and arm_at: pauses.append((arm_at, e[0])); arm_at = None
    ok, offset, rows = True, None, []
    for i, tid in enumerate(m["background_tids"]):
        s = np.fromfile(f"{run}/worker{i + 1}.bin", np.int64).reshape(-1, 5)
        mine_t, mine_off = s[:, 0], np.concatenate([[0], np.cumsum(np.diff(s[:, 0]) - np.diff(s[:, 1]))])
        ks = sorted(kern.get(tid, []))
        edges = np.array([x for a, b, _ in ks for x in (a, b)], float)
        off = np.cumsum([0 if k % 2 == 0 else (0 if ks[k // 2][2] == "Running" else ks[k // 2][1] - ks[k // 2][0]) for k in range(len(edges))])
        # The two clocks differ by a constant. Find it once, from the first worker, by lining up the long gaps.
        if offset is None:
            # A true match lines up both ends of nearly every gap. Adjacent kernel states off a core are one gap.
            gaps = []
            for a, b, st in ks:
                if st != "Running":
                    if gaps and a - gaps[-1][1] < 2e4:
                        gaps[-1][1] = b
                    else:
                        gaps.append([a, b])
            gk = np.array([g for g in gaps if g[1] - g[0] > 3e5], float)
            g = np.diff(mine_off); at = np.nonzero(g > 3e5)[0]
            gm = np.stack([mine_t[at + 1] - g[at], mine_t[at + 1]], 1).astype(float)
            inside = lambda c: gm[(gm[:, 0] > edges[0] + c + 1e6) & (gm[:, 1] < edges[-1] + c - 1e6)]
            score = lambda c: sum(np.abs(gk + c - x).max(1).min() < 1e5 for x in gm)
            cand = {round(x[1] - y[1], -4) for x in gm for y in gk if abs((x[1] - x[0]) - (y[1] - y[0])) < 1e5}
            if not cand:
                raise SystemExit(f"FAILED: none of {len(gm)} gaps matches one of the kernel's {len(gk)}")
            offset = max(cand, key=score)
            gm = inside(offset)
            share = score(offset) / max(1, len(gm))
            near = [x - gk[np.abs(gk + offset - x).max(1).argmin()] for x in gm if np.abs(gk + offset - x).max(1).min() < 1e5]
            offset = float(np.median([n[1] for n in near]))
            if share < .9:
                raise SystemExit(f"FAILED: only {share:.0%} of {len(gm)} gaps line up, so the clocks cannot be matched")
            print(f"{arm}: {share:.0%} of {len(gm)} gaps over 0.3 ms line up")
        lo, hi = max(m["t0"], edges[0] + offset), min(m["t1"], edges[-1] + offset)
        kat = lambda x: np.interp(np.asarray(x) - offset, edges, off)
        mat = lambda x: np.interp(x, mine_t, mine_off)
        K, M = float(kat(hi) - kat(lo)), float(mat(hi) - mat(lo)); span = hi - lo
        w = 1e7; st = np.arange(lo, hi - w, 1e5)
        diff = (mat(st + w) - mat(st)) - (kat(st + w) - kat(st))
        print(f"{arm} worker {i + 1}: {span / 1e9:.2f} s, off a core: self {M / 1e6:.3f} ms, kernel {K / 1e6:.3f} ms, difference {(M - K) / span * 100:+.3f}% of the time; "
              f"least time on a core in any 10 ms: self {(w - (mat(st + w) - mat(st)).max()) / 1e6:.3f} ms, kernel {(w - (kat(st + w) - kat(st)).max()) / 1e6:.3f} ms; "
              f"per 10 ms window the two differ by p50 {np.median(abs(diff)) / 1e3:.1f} us, p99 {np.quantile(abs(diff), .99) / 1e3:.1f} us")
        ok &= abs(M - K) / span < .01 and span > 2.5e9
        rows.append(dict(arm=arm, worker=i + 1, self_ms=M / 1e6, kernel_ms=K / 1e6, pct=(M - K) / span * 100, p50_us=float(np.median(abs(diff))) / 1e3, p99_us=float(np.quantile(abs(diff), .99)) / 1e3))
    print("within 1%" if ok else "FAILED: differs by more than 1%")
    path = os.path.join(R.HERE, "mmu-kernel.json")
    old = json.load(open(path)) if os.path.exists(path) else []
    json.dump([r for r in old if r["arm"] != arm] + rows, open(path, "w"))
    return not ok


if __name__ == "__main__":
    raise SystemExit(main())
