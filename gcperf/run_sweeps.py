#!/usr/bin/env python3
"""The suites of run.py on a Mac, plus the live-data comparison with Go and V8. One run at a time.

usage: run_sweeps.py [--suite NAME]... [--reps 5] [--out raw-sweeps] [--list]

Same programs and settings as on Linux, except: 2 background and 2 GC threads, so that they fit on the 4 fast
cores; longer service runs; a thread that keeps service runs
on fast cores; and 5 times the work in the jobs of fixed size. Runs that have a record are skipped.
Rules for rejection are those of run_mmu.py and look at the machine, never at the results.
"""
import argparse, array, json, os, random, re, shutil, signal, subprocess, sys, time
import mac, run as L, run_mmu as R

HERE = os.path.dirname(os.path.abspath(__file__))
SECONDS, LEAD = 6, 1
TREES = {0.125: 2740, 0.25: 5480, 0.5: 10950, 1: 21900, 2: 43800}  # GiB live, as in scaling/scale.py
SCALE_SECONDS, SCALE_REPS = 8, 3
MAX_MB = 9000  # a program that needs more would make the Mac compress memory


def suites():
    out = {}
    for name in ("service", "load", "envelope", "trigger", "tracing", "generational"):
        ts = []
        for t in L.SUITES[name]():
            o = dict(t["opts"]); g = t.get("gcthreads", 4)
            if t["arm"] not in R.ARMS or o.get("mutations") or o.get("shape") == "narrow" or o.get("live") in (32, 384):
                continue  # not on the page
            if name == "trigger" and t["trigger"] is None or name == "envelope" and g != 4:
                continue
            if "ops" in o:
                o["ops"] *= 5
            if "seconds" in o:
                # Without it, macOS runs light and medium loads partly or wholly on slow cores. See probe.c
                o.update(seconds=SECONDS, lead=LEAD, keep=1)
            ts.append(dict(t, threads=2, gcthreads=g if name == "tracing" and o["live"] else 2, opts=o))
        out[name] = ts
    out["scale"] = [dict(arm=a, gib=g, threads=1, gcthreads=3) for g in TREES for a in ("go", "v8", *R.ARMS)]
    return out


def command(t, out, events):
    if t["suite"] != "scale":
        cmd = L.julia_command(t, out, events)
        return [f"{R.TREES}{t['arm']}/usr/bin/julia", *cmd[1:]], HERE, {"JULIA_GC_COUNT_FREED_ARRAYS": "1", "JULIA_GC_GROWTH_LIMIT_65852": "1", **t.get("env", {})}
    n, s = str(TREES[t["gib"]]), str(SCALE_SECONDS)
    env = {"DUMP": out + "/ops.bin"}
    if t["arm"] == "go":  # one program thread and 3 fast cores to spare, as for Julia
        return ["./goattr", n, "200", "0", s], HERE + "/scaling", {"ATTR": "1", "GOMAXPROCS": "4", **env}
    if t["arm"] == "v8":
        return ["node", "--trace-gc", f"--max-old-space-size={MAX_MB}", "attr2.mjs", n, "200", s], HERE + "/scaling", env
    return [f"{R.TREES}{t['arm']}/usr/bin/julia", "--startup-file=no", "--gcthreads=3", "attr2.jl", n, "200", s], HERE + "/scaling", env


def run_once(t, out):
    shutil.rmtree(out, ignore_errors=True); os.makedirs(out)
    service = t.get("opts", {}).get("mode") == "service"
    events = L.write_schedule(out + "/schedule.bin", t["seed"], SECONDS, t["rate"]) if service else None
    cmd, cwd, extra = command(t, out, events)
    rfd, wfd = R.channel(len(events or []))
    env = {**os.environ, "JULIA_LOAD_PATH": "@:@stdlib", "RUST_BACKTRACE": "0", "GCPERF_EVENT_FD": str(rfd), **extra}
    squeezed0, hot, why = mac.squeezed(), mac.thermal() or 0, None
    log = open(out + "/stdout.txt", "wb")
    p = subprocess.Popen(cmd, cwd=cwd, stdin=subprocess.DEVNULL, stdout=log, stderr=open(out + "/stderr.txt", "wb"), pass_fds=[rfd], env=env)
    R.CHILDREN.append(p); os.close(rfd)
    gen = mark = last = None
    mem, peak, limit = array.array("Q"), 0, time.monotonic() + 90
    while p.poll() is None:
        s = mac.process(p.pid)
        if s is None:
            break
        mem.append(time.clock_gettime_ns(time.CLOCK_MONOTONIC_RAW)); mem.append(s[1]); peak = max(peak, s[1])
        if mark is None:
            line = open(out + "/stdout.txt", "rb").readline()
            if t["suite"] == "scale" or line.startswith(b"READY") and line.endswith(b"\n"):
                if service:
                    start = int(line.split()[1])
                    gen = subprocess.Popen([HERE + "/loadgen", out + "/schedule.bin", out + "/sent.bin", str(start)], stdout=wfd)
                    R.CHILDREN.append(gen); os.close(wfd); wfd = None
                mark = (mac.busy(), s, time.monotonic())
        else:
            last = (mac.busy(), s, time.monotonic())
        hot = max(hot, mac.thermal() or 0)
        if peak > MAX_MB * 2**20 or time.monotonic() > limit:
            why = "needs too much memory for this Mac" if peak > MAX_MB * 2**20 else "timeout"; p.kill()
        time.sleep(0.005)
    p.wait(); log.close()
    if wfd is not None:
        os.close(wfd)
    if gen:
        gen.wait()
    mem.tofile(open(out + "/rss.bin", "wb"))
    foreign = cpu = fast = late = None
    if last and last[2] - mark[2] > .2:
        dt = last[2] - mark[2]; cpu, fast = ((last[1][k] - mark[1][k]) / dt for k in (0, 2))
        foreign = max(0.0, (last[0] - mark[0]) / dt - cpu)
    if p.returncode and not why:
        why = f"exit {p.returncode}"
    squeezed = mac.squeezed() - squeezed0
    if gen:
        sent = array.array("Q", open(out + "/sent.bin", "rb").read())
        late = max((s - start - e[0] for s, e in zip(sent, events)), default=0) / 1e6
    small = t["suite"] not in ("scale", "tracing")
    keeper = t.get("opts", {}).get("keep", 0)
    reject = why or ("too short to check" if foreign is None else f"other programs used {foreign:.2f} cores" if foreign > R.MAX_FOREIGN else
                     f"a request was sent {late:.1f} ms late" if late is not None and late > R.MAX_LATE_MS else
                     f"{100 * (cpu - fast) / (cpu - keeper):.0f}% of CPU time on slow cores" if small and cpu - fast > R.MAX_SLOW * (cpu - keeper) else
                     f"thermal pressure {hot}" if hot else f"{squeezed:.0f} MiB of memory compressed or swapped" if squeezed > R.MAX_SQUEEZED_MIB else None)
    rec = dict(t, cmd=cmd, failure=why, rejected=reject, foreign=foreign, cpu=cpu, cpu_fast=fast, sender_late_ms=late, thermal=hot, squeezed_mib=squeezed, peak_mb=peak / 2**20, wall=time.time())
    json.dump(rec, open(out + "/trial.json", "w"))
    return rec


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--suite", action="append", choices=suites()); ap.add_argument("--reps", type=int, default=5)
    ap.add_argument("--out", default=HERE + "/raw-sweeps"); ap.add_argument("--list", action="store_true")
    ap.add_argument("--gcthreads", type=int, help="instead of the suite's number"); ap.add_argument("--no-keeper", action="store_true", help="without the busy thread that keeps service runs on fast cores")
    a = ap.parse_args()
    signal.signal(signal.SIGTERM, lambda *_: sys.exit(1))
    if a.list:
        for n, ts in suites().items():
            print(n, len(ts))
        return
    if subprocess.run(["pgrep", "-f", "mmu.jl|workload.jl|attr2"], capture_output=True).returncode == 0:
        sys.exit("another run is still active")
    if shutil.disk_usage(HERE).free < 5e9:
        sys.exit("needs 5 GB of free disk space")
    awake = subprocess.Popen(["caffeinate", "-i", "-m", "-w", str(os.getpid())])
    for seed in range(1, a.reps + 1):
        plan = [(f"{n}-{i:02d}-s{seed}", dict(t, suite=n, seed=seed)) for n in a.suite or list(suites()) for i, t in enumerate(suites()[n])
                if n != "scale" or seed <= SCALE_REPS]
        random.Random(f"sweeps{seed}").shuffle(plan)
        for name, t in plan:
            out = f"{a.out}/{name}"
            if os.path.exists(out + "/trial.json"):
                continue
            t = dict(t, gcthreads=a.gcthreads or t["gcthreads"], opts={**t["opts"], "keep": 0} if a.no_keeper and "opts" in t else t.get("opts", {}))
            for k in range(R.RETRIES + 1):
                r = run_once(dict(t, id=name, attempt=k), out)
                print(f"{name} {t['arm']} foreign={r['foreign'] or 0:.2f} peak={r['peak_mb']:.0f} {r['rejected'] or 'ok'}", flush=True)
                if not r["rejected"] or k == R.RETRIES or "too much memory" in r["rejected"]:
                    break
                shutil.rmtree(f"{out}.rejected{k}", ignore_errors=True); os.rename(out, f"{out}.rejected{k}"); time.sleep(5)
            time.sleep(.5)
    awake.terminate()


if __name__ == "__main__":
    main()
