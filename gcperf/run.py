#!/usr/bin/env python3
"""Run suites of GC trials and record raw results.

usage: run.py [--suite NAME]... [--reps N] [--cpus 40-47] [--out DIR] [--list]

Each trial is a separate Julia process pinned to the 8 CPUs of the pool that were least busy just
before it. The event source lives on another CPU. Within a block (one seed) the order of trials is randomized. A trial
during which other processes used more than MAX_FOREIGN of the pinned CPUs can be run
again with --retries; the last attempt is kept, with the measured interference in its record.
"""
import argparse, array, concurrent.futures, itertools, json, os, random, shutil, struct, subprocess, sys, time

HERE = os.path.dirname(os.path.abspath(__file__))
TREES = os.path.expanduser("~/repos/julia/gcperf-")
ARMS = {  # name -> (binary, whether --gcthreads=N,M takes a concurrent worker count)
    "stock": (TREES + "stock/usr/bin/julia", False),
    "stock-pre": (TREES + "stock/usr-pre65852/bin/julia", False),
    "sticky": (TREES + "sticky/usr/bin/julia", False),
    "cimmix": (TREES + "cimmix/usr/bin/julia", True),
    # the same two binaries, but dead arrays' buffers are subtracted from MMTk's malloc counter
    "sticky-counted": (TREES + "sticky/usr/bin/julia", False),
    "cimmix-counted": (TREES + "cimmix/usr/bin/julia", True),
    # and with JuliaLang/julia#65852 ported to MMTk's copy of the goal heuristic
    "sticky-fixed": (TREES + "sticky/usr/bin/julia", False),
    "cimmix-fixed": (TREES + "cimmix/usr/bin/julia", True),
}
COUNTED = ("sticky-counted", "cimmix-counted")
FIXED = ("sticky-fixed", "cimmix-fixed")
MMTK = ("sticky", "cimmix")
MAX_FOREIGN = 0.25
PAGE = os.sysconf("SC_PAGE_SIZE")
TICK = os.sysconf("SC_CLK_TCK")
CLASS_NAMES = ["alloc", "mutate", "compute", "frame"]
FRAME_NS = 16_666_667


def cpu_list(s):
    out = []
    for part in s.split(","):
        a, _, b = part.partition("-")
        out += range(int(a), int(b or a) + 1)
    return out


def busy_ticks(cpus):
    want = {f"cpu{c}" for c in cpus}
    total = 0
    with open("/proc/stat") as f:
        for line in f:
            p = line.split()
            if p[0] in want:
                v = list(map(int, p[1:9]))
                total += sum(v) - v[3] - v[4]  # not idle or iowait
    return total


def siblings(cpus):
    out = set()
    for c in cpus:
        out |= set(cpu_list(open(f"/sys/devices/system/cpu/cpu{c}/topology/thread_siblings_list").read().strip()))
    return sorted(out - set(cpus))


def quietest(pool, n):
    """The n cores of `pool` whose two hardware threads were least busy over half a second."""
    pairs = {c: [c] + siblings([c]) for c in pool}
    before = {c: busy_ticks(p) for c, p in pairs.items()}
    time.sleep(0.5)
    load = {c: busy_ticks(p) - before[c] for c, p in pairs.items()}
    return sorted(sorted(pool, key=lambda c: load[c])[:n])


def write_schedule(path, seed, seconds, rate, frames=True):
    """Poisson arrivals for three request classes and a 60 Hz frame. Returns [(offset, class)]."""
    rng = random.Random(seed)
    events, t = [], 0.0
    while rate > 0:
        t += rng.expovariate(rate)
        if t >= seconds:
            break
        events.append((int(t * 1e9), rng.randrange(3)))
    if frames:
        events += [(k * FRAME_NS, 3) for k in range(int(seconds * 1e9) // FRAME_NS)]
    events.sort()
    with open(path, "wb") as f:
        for i, (t, c) in enumerate(events):
            f.write(struct.pack("<QII", t, i, c))
    return events


def julia_command(trial, out, events):
    binary, has_concurrent = ARMS[trial["arm"]]
    o = dict(trial["opts"], seed=trial["seed"])
    gc = trial.get("gcthreads", 4)
    flags = ["--startup-file=no", "--history-file=no",
             f"--threads={trial.get('threads', 3)},1",
             f"--gcthreads={gc},{min(trial.get('concurrent', gc), gc)}" if has_concurrent else f"--gcthreads={gc}"]
    if trial.get("float_mb"):
        flags.append(f"--heap-target-increment={trial['float_mb']}M")
    if trial.get("hint_mb"):
        flags.append(f"--heap-size-hint={trial['hint_mb']}M")
    if events is not None:
        o["events"] = len(events)
    return [binary, *flags, os.path.join(HERE, "workload.jl"), out, *(f"{k}={v}" for k, v in o.items())]


def run_once(trial, out, cpus, helper_cpu):
    shutil.rmtree(out, ignore_errors=True)
    os.makedirs(out)
    service = trial["opts"].get("mode") == "service"
    events = None
    if service:
        events = write_schedule(out + "/schedule.bin", trial["seed"], float(trial["opts"].get("seconds", 4)), trial.get("rate", 200))
    cmd = julia_command(trial, out, events)
    env = {**os.environ, "JULIA_LOAD_PATH": "@:@stdlib", "RUST_BACKTRACE": "0", **trial.get("env", {})}
    rfd, wfd = os.pipe()
    pin = ["nice", "-n", "10", "numactl", "--physcpubind=" + ",".join(map(str, cpus)), "--membind=1"]
    err = open(out + "/stderr.txt", "wb")
    # Not stdin: libuv makes that non-blocking.
    env["GCPERF_EVENT_FD"] = str(rfd)
    env["JULIA_GC_COUNT_FREED_ARRAYS"] = "1" if trial["arm"] in COUNTED + FIXED else "0"
    env["JULIA_GC_GROWTH_LIMIT_65852"] = "1" if trial["arm"] in FIXED else "0"
    p = subprocess.Popen(pin + cmd, stdin=subprocess.DEVNULL, pass_fds=[rfd], stdout=subprocess.PIPE, stderr=err, env=env)
    os.close(rfd)
    sibs = siblings(cpus)
    gen, samples, start, reason = None, array.array("Q"), None, None
    own_busy = [0, 0]
    os.set_blocking(p.stdout.fileno(), False)
    statm = f"/proc/{p.pid}/statm"
    t_launch, limit = time.monotonic(), trial.get("timeout", 45)
    cap = trial.get("cap_mb", 0) * 2**20
    line = b""
    while p.poll() is None:
        if start is None:
            line += p.stdout.read(4096) or b""
            if b"\n" in line and line.startswith(b"READY"):
                start = int(line.split()[1])
                own_busy = [own_ticks(p.pid), busy_ticks(cpus), busy_ticks(sibs)]
                t_wall = time.monotonic()
                if service:
                    gen = subprocess.Popen(["taskset", "-c", str(helper_cpu), HERE + "/loadgen", out + "/schedule.bin", out + "/sent.bin", str(start)], stdout=wfd)
                    os.close(wfd)
        try:
            rss = int(open(statm).read().split()[1]) * PAGE
        except (OSError, IndexError, ValueError):
            break
        samples.append(time.monotonic_ns()); samples.append(rss)
        if start is not None:
            latest = (own_ticks(p.pid), busy_ticks(cpus), time.monotonic(), busy_ticks(sibs))
        if cap and rss > cap:
            reason = "memory cap"
            p.kill()
        if time.monotonic() - t_launch > limit:
            reason = "timeout"
            p.kill()
        time.sleep(0.004)
    p.wait()
    if gen is None:
        os.close(wfd)
    elif gen.poll() is None:
        gen.kill()
    if gen:
        gen.wait()
    err.close()
    samples.tofile(open(out + "/rss.bin", "wb"))
    foreign = sibling = None
    if start is not None and latest[2] > t_wall:
        used = latest[1] - own_busy[1] - (latest[0] - own_busy[0])
        foreign = max(0.0, used / TICK / (latest[2] - t_wall) / len(cpus))
        sibling = (latest[3] - own_busy[2]) / TICK / (latest[2] - t_wall) / len(sibs)
    if p.returncode and not reason:
        reason = f"exit {p.returncode}"
    rec = dict(trial, cmd=cmd, cpus=cpus, exit=p.returncode, failure=reason, foreign=foreign, sibling=sibling, wall=time.time())
    json.dump(rec, open(out + "/trial.json", "w"))
    return rec


def run_pair(trial, out, cpus, helper):
    """Run both heaps at once on disjoint halves of the CPUs. Returns the more disturbed record."""
    jobs = [(dict(p, id=f"{trial['id']}-{k}", pair=trial["id"], suite=trial["suite"], seed=trial["seed"]), cpus[4 * k:4 * k + 4])
            for k, p in enumerate(trial["pair"])]
    with concurrent.futures.ThreadPoolExecutor(2) as pool:
        recs = list(pool.map(lambda j: run_once(j[0], f"{out}/{j[0]['id']}", j[1], helper), jobs))
    return max(recs, key=lambda r: (r["failure"] is not None, r["foreign"] or 0))


def own_ticks(pid):
    try:
        f = open(f"/proc/{pid}/stat").read().rpartition(")")[2].split()
        return int(f[11]) + int(f[12])
    except (OSError, IndexError):
        return 0


# ---- Suites -------------------------------------------------------------------------------
# Each yields trials without a seed. `group` is what the dashboard compares within.

ALL = ["stock", "stock-pre", "sticky", "cimmix"]
NEW = ["stock", "sticky", "cimmix"]
FLOATS = [0, 32, 64, 128, 256, 512]  # MiB, 0 = the default policy


def suite_capacity():
    for arm, f in itertools.product(ALL, FLOATS):
        if f and arm == "stock-pre":
            continue  # a fixed float bypasses the code the two stock arms differ in
        yield dict(arm=arm, float_mb=f, opts=dict(workload="churn", live=128, survive=0.1, ops=60000))


def suite_arrays():
    # The arms differ in speed by a factor of 1000. Each gets enough work for a few seconds.
    work = dict(sticky=30000, cimmix=30000) | dict.fromkeys(COUNTED, 800) | dict.fromkeys(FIXED, 6000)
    for arm, t in itertools.product((*ALL, *COUNTED, *FIXED), [1, 4, 8]):
        yield dict(arm=arm, threads=t, opts=dict(workload="arrays", live=1, ops=work.get(arm, 1500000 if t == 1 else 500000)))


def suite_service():
    for arm, d in itertools.product(ALL, [0, 300, 1200, 4000]):
        yield dict(arm=arm, rate=300, opts=dict(mode="service", live=128, demand=f"0:{d}", seconds=3))


def suite_load():
    for arm, r in itertools.product(NEW, [200, 400, 800, 1200, 1600, 2400]):
        yield dict(arm=arm, rate=r, opts=dict(mode="service", live=128, demand="0:600", seconds=3))


def suite_envelope():
    for arm, f, g in itertools.product(NEW, [64, 128, 256, 512], [1, 2, 4]):
        yield dict(arm=arm, float_mb=f, gcthreads=g, rate=200, opts=dict(mode="service", live=128, demand="0:1500", seconds=3))


def suite_trigger():
    for frac in [None, 0.1, 0.25, 0.5, 0.75, 0.9]:
        for live in [64, 256]:
            t = dict(arm="cimmix", float_mb=256, rate=200, trigger=frac,
                     opts=dict(mode="service", live=live, demand="0:1500", seconds=3))
            if frac is not None:
                t["env"] = {"JULIA_GC_TRIGGER_FRACTION": str(frac)}
            yield t


def suite_burst():
    for arm in ALL:
        yield dict(arm=arm, rate=200, opts=dict(mode="service", live=64, demand="0:100,2:4000,4:0,7:100", seconds=9))


def suite_tracing():
    for arm, live, g in itertools.product(NEW, [32, 128, 384], [1, 2, 4]):
        yield dict(arm=arm, float_mb=256, gcthreads=g, opts=dict(workload="churn", live=live, survive=0, ops=40000))
    for arm, g in itertools.product(NEW, [1, 4]):
        yield dict(arm=arm, float_mb=256, gcthreads=g, opts=dict(workload="churn", live=128, shape="narrow", survive=0, ops=40000))
    for arm in NEW:  # nothing live: what stopping and restarting the threads costs by itself
        yield dict(arm=arm, float_mb=64, opts=dict(workload="churn", live=0, survive=0, ops=40000))


def suite_generational():
    for arm, s, m in itertools.product(NEW, [0.02, 0.2, 0.8], [0, 200]):
        yield dict(arm=arm, float_mb=128, opts=dict(workload="churn", live=256, survive=s, mutations=m, ops=30000))


def suite_compile():
    for arm in ALL:
        yield dict(arm=arm, threads=1, opts=dict(workload="compile", ops=400, warm=0.1))


def suite_fragment():
    for arm, d in itertools.product((*NEW, *FIXED), ["clustered", "interleaved"]):
        yield dict(arm=arm, opts=dict(workload="fragment", live=128, deaths=d, ops=9000))


def suite_overhead():
    for arm, tr in itertools.product(NEW, [0, 1]):
        yield dict(arm=arm, opts=dict(workload="churn", live=128, survive=0.1, ops=60000, trace=tr))


def suite_twoheaps():
    """Two processes sharing 512 MiB of float, 4 CPUs each: a small busy heap and a large quiet one."""
    for arm, small in itertools.product(NEW, [64, 128, 256, 384, 448]):
        part = dict(arm=arm, rate=100, threads=2, gcthreads=2)
        yield dict(pair=[dict(part, float_mb=small, heap="small busy", opts=dict(mode="service", live=48, demand="0:2500", seconds=3)),
                         dict(part, float_mb=512 - small, heap="large quiet", opts=dict(mode="service", live=384, demand="0:250", seconds=3))], arm=arm)


SUITES = {k[6:]: v for k, v in globals().items() if k.startswith("suite_")}


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--suite", action="append", choices=SUITES)
    ap.add_argument("--reps", type=int, default=3)
    ap.add_argument("--first-seed", type=int, default=1)
    ap.add_argument("--arm", action="append", choices=ARMS)
    ap.add_argument("--cpus", help="exactly 9 CPUs to use, instead of the quietest 9 of --pool")
    ap.add_argument("--pool", default="32-63")
    ap.add_argument("--out", default=HERE + "/raw")
    ap.add_argument("--retries", type=int, default=0, help="extra attempts for a trial with too much interference")
    ap.add_argument("--resume", action="store_true", help="skip trials that already have a record")
    ap.add_argument("--list", action="store_true")
    a = ap.parse_args()
    names = a.suite or list(SUITES)
    plan = {n: [t for t in SUITES[n]() if not a.arm or t["arm"] in a.arm] for n in names}
    if a.list:
        for n, trials in plan.items():
            print(f"{n}: {len(trials)} trials x {a.reps}")
        return
    pool = cpu_list(a.cpus or a.pool)
    for seed in range(a.first_seed, a.first_seed + a.reps):
        for name in names:
            order = list(enumerate(plan[name]))
            random.Random(f"{name}{seed}").shuffle(order)
            for i, t in order:
                t = dict(t, suite=name, seed=seed, id=f"{name}-{i:02d}-s{seed}")
                done = f"{a.out}/{t['id']}{'-1' if 'pair' in t else ''}/trial.json"
                if a.resume and os.path.exists(done):
                    continue
                for attempt in range(a.retries + 1):
                    helper, *cpus = quietest(pool, 9)
                    r = run_pair(t, a.out, cpus, helper) if "pair" in t else run_once(t, f"{a.out}/{t['id']}", cpus, helper)
                    if r["foreign"] is None or r["foreign"] <= MAX_FOREIGN:
                        break
                print(f"{t['id']} {t['arm']} foreign={r['foreign'] and round(r['foreign'], 3)} sibling={r['sibling'] and round(r['sibling'], 3)} tries={attempt + 1} {r['failure'] or 'ok'}", flush=True)


if __name__ == "__main__":
    main()
