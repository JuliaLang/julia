#!/usr/bin/env python3
"""The experiment of MMU_SPEC.md on a Mac. One run at a time, never beside other work.

usage: run_mmu.py [--suite main|control|cost|plant]... [--reps 5] [--out raw-mmu] [--arm NAME]... [--list]

Runs that already have a record are skipped, so a stopped campaign continues where it was. Every attempt is kept:
a rejected one moves to <id>.rejected<n>. The rules for rejection look at the machine, never at the results.
"""
import argparse, array, atexit, json, os, random, shutil, signal, socket, subprocess, sys, time
import mac, mmu
from run import write_schedule

HERE = os.path.dirname(os.path.abspath(__file__))
TREES = os.environ.get("GCPERF_TREES", os.path.expanduser("~/repos/claude/gcperf-"))
ARMS = ("stock", "sticky", "cimmix")
LIVE, GC_THREADS, RATE = 384, 2, 300
SECONDS, WARM = 20, 5
MAX_FOREIGN = 0.5  # cores used by other programs, of 10
MAX_SQUEEZED_MIB = 256
MAX_SLOW = 0.05    # share of the program's CPU time on slow cores, where all its threads fit on the fast ones
MAX_LATE_MS = 1    # a request sent later than this after its time
RETRIES = 2


def command(t, out, events):
    gc = f"{GC_THREADS},{GC_THREADS}" if t["arm"] == "cimmix" else str(GC_THREADS)
    o = dict(live=t.get("live", LIVE), seconds=t.get("seconds", SECONDS), warm=t.get("warm", WARM), events=events, **t.get("opts", {}))
    return [f"{TREES}{t['arm']}/usr/bin/julia", "--startup-file=no", "--history-file=no", f"--threads={t['workers']},1", f"--gcthreads={gc}",
            f"--heap-target-increment={t['room_mb']}M", HERE + "/mmu.jl", out, *(f"{k}={v}" for k, v in o.items())]


CHILDREN = []


@atexit.register
def stop_children():
    for p in CHILDREN:
        if p.poll() is None:
            p.kill()


def channel(events):
    """(read, write) ends that hold every request of a run. A pipe holds 64 KiB here: a program starved
    for long enough would fill it and block the sender, which hides the worst delays."""
    a, b = socket.socketpair(socket.AF_UNIX, socket.SOCK_STREAM)
    need = 2 * 16 * (events + 1)
    for s in (a, b):
        s.setsockopt(socket.SOL_SOCKET, socket.SO_SNDBUF, max(need, 1 << 16)); s.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, max(need, 1 << 16))
    return a.detach(), b.detach()


def run_once(t, out):
    shutil.rmtree(out, ignore_errors=True); os.makedirs(out)
    seconds = t.get("seconds", SECONDS)
    plant = "fault" in t.get("opts", {})
    events = [] if plant else write_schedule(out + "/schedule.bin", t["seed"], seconds, RATE, frames=False)
    rfd, wfd = channel(len(events))
    # MMTk's policy is the measured program of run.py's "fixed" arms: both ports of stock's accounting are on
    env = {**os.environ, "JULIA_LOAD_PATH": "@:@stdlib", "RUST_BACKTRACE": "0", "GCPERF_EVENT_FD": str(rfd),
           "JULIA_GC_COUNT_FREED_ARRAYS": "1", "JULIA_GC_GROWTH_LIMIT_65852": "1"}
    squeezed0, hot = mac.squeezed(), mac.thermal()
    cmd = command(t, out, len(events))
    p = subprocess.Popen(cmd, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=open(out + "/stderr.txt", "wb"), pass_fds=[rfd], env=env)
    CHILDREN.append(p)
    os.close(rfd); os.set_blocking(p.stdout.fileno(), False)
    gen, line, mem, mark, last, why = None, b"", array.array("Q"), None, None, None
    limit = time.monotonic() + seconds + t.get("warm", WARM) + 30
    while p.poll() is None:
        if mark is None:
            line += p.stdout.read(4096) or b""
            if b"\n" in line:
                start = int(line.split()[1])
                if events:
                    gen = subprocess.Popen([HERE + "/loadgen", out + "/schedule.bin", out + "/sent.bin", str(start)], stdout=wfd)
                os.close(wfd); wfd = None
                mark = (mac.busy(), mac.process(p.pid), time.monotonic())
                # the run begins within 2 s; count interference from there on
                begin = time.monotonic() + max(0, (start - time.clock_gettime_ns(time.CLOCK_MONOTONIC_RAW)) / 1e9)
        s = mac.process(p.pid)
        if s is None:
            break
        mem.append(time.clock_gettime_ns(time.CLOCK_MONOTONIC_RAW)); mem.append(s[1])
        if mark and mark[2] < begin <= time.monotonic():
            mark = (mac.busy(), s, time.monotonic())
        elif mark and time.monotonic() - mark[2] < seconds:
            last = (mac.busy(), s, time.monotonic())
        hot = max(hot or 0, mac.thermal() or 0)
        if time.monotonic() > limit:
            why = "timeout"; p.kill()
        time.sleep(0.02)
    p.wait()
    if wfd is not None:
        os.close(wfd)
    if gen:
        gen.wait()
    mem.tofile(open(out + "/mem.bin", "wb"))
    foreign = cpu = fast = ready = None
    if mark and last and last[2] > mark[2]:
        dt = last[2] - mark[2]; cpu, fast, ready = ((last[1][k] - mark[1][k]) / dt for k in (0, 2, 3))
        foreign = max(0.0, (last[0] - mark[0]) / dt - cpu)
    if p.returncode and not why:
        why = f"exit {p.returncode}"
    squeezed = mac.squeezed() - squeezed0
    late = None
    if events and gen and mark:
        sent = array.array("Q", open(out + "/sent.bin", "rb").read())
        late = max((s - start - e[0] for s, e in zip(sent, events)), default=0) / 1e6
    reject = why or (f"other programs used {foreign:.2f} cores" if foreign is None or foreign > MAX_FOREIGN else
                     f"a request was sent {late:.1f} ms late" if late is not None and late > MAX_LATE_MS else
                     f"{100 * (1 - fast / cpu):.0f}% of CPU time on slow cores" if t["workers"] + GC_THREADS <= mac.FAST_CORES and fast < (1 - MAX_SLOW) * cpu else
                     f"thermal pressure {hot}" if hot else f"{squeezed:.0f} MiB of memory compressed or swapped" if squeezed > MAX_SQUEEZED_MIB else None)
    rec = dict(t, cmd=cmd, failure=why, rejected=reject, foreign=foreign, cpu=cpu, cpu_fast=fast, ready=ready, sender_late_ms=late, thermal=hot, squeezed_mib=squeezed, wall=time.time())
    mmu.pack_samples(out)
    json.dump(rec, open(out + "/trial.json", "w"))
    return rec


def suites():
    main = [dict(arm=a, workers=w, room_mb=int(LIVE * r)) for a in ARMS for w in (2, 4) for r in (.25, 1, 4)]
    control = [dict(arm="stock", workers=w, room_mb=LIVE, opts=dict(kind="compute")) for w in (2, 4)]
    cost = [dict(arm=a, workers=2, room_mb=LIVE // 4, opts=dict(trace=m, sample=m)) for a in ARMS for m in (1, 0)]
    plant = [dict(arm=a, workers=w, room_mb=LIVE, live=8, seconds=3, warm=1, opts=dict(kind="compute", fault=f)) for a in ARMS
             for w, f in ((4, "gcstop"), (4, "park"))]
    # the same forced collection without the planted part, which is what it takes by itself
    plant += [dict(arm=a, workers=4, room_mb=LIVE, live=8, seconds=3, warm=1, opts=dict(kind="compute", fault="gcstop", fault_ms=0)) for a in ARMS]
    return dict(plant=plant, cost=cost, control=control, main=main)


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--suite", action="append", choices=suites()); ap.add_argument("--arm", action="append", choices=ARMS)
    ap.add_argument("--reps", type=int, default=5); ap.add_argument("--out", default=HERE + "/raw-mmu"); ap.add_argument("--list", action="store_true")
    a = ap.parse_args()
    signal.signal(signal.SIGTERM, lambda *_: sys.exit(1))  # so that the program under test is stopped too
    if not a.list and subprocess.run(["pgrep", "-f", "mmu.jl"], capture_output=True).returncode == 0:
        sys.exit("another run is still active: see `pgrep -fl mmu.jl`")
    awake = subprocess.Popen(["caffeinate", "-i", "-m", "-w", str(os.getpid())])
    for seed in range(1, a.reps + 1):
        plan = [(f"{n}-{i:02d}-s{seed}", dict(t, suite=n, seed=seed)) for n in a.suite or list(suites())
                for i, t in enumerate(suites()[n]) if not a.arm or t["arm"] in a.arm]
        random.Random(f"mmu{seed}").shuffle(plan)
        for name, t in plan:
            out = f"{a.out}/{name}"
            if a.list:
                print(name, t); continue
            if os.path.exists(out + "/trial.json"):
                continue
            for k in range(RETRIES + 1):
                r = run_once(dict(t, id=name, attempt=k), out)
                print(f"{name} {t['arm']} workers={t['workers']} room={t['room_mb']} {t.get('opts', '')} foreign={r['foreign'] or 0:.2f} {r['rejected'] or 'ok'}", flush=True)
                if not r["rejected"] or k == RETRIES:
                    break
                shutil.rmtree(f"{out}.rejected{k}", ignore_errors=True); os.rename(out, f"{out}.rejected{k}")
                time.sleep(5)
            time.sleep(1)
    awake.terminate()


if __name__ == "__main__":
    main()
