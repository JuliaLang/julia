#!/usr/bin/env python3
"""Reduce mmu-results.json (from analyze_mmu.py) to what the page shows: site-mmu/data.js.

Every value is [median, lowest, highest] over the accepted runs of one setting."""
import json, os, platform, statistics, subprocess

HERE = os.path.dirname(os.path.abspath(__file__))
ARMS = ["stock", "sticky", "cimmix"]


def val(rs, f):
    xs = []
    for r in rs:
        try:
            x = f(r)
        except (KeyError, TypeError):
            x = None
        if x is not None:
            xs.append(x)
    return [round(v, 5) for v in (statistics.median(xs), min(xs), max(xs))] if xs else None


def setting(rs):
    if not rs:
        return None
    out = dict(n=len(rs), mmu=[])
    for i, ms in enumerate(x["ms"] for x in rs[0]["mmu"]):
        at = lambda k: val(rs, lambda r: 100 * r["mmu"][i][k])
        # who took it comes from one run, the median one, because its parts must add up
        mid = sorted(rs, key=lambda r: r["mmu"][i]["thread"])[len(rs) // 2]["mmu"][i]
        out["mmu"].append(dict(ms=ms, **{k: at(k) for k in ("thread", "program", "p1", "p50", "low", "thread_fast", "program_fast", "p1_fast")}, took=[round(100 * mid[k], 2) for k in "GBQ"]))
    gc = lambda k: val(rs, lambda r: r["gc"][k])
    kinds = sorted({k for r in rs for k in r["gc"]["kinds"]})
    out.update(ops=val(rs, lambda r: r["ops_s"] / 1000), cpu=val(rs, lambda r: r["cpu"]), cpu_op=val(rs, lambda r: 1e6 * r["cpu"] / r["ops_s"]), mem=val(rs, lambda r: r["mem_mb"]), peak=val(rs, lambda r: r["mem_peak_mb"]),
               lost=[val(rs, lambda r, k=k: 100 * r[k]) for k in "GBQ"], **{k: val(rs, lambda r, k=k: r["lat"][k]) for k in ("p50", "p90", "p99", "p999", "max")},
               pauses=gc("pauses"), cycles=gc("cycles"), pause50=gc("pause_p50"), pausemax=gc("pause_max"), stopped=val(rs, lambda r: 100 * r["gc"]["stopped"]), marking=val(rs, lambda r: 100 * r["gc"]["marking"]),
               hold50=gc("hold_p50"), holdmax=gc("hold_max"), safe50=gc("safe_p50_us"), safemax=gc("safe_max_us"), wake50=gc("wake_p50_us"), wake99=gc("wake_p99_us"),
               kinds={k: [val(rs, lambda r: r["gc"]["kinds"].get(k, {}).get("n", 0)), val(rs, lambda r: r["gc"]["kinds"][k]["p50"])] for k in kinds},
               speed={w: [val(rs, lambda r, k=k: r["speed"][w][k]) for k in ("us_per_op", "cycles_per_op", "instructions_per_op")] for w in ("quiet", "marking")},
               slow=val(rs, lambda r: 100 * r["slow_core"]), slow_cpu=val(rs, lambda r: 100 * (1 - r["cpu_fast"] / r["cpu"])), slow_lost=val(rs, lambda r: 100 * r["S"]), res=val(rs, lambda r: r["resolution_us"]))
    return out


def main():
    rs = json.load(open(HERE + "/mmu-results.json"))
    good = [r for r in rs if not r["rejected"]]
    pick = lambda **w: [r for r in good if all(r.get(k) == v for k, v in w.items())]
    rooms = sorted({r["room_mb"] for r in pick(suite="main")})
    out = dict(arms=ARMS, rooms=rooms, workers=[2, 4], live=384,
               runs={f"{w}-{m}": {a: setting(pick(suite="main", workers=w, room_mb=m, arm=a)) for a in ARMS} for w in (2, 4) for m in rooms},
               control={w: setting(pick(suite="control", workers=w)) for w in (2, 4)})
    cost = {}
    for a in ARMS:
        on, off = ({r["seed"]: r for r in pick(suite="cost", arm=a) if r["opts"]["trace"] == t} for t in (1, 0))
        pairs = [(on[s], off[s]) for s in sorted(on) if s in off]
        change = lambda f: [100 * (f(x) / f(y) - 1) for x, y in pairs]
        if pairs:
            w, l = change(lambda r: r["ops_s"]), change(lambda r: r["lat"]["p99"])
            cost[a] = dict(n=len(pairs), work=[statistics.median(w), min(w), max(w)], p99=[statistics.median(l), min(l), max(l)])
    out["cost"] = cost
    out["rejected"] = [dict(id=r["id"], arm=r["arm"], why=r["rejected"]) for r in rs if r["rejected"]]
    out["accepted"] = len(good)
    out["foreign"] = val(pick(suite="main"), lambda r: r["foreign"])
    out["late"] = val(pick(suite="main"), lambda r: r["sender_late_ms"])
    for name in ("kernel", "plant"):
        p = f"{HERE}/mmu-{name}.json"
        out[name] = json.load(open(p)) if os.path.exists(p) else []
    sysctl = lambda k: subprocess.run(["sysctl", "-n", k], capture_output=True, text=True).stdout.strip()
    out["machine"] = f"{sysctl('machdep.cpu.brand_string')}, {sysctl('hw.perflevel0.physicalcpu')} fast and {sysctl('hw.perflevel1.physicalcpu')} slow cores, {int(sysctl('hw.memsize')) >> 30} GiB, macOS {platform.mac_ver()[0]}"
    with open(HERE + "/site-mmu/data.js", "w") as f:
        f.write("window.D=" + json.dumps(out, separators=(",", ":")) + ";\n")


if __name__ == "__main__":
    main()
