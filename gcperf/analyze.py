#!/usr/bin/env python3
"""Reduce raw trials to records and write dashboard/data.js and dashboard/index.html.   usage: analyze.py [raw-dir]

Missing measurements are null. Zero always means a measured zero.
"""
import re, array, bisect, collections, json, math, os, struct, sys

HERE = os.path.dirname(os.path.abspath(__file__))
MB = 2**20
CLASSES = ["alloc", "mutate", "compute", "frame"]
DEADLINES_MS = [2, 5, 16.667, 50, 100]
FRAME_NS = 16_666_667
(ARM, ALL_SAFE, MARK_BEGIN, MARK_END, SWEEP_BEGIN, SWEEP_END, RELEASE, WAIT_BEGIN, WAIT_END,
 POLICY, POLICY_LIMIT, POLICY_ALLOC, POLICY_GC, REQUEST, UNPARK, PARK, ALL_PARKED, DRAINED, COLLECT_BEGIN, COLLECT_END) = range(1, 21)
DELAYS_MS = [round(0.1 * 10 ** (i / 12), 4) for i in range(49)]  # 0.1 ms to 1 s


def quantile(xs, q):
    """Nearest-rank quantile of a sorted list."""
    return xs[min(len(xs) - 1, max(0, math.ceil(q * len(xs)) - 1))] if xs else None


def r(x, n=3):
    return None if x is None else round(x, n)


def load(path, fmt):
    a = array.array(fmt)
    if os.path.exists(path):
        a.frombytes(open(path, "rb").read())
    return a


def union(intervals):
    out = []
    for a, b in sorted(intervals):
        if out and a <= out[-1][1]:
            out[-1][1] = max(out[-1][1], b)
        else:
            out.append([a, b])
    return out


def overlap(merged, a, b):
    """Length of [a, b] covered by a merged interval list."""
    i = max(0, bisect.bisect_right(merged, [a, float("inf")]) - 1)
    got = 0
    while i < len(merged) and merged[i][0] < b:
        got += max(0, min(b, merged[i][1]) - max(a, merged[i][0]))
        i += 1
    return got


def parse_trace(path, t1):
    """Pauses, heap cycles and per-thread waits from the runtime's event trace."""
    raw = open(path, "rb").read()
    ev = sorted(struct.iter_unpack("<QIIQQ", raw), key=lambda e: e[0])
    pauses, cycles, waits, open_waits = [], [], collections.defaultdict(list), {}
    cur, pol, marking = None, {}, False
    work = dict(spans=collections.defaultdict(list), handoffs=[], drained=[])
    resumed, asked = {}, {}
    prev_policy = None  # (live, goal) set by the previous cycle
    for t, kind, tid, a, b in ev:
        if kind == ARM:
            # Stock asks on the thread that then stops the world; MMTk's request is the first one pending.
            req = asked.get(tid) or min(asked.values(), default=None)
            cur = dict(arm=t, kind=a, occ=b, full=None, request=req)
            asked = {}
            pol = {}
        elif kind in (WAIT_BEGIN, COLLECT_BEGIN):
            depth, begin = open_waits.get(tid, (0, t))
            open_waits[tid] = (depth + 1, begin if depth else t)
        elif kind in (WAIT_END, COLLECT_END):
            depth, begin = open_waits.get(tid, (0, t))
            if depth == 1:
                waits[tid].append([begin, t])
            open_waits[tid] = (max(0, depth - 1), begin)
        elif kind == REQUEST:
            asked[tid] = t
        elif kind == UNPARK:
            resumed[tid] = t
        elif kind == PARK:
            if tid in resumed:
                work["spans"][tid].append((resumed.pop(tid), t, a, b))
        elif kind == ALL_PARKED:
            work["handoffs"].append((t, a, b))
        elif kind == DRAINED:
            work["drained"].append(t)
        elif cur is None:
            continue  # tracing started inside a pause
        elif kind == ALL_SAFE:
            cur["safe"] = t
        elif kind == MARK_BEGIN:
            cur.setdefault("mark0", t)
        elif kind == MARK_END:
            cur["mark1"] = t
            cur["scanned"] = a
        elif kind == SWEEP_BEGIN:
            cur["full"] = bool(a) or bool(cur["full"])
            cur.setdefault("sweep0", t)
        elif kind == SWEEP_END:
            cur["sweep1"] = t
        elif kind == POLICY_ALLOC:
            pol["alloc"] = (a, b)
        elif kind == POLICY_GC:
            pol["gc"] = (a, b)
        elif kind == POLICY_LIMIT:
            pol["desired"], pol["limit"] = a, b
        elif kind == POLICY:
            pol["live"], pol["goal"] = a, b
        elif kind == RELEASE:
            cur["release"] = t
            if "safe" not in cur:
                cur = None
                continue
            ends_cycle = not b
            if b:
                cur["name"] = "initial mark"
            elif marking:
                cur["name"] = "final mark"
            elif cur["full"] is None:  # MMTk: kind 1 is a full collection, 2 a nursery one
                cur["name"] = "full" if cur["kind"] == 1 else "young"
            else:
                cur["name"] = "full" if cur["full"] else "young"
            if not marking:
                start = cur
            marking = bool(b)
            pauses.append(cur)
            if ends_cycle:
                c = dict(t=start["arm"], end=t, start_occ=start["occ"], end_occ=cur["occ"], name=cur["name"], **pol)
                if prev_policy:
                    c["live0"], c["goal0"] = prev_policy
                cycles.append(c)
                if "goal" in pol:
                    prev_policy = (pol["live"], pol["goal"])
            cur = None
    for tid, (depth, begin) in open_waits.items():
        if depth:
            waits[tid].append([begin, t1])
    return pauses, cycles, {k: union(v) for k, v in waits.items()}, work


def scheduling_record(windows, work, workers):
    """Where the collector's thread-time went during the given windows.

    capacity = working + searching + parked. `nobody_ms` is elapsed time with every worker parked.
    A span that crosses a window edge contributes in proportion to its overlap.
    """
    if not windows or not work["spans"]:
        return None
    total = sum(b - a for a, b in windows)
    active = working = items = 0
    merged = union(windows)
    spans = [s for v in work["spans"].values() for s in v]
    for a, b, busy, n in spans:
        got = overlap(merged, a, b)
        if got and b > a:
            active += got
            working += min(busy, b - a) * got / (b - a)
            items += n * got / (b - a)
    covered = union([a, b] for a, b, _, _ in spans)
    somebody = sum(overlap(merged, a, b) for a, b in covered)
    hand = [h for h in work["handoffs"] if overlap(merged, h[0] - 1, h[0])]
    ms, n = 1e6, len(windows)
    return dict(windows=n, elapsed_ms=r(total / ms), workers=workers, capacity_ms=r(workers * total / ms),
                working_ms=r(working / ms), searching_ms=r((active - working) / ms),
                parked_ms=r((workers * total - active) / ms), nobody_ms=r((total - somebody) / ms),
                parallelism=r(working / total, 3) if total else None, items_per_window=r(items / n, 1),
                item_us=r(working / items / 1e3, 2) if items else None,
                handoffs_per_window=r(len(hand) / n, 2) if work["handoffs"] else None,
                handoff_ms=r(sum(h[1] for h in hand) / ms) if work["handoffs"] else None)


def latency_record(trial, meta, d, waits, marking):
    sched = list(struct.iter_unpack("<QII", open(d + "/schedule.bin", "rb").read()))
    n, t0 = len(sched), meta["sched_t0"]
    times = load(d + "/events.bin", "Q")
    started, finished = times[:n], times[n:]
    sent = load(d + "/sent.bin", "Q")
    due = [t0 + s[0] for s in sched]
    late_send = sorted(s - x for s, x in zip(sent, due))
    horizon = meta["t1"]
    fg = waits.get(meta["foreground_tid"], [])
    rec = {"due": n, "sender_p99_ms": r((quantile(late_send, .99) or 0) / 1e6),
           "sender_max_ms": r(late_send[-1] / 1e6) if late_send else None, "classes": {}}

    def summarize(idx):
        ok = sorted((finished[i] - due[i]) / 1e6 for i in idx if finished[i])
        pending = [(horizon - due[i]) / 1e6 for i in idx if not finished[i]]
        out = {"due": len(idx), "done": len(ok), "pending": len(pending),
               "pending_longest_ms": r(max(pending)) if pending else 0,
               "mean": r(sum(ok) / len(ok)) if ok else None, "max": r(ok[-1]) if ok else None,
               **{f"p{str(q).replace('.', '')}": r(quantile(ok, q / 100)) for q in (50, 90, 99, 99.9)},
               "miss": [r(1 - bisect.bisect_right(ok, D) / len(idx), 5) for D in DEADLINES_MS],
               "waiting": [r(1 - bisect.bisect_right(ok, D) / len(idx), 5) for D in DELAYS_MS]}
        return out

    rec["all"] = summarize(range(n))
    for k, name in enumerate(CLASSES):
        idx = [i for i in range(n) if sched[i][2] == k]
        if not idx:
            continue
        c = rec["classes"][name] = summarize(idx)
        # Service time with the thread's own GC waits removed: is the mutator slower during marking?
        inside, outside = [], []
        for i in idx:
            if finished[i]:
                a, b = started[i], finished[i]
                run = b - a - overlap(fg, a, b)
                m = overlap(marking, a, b)
                (inside if m > 0.9 * (b - a) else outside if m == 0 else []).append(run / 1e6)
        inside.sort(); outside.sort()
        c["service_quiet_ms"], c["service_quiet_n"] = r(quantile(outside, .5), 4), len(outside)
        c["service_marking_ms"], c["service_marking_n"] = r(quantile(inside, .5), 4), len(inside)
    run = best = 0
    for i in range(n):
        if sched[i][2] == 3:
            run = run + 1 if not finished[i] or finished[i] - due[i] > FRAME_NS else 0
            best = max(best, run)
    rec["frame_miss_run"] = best
    overdue = union([due[i] + FRAME_NS, finished[i] or horizon] for i in range(n)
                    if (finished[i] or horizon) - due[i] > FRAME_NS)
    rec["overdue_longest_ms"] = r(max((b - a for a, b in overdue), default=0) / 1e6)
    worst = max(range(n), key=lambda i: (finished[i] or horizon) - due[i])
    return rec, (due, started, finished, [s[2] for s in sched]), worst


def thin(xs, n):
    """At most n items, evenly spaced, always with the last."""
    return xs if len(xs) <= n else [xs[i * (len(xs) - 1) // (n - 1)] for i in range(n)]


def reduce_trial(d):
    trial = json.load(open(d + "/trial.json"))
    out = {k: trial.get(k) for k in ("id", "suite", "arm", "seed", "threads", "gcthreads", "concurrent", "float_mb",
                                     "hint_mb", "cap_mb", "rate", "trigger", "opts", "failure", "foreign", "sibling", "pair", "heap")}
    out["threads"] = out["threads"] or 3
    out["gcthreads"] = out["gcthreads"] or 4
    if not os.path.exists(d + "/meta.json"):
        out["failure"] = out["failure"] or "no result"
        return out
    meta = json.load(open(d + "/meta.json"))
    t0, t1 = meta["t0"], meta["t1"]
    span = t1 - t0
    ms = lambda t: r((t - t0) / 1e6, 2)
    cpu = meta["user_s"] + meta["sys_s"]
    ops = meta.get("ops") or meta.get("background_ops")
    out.update(collector=meta["collector"], commit=meta["commit"], elapsed_s=r(span / 1e9), cpu_s=r(cpu), sys_s=r(meta["sys_s"]),
               ops=ops, ops_per_s=r(ops / (span / 1e9), 2), cpu_us_per_op=r(cpu / ops * 1e6, 3) if ops else None,
               alloc_mb=r(meta["allocd"] / MB, 1), roles={k: r(v / 1e9) for k, v in meta["roles_ns"].items()})
    rss = load(d + "/rss.bin", "Q")
    pts = [(rss[i], rss[i + 1]) for i in range(0, len(rss), 2) if t0 <= rss[i] <= t1]
    if len(pts) > 1:
        area = sum((b[0] - a[0]) * a[1] for a, b in zip(pts, pts[1:]))
        gaps = sorted(b[0] - a[0] for a, b in zip(pts, pts[1:]))
        out["mem"] = dict(mean_mb=r(area / (pts[-1][0] - pts[0][0]) / MB, 1), peak_mb=r(max(p[1] for p in pts) / MB, 1),
                          sample_ms=r(quantile(gaps, .5) / 1e6, 2))
        out["rss"] = [[ms(t), round(v / MB)] for t, v in thin(pts, 160)]
    waits, marking, pauses = {}, [], []
    if os.path.getsize(d + "/trace.bin") if os.path.exists(d + "/trace.bin") else 0:
        pauses, cycles, waits, work = parse_trace(d + "/trace.bin", t1)
        if trial["arm"].startswith("stock") and trial.get("float_mb"):
            # Stock records its goal before --heap-target-increment replaces it with live + float
            for c in cycles:
                for live, goal in (("live", "goal"), ("live0", "goal0")):
                    if live in c:
                        c[goal] = c[live] + trial["float_mb"] * MB
        for a, b in zip(pauses, pauses[1:]):
            if a["name"] == "initial mark":
                marking.append([a["release"], b["arm"]])
        dur = sorted((p["release"] - p["arm"]) / 1e6 for p in pauses)
        safe = sorted((p["safe"] - p["arm"]) / 1e6 for p in pauses)
        world = union([p["arm"], p["release"]] for p in pauses)
        by = collections.defaultdict(list)
        for p in pauses:
            by[p["name"]].append((p["release"] - p["arm"]) / 1e6)
        phase = lambda a, b: r(sum(p[b] - p[a] for p in pauses if a in p and b in p) / 1e6) if any(a in p for p in pauses) else None
        threads = {"foreground": [meta["foreground_tid"]], "background": meta["background_tids"]}
        wait = {}
        for role, tids in threads.items():
            iv = [w for t in tids for w in waits.get(t, [])]
            wait[role] = dict(total_ms=r(sum(b - a for a, b in iv) / 1e6 / max(1, len(tids))), n=len(iv),
                              max_ms=r(max((b - a for a, b in iv), default=0) / 1e6),
                              # blocked while the world was not stopped or stopping
                              outside_pause_ms=r(sum((b - a) - overlap(world, a, b) for a, b in iv) / 1e6 / max(1, len(tids))))
        limited = [c for c in cycles if "limit" in c]
        # the goal ended below the heap size this cycle started from, though the heuristic asked for more
        pulled = [c for c in limited if c["goal"] < c["end_occ"] and c["live"] + c["desired"] > c["end_occ"] and c["limit"] < c["desired"]]
        have = [c for c in cycles if "goal0" in c]
        ask = sorted((p["arm"] - p["request"]) / 1e6 for p in pauses if p["request"])
        arms = [p["arm"] for p in pauses]
        drain = sorted((arms[i] - t) / 1e6 for t in work["drained"] for i in [bisect.bisect_right(arms, t)] if i < len(arms))
        med = lambda xs: r(quantile(sorted(xs), .5) / MB, 1) if xs else None
        out["gc"] = dict(
            # thread-time collector work took, on worker threads and on a stock mutator that collects
            active_s=r(sum(min(b, t1) - max(a, t0) for v in work["spans"].values() for a, b, _, _ in v if b > t0 and a < t1) / 1e9),
            lost_events=meta["trace_lost"], pauses=len(pauses), cycles=len(cycles), stopped_ms=r(sum(dur)), stopped_share=r(sum(dur) / (span / 1e6), 5),
            pause_ms=dict(p50=r(quantile(dur, .5), 4), p99=r(quantile(dur, .99), 4), max=r(dur[-1], 4)) if dur else None,
            to_safe_ms=dict(p50=r(quantile(safe, .5), 4), p99=r(quantile(safe, .99), 4), max=r(safe[-1], 4)) if safe else None,
            by_kind={k: dict(n=len(v), p50=r(quantile(sorted(v), .5), 4), max=r(max(v), 4), total=r(sum(v))) for k, v in by.items()},
            mark_ms=phase("mark0", "mark1"), sweep_ms=phase("sweep0", "sweep1"),
            concurrent_ms=r(sum(b - a for a, b in marking) / 1e6) if "Concurrent" in meta["collector"].title().replace(" ", "") or marking else None,
            waits=wait,
            request_to_arm_ms=dict(p50=r(quantile(ask, .5), 4), p99=r(quantile(ask, .99), 4), max=r(ask[-1], 4)) if ask else None,
            pause_work=scheduling_record([(p["arm"], p["release"]) for p in pauses], work, out["gcthreads"]),
            concurrent_work=scheduling_record(marking, work, min(trial.get("concurrent") or out["gcthreads"], out["gcthreads"])),
            drain_to_pause_ms=dict(p50=r(quantile(drain, .5), 4), max=r(drain[-1], 4)) if drain else None,
            live_mb=med([c["live"] for c in cycles if "live" in c]), goal_mb=med([c["goal"] for c in cycles if "goal" in c]),
            start_mb=med([c["start_occ"] for c in have]),
            runway_mb=med([c["goal0"] - c["start_occ"] for c in have]), slack_mb=med([c["goal0"] - c["end_occ"] for c in have]),
            overshoot_max_mb=r(max(c["end_occ"] - c["goal0"] for c in have) / MB, 1) if have else None,
            limited_share=r(sum(c["limit"] < c["desired"] for c in limited) / len(limited), 4) if limited else None,
            pulled_down_share=r(len(pulled) / len(limited), 4) if limited else None,
            allowed_mb=med([c["live"] + c["limit"] for c in limited]),
            desired_mb=med([c["live"] + c["desired"] for c in limited]),
            forecast=dict(alloc_mb_s=r(quantile(sorted(c["alloc"][0] / c["alloc"][1] for c in limited), .5) * 1e9 / MB, 1),
                          reclaim_mb_s=r(quantile(sorted(c["gc"][0] / c["gc"][1] for c in limited), .5) * 1e9 / MB, 1)) if limited else None)
        # t, live0, goal0, start, end occupancy, desired goal, live, goal, stopped ms, kind
        m = lambda c, k: round(c[k] / MB, 1) if k in c else None
        out["cycles"] = [[ms(c["t"]), m(c, "live0"), m(c, "goal0"), m(c, "start_occ"), m(c, "end_occ"),
                          round((c["live"] + c["desired"]) / MB, 1) if "desired" in c else None, m(c, "live"), m(c, "goal"),
                          ms(c["end"]), c["name"]] for c in thin(cycles, 120)]
    if meta.get("events"):
        lat, (due, started, finished, cls), w = latency_record(trial, meta, d, waits, union(marking))
        out["lat"] = lat
        owed = json.load(open(d + "/background.json"))
        a, b = due[w] - 60_000_000, min((finished[w] or t1) + 60_000_000, due[w] + 400_000_000)
        cut = lambda iv: [[ms(x), ms(y)] for x, y in iv if y > a and x < b][:200]
        out["worst"] = dict(
            at=ms(due[w]), window=[ms(a), ms(b)],
            events=[[ms(due[i]), ms(started[i]) if started[i] else None, ms(finished[i]) if finished[i] else None, cls[i]]
                    for i in range(len(due)) if a <= due[i] <= b][:300],
            pauses=[[ms(p["arm"]), ms(p["safe"]), ms(p["release"]), p["name"]] for p in pauses if p["release"] > a and p["arm"] < b][:200],
            marking=cut(marking), fg_wait=cut(waits.get(meta["foreground_tid"], [])),
            bg_wait=[cut(waits.get(t, [])) for t in meta["background_tids"]])
        # completed background work against what was owed
        profile = [tuple(map(float, x.split(":"))) for x in trial["opts"]["demand"].split(",")]
        def due_ops(t):
            acc = 0.0
            for i, (s, rate) in enumerate(profile):
                if t > s:
                    acc += rate * ((min(t, profile[i + 1][0]) if i + 1 < len(profile) else t) - s)
            return acc * MB / (1023 * 48)
        grid, steps = [], 90
        for k in range(steps + 1):
            t = meta["sched_t0"] + int(k / steps * meta["seconds"] * 1e9)
            done = 0
            for log in owed:
                j = bisect.bisect_right(log, [t, float("inf")]) - 1
                done += log[j][1] if j >= 0 else 0
            grid.append([ms(t), round(due_ops((t - meta["sched_t0"]) / 1e9)), done])
        out["background"] = grid
        due_total = due_ops(meta["seconds"])
        out["background_done_share"] = r(min(1, ops / due_total), 4) if due_total >= 1 else None
    return out


def main():
    raw = sys.argv[1] if len(sys.argv) > 1 else HERE + "/raw"
    seeds = os.environ.get("GCPERF_SEEDS")  # e.g. "1" or "1,2": only these passes of the campaign
    names = [d for d in sorted(os.listdir(raw)) if os.path.exists(f"{raw}/{d}/trial.json")]
    if seeds:
        names = [d for d in names if re.search(r"-s(\d+)", d).group(1) in seeds.split(",")]
    trials = [reduce_trial(os.path.join(raw, d)) for d in names]
    os.makedirs(HERE + "/dashboard", exist_ok=True)
    body = ",\n".join(json.dumps(t, separators=(",", ":")) for t in trials)
    head = json.dumps(dict(deadlines_ms=DEADLINES_MS, delays_ms=DELAYS_MS, classes=CLASSES), separators=(",", ":"))
    with open(HERE + "/dashboard/data.js", "w") as f:
        f.write(f"window.GCPERF={{head:{head},trials:[\n{body}\n]}};\n")
    page = open(HERE + "/dashboard/template.html").read()
    for name in ("findings", "limits"):  # hand-written text about one campaign
        part = f"{HERE}/dashboard/{name}.html"
        page = page.replace(f"<!--{name.upper()}-->", open(part).read() if os.path.exists(part) else "<h1>Julia GC testbench</h1>" if name == "findings" else "")
    open(HERE + "/dashboard/index.html", "w").write(page)
    bad = [t["id"] for t in trials if t["failure"]]
    print(f"{len(trials)} trials, {len(bad)} failed {bad[:20]}")


if __name__ == "__main__":
    main()
