# Measuring how much the GC takes from the program

Draft 2, revised after a first review by `codex`. Nothing here has been measured. Earlier busy-core results are in `scaling/go-saturation/exploratory/` and must not be quoted.

## Question

A thread always has work to do. In any stretch of time of length w, from 1 ms to 1 s, how much of it does the thread get for the program, and who took the rest?

## Who is measured

**Only threads that never choose to wait.** The background workers never sleep, take locks or do I/O. So every moment they are not running the program was taken from them, and a sleeping thread can never be counted as held.

Threads that do wait, such as the one answering requests, are judged by request latency only. That is an outcome and is not attributed to the GC.

## Definitions

At every moment each worker is in exactly one state.

| State | Meaning |
|---|---|
| R | Running the program, including ordinary allocation and write barriers |
| G | Running GC work on this thread: assist, sweep, or the collection itself |
| B | Kept from running by the GC: stopped, or parked until the GC makes progress |
| Q | Able to run, but without a core |

R + G + B + Q = w for every window, because these workers never wait by choice.

- **Utilization(w, t)** = R / w over [t, t + w). This is the definition of Cheng and Blelloch, applied per thread.
- **Thread MMU(w)** = the lowest utilization over every start t and every worker. **Headline.**
- **Program MMU(w)** = the lowest value of (sum of R over workers) / (N w), all in the same window. One held worker lowers it by 1/N.
- **p1(w)** = the utilization that 1% of start times fall below, over all workers. It tells a rare event from a frequent one.
- **Who took it:** at the worst window of each length, show G, B and Q. They add up to the loss exactly. Separate minimum curves for each cause would not.

Only complete windows count. The exact minimum is found by checking windows that start or end at a state change. Window lengths are fixed now: 1, 2, 5, 10, 20, 50, 100, 200, 500 and 1,000 ms.

**Limits.** Q contains competition from GC threads, from our own threads and from other people's programs. The GC's part is only estimated, by comparison with the control. Slower code during marking, for example from barriers or shared caches, is in R and is not visible here. It shows in work completed.

**Go's own MMU** is per processor slot, not per thread, and counts idle capacity. We compute it too, with its flags stated, as a comparison and not as a replacement.

## Where each state comes from

| | Julia | Go |
|---|---|---|
| On a core or not | `perf record --switch-events` on our own process. Works without admin rights | goroutine states in the execution trace, joined to the same switch records by OS thread |
| B | wait events on the thread itself | assist waits, and stops |
| G | stock only: the thread that runs the collection | assist and sweep ranges, only while the goroutine is running |
| Q | off a core and not in B | runnable, or its OS thread is off a core |

Once the GC releases a thread, the time until it is on a core again is Q.

### Instrument fixes needed first

1. **Julia waits** (`safepoint.c`, `jl_safepoint_wait_gc`): the flag is read before the loop, so a stop that begins in between is missed. Log around the actual wait.
2. **Stock** (`gc-stock.c`, `jl_gc_collect`): the triggering thread is logged as waiting throughout. Split waiting for others (B) from collecting (G).
3. **MMTk** (`gc-mmtk.c:294,348`): waits for a new GC epoch are not logged. Add them. Waits by allocating threads can extend past the end of a pause and must be kept.
4. **ARM** in both: log right after the safepoint is switched on. Diagnostic only, not used in MMU.
5. **Go**: its stop events begin before threads have stopped and end after they resume. Use the goroutine's own state changes.
6. **Analysis** (`analyze.py`): it silently accepts unmatched events. A trace with a lost or unmatched event must be rejected.

## Checks before any collector is measured

**Known answers.** The same analysis code runs on synthetic traces. Results must be exact.

| Case | Thread MMU | Program MMU |
|---|---|---|
| All 4 workers stopped 50 ms | max(0, 1 − 50/w) | same |
| One of 4 parked 50 ms | max(0, 1 − 50/w) | 1 − min(50, w)/(4w) |
| Ten 2 ms stops with 2 ms gaps | 0 at 2 ms, 0.5 at 20 ms, 0.8 at 100 ms | same |
| 1 ms of assist in every 4 ms | 0 at 1 ms, 0.75 at 20 ms and 100 ms | depends on overlap, computed by hand |
| Two workers alternating on one core, 10 ms turns | 0 at 10 ms, 0.5 at 20 ms and 100 ms, all of it Q | 0.5 |
| A stop with a lost end event | rejected | rejected |

**Real programs with planted faults.** Stop all workers for 50 ms. Park one worker for 50 ms. Run two workers on one core. MMU must match the planted length within 1 ms.

**Independent check.** R + G for each thread must match the CPU time the kernel reports for it, within 1%.

**Cost of measuring.** Five pairs of runs with tracing on and off, for each collector. Tracing is acceptable if the median work completed moves by less than 3% and the median p99 latency by less than 10%. If it fails for a collector, its MMU is not reported until the tracing is made cheaper. Go is at risk: an effect seen in untraced runs was absent in the one traced run.

## Experiment

| | Fixed for all |
|---|---|
| Program | 2 background workers, 1 request thread, 1 GiB live. 2 GC threads for Julia. Go has no such setting: it aims for a quarter of its cores, plus idle ones, and its actual use is reported |
| Requests | one recorded schedule, 300 per second, sent over a socket by another process, **also for Julia** |
| Cores | 3 (no spare) or 5 (spare). Nothing else changes between the two |
| Headroom | 0.25, 1 and 4 times live data. Report the heap limit actually used, since live data takes fewer bytes in Go |
| Control | same threads and requests, background workers allocate nothing |
| Length | 20 s after 5 s of warm-up. Equal for all. Set by a pilot so that every collector completes at least 10 collections |
| Runs | 5 per setting, in an order shuffled with a recorded seed. Report median and full range. This describes, it does not prove small differences |

At most 6 cores are in use, one run at a time. 4 collectors × 3 headrooms × 2 core counts × 5 runs = 120 runs, plus 40 controls: about 90 minutes at 32 s each.

**Rejected runs** are kept and listed: lost trace events, or other programs using more than 5% of our cores. Each is retried at most twice. The rule is applied before looking at results.

**Freeze.** After the first real run, a change to a definition, threshold or workload restarts every collector.

**What can be claimed.** Within Julia, the collectors share compiler and program. Between Julia and Go, compiler, object layout and scheduler differ as well, so the comparison is of whole systems.

## Decisions

Settled in this draft, unless you object:
- Assists count as loss. The time is not available to the program, whoever runs it.
- Thread MMU is the headline, with program MMU beside it.
- Go is not pinned to threads. Its normal scheduling is part of what we compare.
- "Wanted at least half the window" is gone. Measuring only workers that never wait makes it unnecessary.

Open:
1. Is it acceptable that the request thread has no MMU, only latency? Including it needs the kernel's wake-up events, which need admin rights on this shared machine.
2. Are up to 6 cores for about 90 minutes acceptable?
