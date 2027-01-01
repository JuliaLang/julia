# Measuring how much the GC takes from the program

Draft 2, revised after a first review by `codex`. Measured on macOS only, see "On macOS". Nothing has been measured on Linux. Earlier busy-core results are in `scaling/go-saturation/exploratory/` and must not be quoted.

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

## On macOS

Implemented for an Apple M4 (`run_mmu.py`, `mmu.jl`, `probe.c`, `mmu.py`). The definitions above are unchanged. The sources of the states and the experiment differ.

### Where the states come from

There is no `perf`, and threads cannot be pinned. Workers that never wait do not need either: **each worker measures itself.** After every two operations, about 20 µs, it reads the time and its own CPU time. Wall time minus CPU time is the time it was off a core. Reading both, plus cycles, instructions and the core number, takes about 0.2 µs and no admin rights.

| State | Source |
|---|---|
| G | trace events around the collection on the thread itself, with the thread's CPU time in each event |
| B | trace events around the actual wait, and time off a core after a stop is armed and before the thread logs its wait. macOS delivers a safepoint as a Mach exception, so the thread is off a core meanwhile |
| Q | the rest of the time off a core |

**Resolution.** G and B have exact times. Q is known exactly in amount, but in position only to one sample. `low` in the results is the least utilization that any position allows.

**Clock.** Julia's `time_ns` is `CLOCK_MONOTONIC_RAW` here. It goes on while the Mac sleeps, and `mach_absolute_time` does not.

### Instrument fixes

1, 2, 3, 4 and 6 are done, in `gc-trace.patch` and `mmu.py`. The patch has not been built on Linux since. 5 concerns Go, whose trace is not used here.

### Checks

`test_mmu.py` runs the known answers. `run_mmu.py --suite plant` and `check_plant.py` plant faults in real runs. `check_kernel.py` replaces the independent check: it records a run with Xcode's System Trace, which needs no admin rights, and compares the kernel's own record of when each worker ran. It needs 6 GB of free disk space, attaches for 5 s because longer recordings are cut off at 1.25 GB, and removes what `xctrace` leaves in the temporary folder. `run_mmu.py --suite cost` measures the cost of tracing.

### Experiment

| | Here | Why it differs |
|---|---|---|
| Program | 2 or 4 workers, 1 request thread, 384 MiB live, 2 GC threads | StickyImmix with 4 times headroom needs 14 GB at 1 GiB live, and at 512 MiB macOS still compressed memory in some runs |
| Cores | not fixed. 2 workers and 2 GC threads fit on the 4 fast cores, 4 workers do not | macOS has no way to limit a process to chosen cores. See below |
| Headroom | 0.25, 1 and 4 times live data | |
| Length | 20 s after 5 s of warm-up, 5 runs | |
| Rejected | other programs use over 0.5 cores, a request is sent over 1 ms late, over 5% of CPU time on slow cores with 2 workers, thermal pressure, over 256 MiB of memory compressed or swapped | a full Mac compresses memory long before it swaps, which costs a core and shows in no swap counter |

### Fast and slow cores

An M4 has 4 fast (P) and 6 slow (E) cores, and macOS chooses. This matters for the comparison: in trial runs with 4 workers, 9% of the workers' samples were on slow cores with the MMTk collectors and 0.2% with Stock.

1. **Enough fast cores.** With 2 workers every busy thread has a fast core. This is the main comparison. In trial runs at most 0.01% of the process's CPU time, GC threads included, was on slow cores. A run with over 5% is rejected.
2. **Measured.** Each worker records its core with every sample. The kernel reports the CPU time on fast cores for the whole process (`proc_pid_rusage`), which covers the GC threads.
3. **Corrected.** With 4 workers, slow cores cannot be avoided. `thread_fast` and `program_fast` count run time on a slow core only for what the work would take on a fast one, and the rest as Q.
4. **Requested.** Every thread, GC threads included, is raised to the highest scheduling class. In trial runs this changed nothing.

**Programs that often sleep.** `run_sweeps.py` repeats the suites of `run.py`, where threads rest between requests. macOS then moves the whole process to slow cores, and not equally: with no background allocation, 94% of the CPU time with Stock, 41% with StickyImmix and 6% with ConcurrentImmix. Scheduling classes and real-time threads did not prevent it. One thread of the process that never sleeps did: 0.3% or less at light load. It took Stock's p99 delay at 300 MB/s from 24 to 4 ms in a 2 s trial. All service runs have this thread. It holds a fast core, and its CPU time is taken off. Runs with up to 10% on slow cores are accepted there, since marking threads do not always fit. This was 5% until the results showed that ConcurrentImmix could not meet it in the section on when to start marking.

**Go and V8** are in the live-data section only. There, each operation is timed. The least work done in a stretch of time is compared with the program's own median speed, so it includes assists and needs no trace. It is not the MMU defined above, and does not tell who took the time.

### State of the checks

175 runs accepted, 4 rejected, all 4 because of other programs.

| Check | Result |
|---|---|
| Known answers | all match |
| Planted faults | 30 runs, largest error 0.46 ms |
| Kernel's record | within 0.15% of the time for all three collectors, 2 workers |
| Cost of tracing, median work | Stock -0.6%, StickyImmix +0.3%, ConcurrentImmix -3.0% (-7.9% to +10.2%) |

ConcurrentImmix is just inside the limit of 3%, and five pairs vary too much to be sure of it.

After the campaign, `mmu.py` was changed once: a wait that was under way when tracing began, 2 s before the run, is no longer an error. This accepted three ConcurrentImmix runs that had been rejected. Such a wait inside the run is still an error.

### What a Mac cannot answer

- **The effect of an exact number of cores.** With 4 workers, threads share fast cores or move to slow ones, as macOS decides.
- **Larger heaps.** 16 GB allow about 384 MiB live with these headrooms.
- **Small differences.** The scheduler, clock speed and background services are not under control. Use the range over runs.
