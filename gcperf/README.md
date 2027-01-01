# Julia GC testbench

Implements the measurements proposed in `../GC_PERFORMANCE.md` for three collectors: stock, and
MMTk's StickyImmix and ConcurrentImmix plans.

    ./build.sh                          # apply the patches and rebuild the runtimes (see below)
    gcc -O2 -o loadgen loadgen.c
    python3 run.py --list               # suites and trial counts
    python3 run.py --reps 3             # everything, about 70 minutes; --resume continues a stopped run
    python3 run.py --suite arrays --arm stock --arm stock-pre
    python3 analyze.py                  # raw/ -> dashboard/data.js and dashboard/index.html

Open `dashboard/index.html`. It needs `data.js` beside it and no server.

| File | Role |
|---|---|
| `run.py` | Defines the suites, pins and launches trials, samples memory, measures interference |
| `loadgen.c` | Sends events on an external clock, whether or not Julia is keeping up |
| `workload.jl` | Batch and service workloads, run inside the Julia under test |
| `analyze.py` | Reduces raw trials to one record each. Missing is `null`; zero is a measured zero |
| `dashboard/template.html` | The dashboard. `findings.html` and `limits.html` hold the text about one campaign |
| `gc-trace.patch` | Event trace and switches for Julia, against 18e63d1b21 |
| `mmtk-core-trace.patch` | Scheduler events for mmtk-core, against 5025c5c |

## Builds

`build.sh` expects worktrees of JuliaLang/julia at 18e63d1b21, already built, in
`~/repos/julia/gcperf-{stock,sticky,cimmix}`, and an mmtk-core checkout with its patch applied in
`gcperf-mmtk-core`. The MMTk trees need this `Make.user`:

    WITH_THIRD_PARTY_GC=mmtk
    MMTK_PLAN=StickyImmix            # or ConcurrentImmix
    MMTK_MOVING=0
    MMTK_BUILD=release
    USE_BINARYBUILDER_MMTK_JULIA=0

| Arm | Difference |
|---|---|
| `stock` | |
| `stock-pre` | Same system image as `stock`; `libjulia-internal` without JuliaLang/julia#65852 |
| `sticky`, `cimmix` | |
| `sticky-counted`, `cimmix-counted` | Same binaries, with `JULIA_GC_COUNT_FREED_ARRAYS=1` |
| `sticky-fixed`, `cimmix-fixed` | Same binaries, with that switch and `JULIA_GC_GROWTH_LIMIT_65852=1` |

## Switches added by the patches

| Switch | Effect |
|---|---|
| `--heap-target-increment` | Existing option. MMTk ignored it; now it fixes the float there too |
| `JULIA_GC_TRIGGER_FRACTION` | ConcurrentImmix: start marking when this share of the float is used |
| `JULIA_GC_COUNT_FREED_ARRAYS=1` | MMTk: subtract dead arrays' buffers from the malloc byte counter |
| `JULIA_GC_GROWTH_LIMIT_65852=1` | MMTk: compute the goal's growth limit as stock does since JuliaLang/julia#65852 |

Tracing is off until `jl_gc_trace_start`, and then writes to a preallocated buffer. All times are
CLOCK_MONOTONIC. `overhead` measures the cost of the trace.

## Definitions

* **Memory** is the resident set of the Julia process, sampled every 4 to 5 ms by the runner, mean weighted by
  time. It includes the system image and code. The load generator and runner are separate processes.
* **Float** is the goal minus the live estimate after the last collection. **Runway** is what is left of it when a
  collection starts, **slack** what is left when it ends. Both are signed.
* **Late** counts every scheduled event without an on-time completion, including unfinished ones.
* **Working**, **searching** and **parked** split the collector's thread-time, `threads x elapsed`. For MMTk, working is
  time inside work packets. For stock it is time inside the mark and sweep loops, so time spent stealing
  inside the mark loop counts as working.
* **Goal pulled below the heap** is the share of cycles that end with a goal below the occupancy they ended at, where
  a limit, and not the heuristic, is what put it there.
* **Interference** is CPU time other processes used on the pinned CPUs, as a share of their capacity.

## Running on a shared machine

Trials use the 8 least busy cores of 32-63 plus one for the runner, at nice 10, with memory on that node. Trials run
one at a time. `--retries 1` repeats trials with over 25% interference. Order is randomized within each seed,
and each seed covers every suite once, so a partial campaign is still balanced.
