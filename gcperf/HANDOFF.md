# Moving the measurements to another machine

Status: the metric is specified in `MMU_SPEC.md` (draft 2). It is implemented and measured on macOS, see "On macOS" there. On Linux it is not: the trace has the fixes, but the workers' self-sampling in `probe.c` is macOS only.

## Next steps, in order

1. Build the updated `gc-trace.patch` on Linux, where it has not been compiled, and port `probe.c`. `CLOCK_THREAD_CPUTIME_ID`, `gettid` and `sched_getcpu` replace the macOS calls. Fix Go's events (number 5).
2. Pass the known-answer checks, then the planted-fault and tracing-cost checks.
3. Agree the spec, including core counts for the new machine, and freeze it.
4. Run every collector there. Do not mix in numbers from the shared machine.

## What is here

| Path | State |
|---|---|
| `MMU_SPEC.md` | Current plan |
| `gc-trace.patch`, `mmtk-core-trace.patch` | Applied to JuliaLang/julia at 18e63d1b21 and mmtk/mmtk-core at 5025c5c. Also enables MMTk on AArch64 macOS |
| `run.py`, `workload.jl`, `analyze.py`, `build.sh` | First campaign. Linux only, with this machine's core numbers and paths |
| `loadgen.c` | Request sender for both systems |
| `build-mac.sh`, `run_mmu.py`, `mmu.jl`, `probe.c`, `mac.py`, `mmu.py`, `analyze_mmu.py`, `build_mmu_site.py` | The MMU experiment. macOS only so far; `mmu.py` is portable |
| `run_sweeps.py`, `build_sweeps_site.py` | The suites of `run.py` on macOS, with Go and V8 on live data |
| `test_mmu.py`, `check_plant.py`, `check_kernel.py` | Its checks |
| `site-mmu/` | Dashboard of all experiments on an Apple M4 |
| `site/` | Dashboard with measured data from the shared, noisy machine |
| `site-sim/` | Same page with simulated data. This is the preview |
| `scaling/` | Live data from 0.125 to 32 GiB, including Go and V8 |
| `scaling/go-saturation/`, `scaling/go-trace/`, `factors.py` | Exploratory. Results in `exploratory/` must not be quoted |
| `pr/` | Drafts for two mmtk-core fixes. The fixes are on separate local branches and were not in the measured builds |

Raw traces (420 MB) are not committed, so `build_site.py` cannot be rerun from this branch alone.

## Machine

Wanted: dedicated bare-metal Linux, x86-64 or AArch64, admin rights, 16 or more identical physical cores on one socket, 128 GB of memory, 100 GB of disk.

A Mac measures MMU and latency accurately, but it cannot hold the number of cores fixed or run large heaps. See "What a Mac cannot answer" in `MMU_SPEC.md`.
