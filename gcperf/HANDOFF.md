# Moving the measurements to another machine

Status: the metric is specified in `MMU_SPEC.md` (draft 2) and not implemented. Nothing in it has been measured.

## Next steps, in order

1. Make the six instrument fixes listed in `MMU_SPEC.md`.
2. Pass the known-answer checks, then the planted-fault and tracing-cost checks.
3. Agree the spec, including core counts for the new machine, and freeze it.
4. Run every collector there. Do not mix in numbers from the shared machine.

## What is here

| Path | State |
|---|---|
| `MMU_SPEC.md` | Current plan |
| `gc-trace.patch`, `mmtk-core-trace.patch` | Applied to JuliaLang/julia at 18e63d1b21 and mmtk/mmtk-core at 5025c5c. Need the fixes above |
| `run.py`, `workload.jl`, `loadgen.c`, `analyze.py`, `build.sh` | First campaign. Linux only, with this machine's core numbers and paths |
| `site/` | Dashboard with measured data from the shared, noisy machine |
| `site-sim/` | Same page with simulated data. This is the preview |
| `scaling/` | Live data from 0.125 to 32 GiB, including Go and V8 |
| `scaling/go-saturation/`, `scaling/go-trace/`, `factors.py` | Exploratory. Results in `exploratory/` must not be quoted |
| `pr/` | Drafts for two mmtk-core fixes. The fixes are on separate local branches and were not in the measured builds |

Raw traces (420 MB) are not committed, so `build_site.py` cannot be rerun from this branch alone.

## Machine

Wanted: dedicated bare-metal Linux, x86-64 or AArch64, admin rights, 16 or more identical physical cores on one socket, 128 GB of memory, 100 GB of disk.

A Mac with macOS is useful for checking that the code is portable, not for the final numbers:
- Apple Silicon gives no way to pin threads to chosen cores, and it mixes fast and slow cores.
- The plan for "on a core or not" relies on Linux `perf` and `/proc`. Both need replacing.
- The trace patch (`SYS_gettid`), `loadgen.c` (`clock_nanosleep`) and the runners (`numactl`, `taskset`, `/proc`) are Linux only.
