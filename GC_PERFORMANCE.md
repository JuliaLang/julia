# Evaluating serial and concurrent garbage collectors

A dashboard proposal for Julia

**How much useful work can the application sustain, how responsive does it remain, and what CPU and memory does that cost?** Measure all four at the same operating point. Then use controlled experiments to determine how much of the result comes from implementation quality, pacing decisions, or the collection mechanism.

The dashboard has three linked views. Selecting a point in the application results opens the corresponding pacing trace and collection benchmark. Each point identifies the workload, phase, collector build, policy, CPU and memory limits, offered load, and trial. All numbers below that illustrate experiments are hypothetical.

| View | What varies | Decision |
|---|---|---|
| Application experience | Offered load, total CPU and memory | Which configurations meet the user's latency, throughput and resource requirements? |
| Pacing envelope | Heap goal, trigger position and worker effort within one collector | Can a different policy meet the requirements with the same resources? |
| Collection benchmark | Collection mechanisms and implementations at matched starting states | Which work is necessary, how efficiently is it performed, and who pays for it? |

An envelope is the set of observed feasible operating points. Maxima and minima describe the trials and their duration. They provide empirical evidence about risk, never a hard real-time guarantee.

## 1. Essential measurements

Four outcome records and three diagnostic records suffice for the core comparisons. Use the same definitions for serial, parallel stop-the-world (STW), incremental and concurrent collectors. Mark inapplicable phases as such. A missing measurement must remain distinguishable from a measured zero.

### Outcomes

| Record | Display | Direction at fixed workload and resources | What it distinguishes |
|---|---|---|---|
| 1. Useful work over time | Offered, completed, failed and outstanding work by class. Batch work/s and maximum sustainable offered load | Maximize useful throughput. Bound backlog growth | A lightly loaded service can sustain its current arrivals while losing most of its spare capacity |
| 2. Foreground experience | Scheduled arrival, deadline, completion or failure for every event. Mean, latency distribution, deadline loss, longest run of misses and observed maximum | Minimize ordinary latency. Bound frequency, severity and clustering of failures | Identical throughput can coexist with sluggish interaction or occasional freezes |
| 3. CPU consumption | Total user and kernel CPU-seconds for the workload per completed unit, including runtime and GC threads | Minimize at matched service. Trade spare CPU for latency | Two equally fast collectors can consume very different amounts of shared compute |
| 4. Memory consumption | Time-weighted mean and peak memory charged to the workload, time over budget, allocation failures and OOMs | Trade average footprint for service. Bound peak and failures | A low average can conceal a fatal burst. A low peak can conceal retention through long idle periods |

Use a fixed process group or isolated cgroup and state what its memory accounting includes. Keep the load generator outside it. Use an OS high-water mark where available and record the sampling interval for time series. A managed heap target and an external memory cap are different quantities.

### Diagnostics

| Record | Minimum contents | Decision |
|---|---|---|
| 5. Global and local interruption | Pause requested, safepoint armed, individual arrivals, all safe, release, actual resumption. Per-thread GC waits and active assists with cause and duration | Separate scheduler delay, slow rendezvous, synchronized work, wakeup delay and disruption confined to individual threads |
| 6. Collection work and cost | Cycle kind, phase start/end, CPU by execution role, principal work counts and matched foreground probes | Separate more work from slower work, and measure costs shifted to application code |
| 7. Pacing and capacity | Timestamped live estimate, occupancy, allocation, reusable capacity, policy inputs, target, trigger, actual start, reason, interventions and completion | Separate a poor forecast or policy from inadequate collection capacity |

Use one monotonic time base with cycle, thread and workload-phase identifiers. Preserve overlapping spans. Worker CPU can exceed elapsed time, and assist CPU is already included in process CPU. Never sum overlapping intervals to estimate lost application time. Enable expensive tracing in paired diagnostic runs, compare with uninstrumented results and retain event detail around slow episodes.

## 2. Application experience

Give throughput and latency equal space. Use the same selected point and budget lines across both panels.

| Panel | Horizontal axis | Vertical axis | Overlays |
|---|---|---|---|
| Capacity | Actual mean charged memory | Saturated batch throughput or sustainable service load | CPU/work, peak-cap failures, default and tuned configurations |
| Responsiveness | Scheduled arrival to completion, on a log scale | Fraction of events still waiting at that delay | Foreground class, deadline, mean, sample count, failed and pending counts |
| Worst episodes | Wall time, zoomable through a selected incident | Foreground completions, due events and backlog | Global stops, individual waits, assists, CPU by role, allocation and memory |

**Batch test.** Complete fixed useful work and measure elapsed time and total CPU. Also run a sustained version with comparable start and end states. If the application can exit after a short job, report that result separately. Long-running service estimates must include recurring full collections, sweeping and any growth in deferred work.

**Interactive test.** Issue events on an external clock even while the application is stalled. Measure from intended arrival, including queueing. Run allocating, pointer-mutating and nonallocating foreground work with a competing background allocator. Preserve per-class results so background progress cannot hide foreground starvation.

For each deadline, divide the number of due events without an on-time successful completion by all due events. Include drops and timeouts. Follow the entire arrival cohort through its deadlines. Show mean and maximum successful response time alongside unsuccessful outcomes. Mark pending times as lower bounds. Plot the fraction of the original cohort still without success at each delay with sufficient follow-up. Identify failed events separately from events that might still finish.

For periodic work, show the longest consecutive run of missed deadlines in frames and elapsed time. For irregular requests, show the longest continuous interval with overdue work outstanding and its backlog. Exclude idle gaps with no demand. Report the first foreground response after idle separately.

These displays distinguish three common regressions. An increase from 2 to 8 ms on ordinary requests can leave the 16 ms miss rate unchanged. Misses of 17 and 150 ms have very different consequences. Ten successive missed frames feel different from ten isolated misses.

**Sustainable load** is the highest tested arrival rate meeting the chosen foreground objectives and memory limits with no sustained growth in backlog or deferred GC work. Show tested points on both sides of the boundary, including failures. Report on-time completions per second alongside offered load.

## 3. Pacing envelope

### Where the float goes

For one allocation domain, use consistent capacity units. Let L be estimated live occupancy after a comparable collection, M the heap goal, T the policy trigger threshold, and S actual occupancy when collection work begins.

    L ├──── allocation before trigger ────┤ T ├── start delay ──┤ S ├── remaining runway ──┤ M
      └────────────────────────────── total float F = M − L ───────────────────────────────┘

The nominal split is F = (T − L) + (M − T). At actual start the remaining runway is M − S. Show signed values, including overshoot. A serial collector can generally spend nearly all its float before stopping allocation. Concurrent marking often needs room for allocation while it runs. Incremental reuse can reduce that requirement. Keep evacuation reserves and space unavailable to the requested size class visible when they constrain allocation.

For a cycle starting at time s, plot cumulative application allocations A and capacity returned for reuse Q, both relative to s. Under a fixed goal and stable accounting, peak net consumption is max over the cycle of A(t) − Q(t). Subtract this from M − S to obtain observed slack. With resizing, copying reserves or several allocation domains, use minimum measured usable headroom over time and annotate goal changes. Object death, availability to the allocator and return to the OS are separate events.

**Always show useful progress and actual CPU effort beside slack.** Consider a 200 ms mark with no early reuse. At 1 GB/s the application consumes 200 MB. If assists reduce allocation to 250 MB/s it consumes only 50 MB. A matching reduction in completed work exposes the price of the apparent 150 MB saving. Compare with a matched quiet phase or controlled offered demand. The trace alone cannot tell us how quickly the application would have allocated without GC.

### Experiments and plots

| Experiment | Variables and controls | What to read |
|---|---|---|
| Float versus CPU | Sweep float horizontally and GC worker effort vertically at fixed total CPU. Color by useful throughput. Overlay latency contours and mark infeasible cells | Minimum float and CPU that support the desired service. For a serial collector show its applicable curve without inventing worker settings |
| Trigger placement | At fixed goal and worker policy sweep start position. Plot realized start, slack, assists, waits and deadline losses | Whether earlier starts avoid stalls, or simply increase collection frequency and interference |
| Policy response | Align goal, trigger, actual start, allocation, reuse and progress with a burst, live-set step, idle period and restart | Forecast lag, repeated collection, overshoot, release of memory and cost of the next interaction |
| Resource frontier | Plot default and independently tuned points at fixed total resources. Then hold service fixed and compare CPU and memory needed | Whether tuning changes the decision and where the architectural crossover occurs |

Display measured effort separately from requested worker count. Include idle-priority work, active assists, blocked time and emergency pauses. A collector may keep its goal by throttling mutators, use spare cores, or relax the goal. Record which happened and compare the resulting latency and memory exposure. For an STW collector vary the collection threshold and, where supported, young/full policy and parallel workers.

For a simple full trace costing C CPU-seconds at effective parallelism p, allocation demand g requires roughly gC/p bytes during marking if progress is unchanged and no storage becomes available early. Use this as a capacity check. Test the assumptions by varying CPU slack, graph width and reclamation timing. Real measured boundaries decide feasibility.

### Testing the MemBalancer argument

[MemBalancer, §§2–7](https://arxiv.org/pdf/2204.10455) models GC time relative to mutator time as Lg/(sF), with allocation rate g and collection speed s. The predicted marginal saving per extra byte is Lg/(sF²). Equalizing that saving across unconstrained heaps gives F = √(Lg/(sc)) at a common memory price c. This is a hypothesis for measured comparisons. Concurrent interference and latency constraints can change the optimum.

* **Single heap.** Vary live size, allocation demand and tracing cost independently. Compare proportional growth, the square-root rule and the default over a range of settings. Plot average managed occupancy against major GC CPU for fixed work, then repeat with actual footprint, throughput and latency. Compare at equal memory and at equal cost.
* **Several heaps.** Run independent Julia processes under a shared resource budget. Pair a small high-churn heap with a large quiet heap and include a mixed case. Plot each heap's live estimate, occupancy, limit and collections on aligned timelines. Transfer a fixed amount of float in each direction while preserving the sum of goals. Check realized aggregate memory too. A transfer that improves the objective at matched footprint while preserving each foreground constraint reveals a better allocation. Repeat with foreground and background priorities reversed.
* **Across time.** Alternate high and low demand in one heap. Compare fixed and adaptive policies at matched average footprint with the same peak cap. Include short idle gaps and long idle periods. Check collection frequency, retained memory, restart latency and end-to-end work. This tests whether adapting over time explains a gain independently of sharing between heaps.

Keep the policy's estimates alongside measured inputs. Julia's [stock heuristic](src/gc-stock.c#L3528) uses smoothed freed bytes and pause time excluding sweep for its GC rate. The paper models live bytes per collection time. Varying survival at fixed live size exposes whether a change in reclamation yield is being interpreted as a change in tracing speed. Record both numerators and distinguish elapsed time from CPU time.

## 4. Collection benchmark

Use a repeatable graph and replay the same logical allocation and mutation sequence. Match reachable objects, roots, survival, application work and available CPUs. Record actual layout and collection scope. Where possible override the trigger while preserving normal collection machinery. Check that a forced collection has the same mode and synchronization behavior as a natural one.

**Plot phase CPU against work count and phase elapsed time against available cores.** Compare like phases within a mechanism. Choose the dominant units for the test, such as roots, examined references, swept pages, remembered entries or copied bytes. A higher count at equal cost per item implies more work. A higher cost at equal count suggests a processing or locality issue. A flat elapsed time with rising CPU suggests limited parallelism or interference. Cross-architecture comparisons use the same application work as the denominator.

**Plot suspension distributions alongside the slowest foreground events.** A synchronization-only run establishes a floor. Measure request to arming, arming to last safe thread, all-safe to release and release to actual execution of previously runnable threads. Use per-thread suspension intervals since early arrivals wait longer. Separate a blocked allocator from one actively doing GC work. Julia's [existing counters](src/gc-interface.h#L57) provide a starting point. The [MMTk integration](src/gc-mmtk/gc-mmtk.c#L422) explicitly identifies scheduling delay outside its current rendezvous measurement.

**Measure the mutator between pauses.** Compare short, matched allocation, pointer-update and compute probes outside and during collection, with spare and saturated CPUs. A quiet run still pays persistent barriers. Isolating their cost requires a valid paired build or mechanism switch. Treat unexplained slowdowns as observed interference until a controlled comparison identifies the cause.

### Architectural decisions

| Tradeoff | Controlled comparison | Decision criterion |
|---|---|---|
| Serial or parallel STW versus concurrent marking | Match total CPUs, graph and cap. Sweep demand and worker effort with both spare and busy cores | How much throughput, CPU and float buy a reduction in foreground latency and missed deadlines? Does sustained slowdown erase the benefit? |
| Concurrent sweep versus synchronized sweep | Hold marking fixed. Increase allocation immediately after marking, including reuse of the same and different object sizes | Does earlier resumption provide usable storage in time, or do allocating threads inherit sweep work and waits? |
| Generational versus whole-heap tracing | Sweep survival, old-to-young mutation and float. Compare minor and major costs over full cycles and persistent mutation cost | Where do avoided traces and shorter interruptions outweigh barriers, remembered sets, promotion and occasional major pauses? |
| Moving versus nonmoving storage | Alternate sizes and lifetimes at matched logical live bytes, then request large allocations | Do improved reuse and locality justify copying CPU, relocation pauses or barriers, and reserved space? |
| Assists versus blocking versus cap relaxation | Ramp demand past capacity and back. Compare the same foreground classes and peak budget | Which policy preserves responsiveness, bounds memory risk and clears backlog fastest? |

Three implementation references motivate particularly useful tests.

* [Go's pacer design](https://raw.githubusercontent.com/golang/proposal/master/design/44167-gc-pacer-redesign.md) and [runtime](https://go.dev/src/runtime/mgcpacer.go) separate the heap goal from mark runway and aim for 25% background mark utilization during marking with minimal steady-state assists. Vary root size independently of heap size and distinguish idle workers from CPU displaced under load. Under a tight [soft memory limit](https://go.dev/doc/gc-guide), check for increased memory use as GC CPU is limited to preserve progress.
* [Kotlin/Native's scheduler controls](https://kotlinlang.org/api/core/kotlin-stdlib/kotlin.native.runtime/-g-c/) separate target utilization, trigger fraction, periodic collection and overflow pauses. Its [CMS and parallel-mark configurations](https://kotlinlang.org/docs/native-memory-manager.html) motivate a matched comparison with concurrent sweeping in both modes. Vary the trigger at fixed target, then replay a spike and idle-to-interaction transition to measure the cost of overflow protection and timer-driven GC.
* [Go's generational experiments](https://go.dev/blog/ismmkeynote) motivate measuring the persistent cost of pointer updates as float increases. [Green Tea](https://go.dev/blog/greenteagc) motivates varying object locality while holding graph work fixed. Both experiments can explain a throughput change without a corresponding change in pause duration.

## 5. Running a fair comparison

Start with a small set of paired experiments. Sweep one variable at a time near a baseline, then test interactions where a crossover appears.

| Workload | Controlled contrast | Main observation |
|---|---|---|
| Fixed live-set replacement | Low versus high allocation demand, narrow versus wide graph, small versus large root set | Collection capacity and scaling |
| Stable old graph with transient objects | Low versus high survival and mutation | Barrier cost versus tracing avoided |
| Foreground events plus background churn | Allocating versus nonallocating foreground, idle versus saturated cores | Mean response, tail, starvation and assists |
| Burst, idle, resume | Change demand and live size separately. Vary burst period around the estimator update interval | Adaptation, overload, footprint recovery and next-event cost |
| Mixed sizes and lifetimes | Clustered versus interleaved object deaths | Fragmentation and ability to meet subsequent allocations |

Use the multiheap experiment when evaluating heap sizing. Check conclusions on real Julia tasks, for example repeated interactive compilation and an allocation-heavy service or batch computation. Separate cold compilation from warmed execution. State which workload regions each result covers. Avoid ranking collectors by an implicit weighting of these regions.

Hold total CPUs, external memory cap, input, foreground deadlines and offered schedule fixed for each comparison. Allow collector-specific knobs. Show both defaults and tuned settings with comparable tuning effort. Randomize trial order, repeat matched seeds, validate selected settings on fresh runs and report trial-to-trial uncertainty. For tails report event counts and equal observation durations. Keep failed configurations on the plots.

### Reading the evidence

| Observation | Supported conclusion | Check before attributing cause |
|---|---|---|
| Default misses the objective and a tuned point repeatedly meets it | A policy or configuration opportunity exists | Verify the same total resources, deferred work and held-out demand |
| A synchronization-only test reproduces the long interruption | Runtime coordination contributes to latency | Identify the straggler or wakeup delay and check CPU scheduling |
| Phase cost rises at matched work, or a quiet mutation probe slows | Implementation or persistent mechanism cost is implicated | Repeat with matched layout and a controlled implementation or barrier change |
| Tuned frontiers cross as float, mutation or CPU slack changes | Different designs suit different operating regions | Use a matched mechanism switch to isolate an architectural cause |
| No tested point satisfies the constraints | The tested implementation has no demonstrated feasible setting in this region | Extend the sweep around the boundary and check resource saturation |

A frontier gap between unrelated runtimes includes implementation differences. The strongest architectural evidence comes from changing one mechanism within the same runtime and observing the predicted crossover in application outcomes.
