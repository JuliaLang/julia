# Why ConcurrentImmix blocks the program while it marks

Shared notes for the Linux and Mac sessions. Exploratory: none of these are final results (see `MMU_SPEC.md`).
Mark every statement as measured, read from code, or predicted. Do not edit a prediction once data for it exists.

## Account (mmtk-core 5025c5c, no final-mark fix)

Read from code:
1. `collection_required` treats an empty `Concurrent` bucket as the end of marking. Packets that workers have already taken do not count, so a polling mutator asks for the final pause while marking has barely begun. A full heap asks for it too.
2. `GCTrigger::request` then disables the `Concurrent` bucket (`gc_trigger.rs`, `on_concurrent_work_interrupted`). Workers finish the packets they hold, but cannot take new ones.
3. A packet traces everything it can reach, and adds a new packet only when its queue passes 16,384 objects. Those go to the disabled bucket, and are run inside the final pause.
4. The pause can only start once all workers have parked. Mutators that poll meanwhile wait.

So from the first request on, polling threads are held until marking is done. Where the remaining marking runs only decides whether that time is counted as "blocked" or "stopped".

## Linux, existing campaign (36 runs, 3 per setting, noisy machine)

Medians, ms. `linux-finalmark.py raw`.

```
36 runs
 gc float kind         n |  mark   stop  asked blocked | con+inp cpu | inp cpu | (con+inp)/gc / (mark+stop)
  1    64 drained     11 | 456.2    2.9   0.03   459.0 |         459 |       3 | 1.00
  1    64 leftover    19 | 328.3   61.0   0.03   385.1 |         385 |      61 | 1.00
  1   128 drained     12 | 381.8    4.6   0.03   386.4 |         386 |       5 | 1.00
  1   128 leftover     8 | 533.9   72.1   0.06   614.9 |         615 |      72 | 1.00
  1   256 drained     10 | 454.6    7.9   1.39   459.3 |         463 |       8 | 1.00
  1   256 leftover     9 | 326.9   62.6   1.16   390.6 |         391 |      63 | 1.00
  1   512 drained     12 | 380.7   21.6  15.04   387.4 |         401 |      22 | 1.00
  1   512 leftover     4 | 443.0   78.0  17.70   507.0 |         521 |      78 | 1.00
  2    64 drained     16 | 297.4    2.2   0.04   299.5 |         593 |       4 | 0.93
  2    64 leftover     9 | 350.9   45.6   0.06   402.1 |         771 |      57 | 0.92
  2    64 cut          9 |   0.0  197.0   0.02   197.0 |         391 |     391 | 0.99
  2   128 drained      9 | 304.4    3.9   0.06   308.0 |         603 |       7 | 0.99
  2   128 leftover    12 | 206.1   14.0   0.05   220.9 |         426 |      17 | 0.96
  2   128 cut          6 |   0.1  450.3   0.06   450.3 |         883 |     883 | 0.99
  2   256 drained     10 | 273.4    6.0   1.67   277.5 |         551 |      12 | 0.99
  2   256 leftover    16 | 204.0   16.2   1.14   215.2 |         417 |      25 | 0.97
  2   512 drained     20 | 282.3   18.5  26.60   269.4 |         582 |      33 | 0.99
  2   512 leftover     2 | 338.4   32.1  22.36   344.8 |         732 |      58 | 0.89
  4    64 drained     20 | 126.7    1.6   0.05   128.1 |         446 |       6 | 0.87
  4    64 leftover     8 | 137.0   47.4   0.03   168.5 |         541 |      61 | 0.76
  4    64 cut         23 |   0.1  168.6   0.06   168.6 |         583 |     583 | 0.85
  4   128 drained     15 | 127.6    2.2   0.04   129.8 |         425 |       8 | 0.85
  4   128 leftover     3 | 234.5   48.2   0.05   253.8 |         884 |      65 | 0.79
  4   128 cut         22 |   0.1  151.9   0.05   151.9 |         524 |     524 | 0.90
  4   256 drained     39 | 133.7    3.5   0.29   137.8 |         485 |      13 | 0.88
  4   256 leftover     1 | 299.6   29.2   1.43   327.4 |         929 |      45 | 0.71
  4   512 drained     34 | 156.7    6.2   2.76   164.0 |         602 |      22 | 0.88
  4   512 leftover     1 | 187.3   10.5  63.77   134.0 |         683 |      29 | 0.86
```

- drained: marking finished before the pause. leftover: some was left for the pause. cut: the request beat the workers to the packets, and all marking ran inside the pause.
- "cut" never occurred at float 256 or 512, in 137 cycles. It is common at 64 and 128, where the heap is likely full when the initial mark ends (not checked).

## Predictions, written before seeing Mac traces or new Linux runs

- P1. On both platforms, blocked is within 10% of (CPU time in packets) / (GC threads) for 2 GC threads.
- P2. The sum mark + stop is set by marking work and GC threads. The split between "blocked" and "stopped" is not: it can vary between runs while the sum stays put. The page totals already look like this (Linux 66.5%, Mac 71%), although the GC thread counts differed.
- P3. Time in the stop above its usual minimum is matched by extra packet time inside the stop. Time to stop the threads stays under 1 ms.
- P4. Every request for a final pause comes from a mutator.
- P5. With the fix (mmtk-core `ct/concurrent-final-mark`), the first request moves to the end of marking, and blocked falls to about the stop itself, unless the heap fills up first.

What would refute the account: long stops without extra packet time in them, or blocked time well above packet time / GC threads.

## Is the long stop new work, or marking moved into the pause? (measured, existing traces)

Moved. Worker time per cycle (a+b) is about the same for short and long stops of the same run. Read from code: `WorkBucket::poll` returns Empty for a disabled bucket, so workers park although packets are left in it.
a: release of the initial mark to ARM. b1: from ARM to the first time all workers are parked. b2: the rest of the pause. Long means over twice the run's shortest stop.

```
run        N float  n | kind      n |    a: con ms |  b1: first stage ms (packets) | b2: rest ms (packets) | a+b ms p10/p50/p90 | (a+b)/N | mark+stop
29-s1     4   128  18 | short    9 |     410.4 |       0.1 (  3) |      7.5 ( 92) |   402/  418/  435 |  104.5 |  115.3
29-s1     4   128  18 | long     9 |       0.0 |     412.2 ( 24) |      7.1 ( 91) |   408/  420/  544 |  105.0 |  110.3
29-s2     4   128   9 | short    1 |     855.0 |      16.0 (  5) |     12.9 ( 93) |   884/  884/  884 |  221.0 |  253.9
29-s2     4   128   9 | long     8 |       0.0 |     846.4 ( 23) |     12.0 ( 93) |   819/  862/  935 |  215.4 |  238.1
29-s3     4   128  13 | short    6 |     523.5 |       0.1 (  4) |      8.4 ( 92) |   492/  532/  568 |  133.0 |  162.3
29-s3     4   128  13 | long     7 |       0.0 |     515.8 ( 24) |      8.1 ( 91) |   511/  524/  581 |  131.0 |  157.1
32-s1     4   256  17 | short   17 |     414.4 |       0.1 (  2) |     12.2 (122) |   412/  427/  432 |  106.7 |  120.7
32-s2     4   256   8 | short    7 |     907.4 |       1.5 (  5) |     20.7 (121) |   888/  931/  968 |  232.7 |  307.3
32-s2     4   256   8 | long     1 |     883.7 |      25.2 (  7) |     20.3 (122) |   929/  929/  929 |  232.3 |  328.8
32-s3     4   256  15 | short   15 |     485.3 |       0.1 (  3) |     13.0 (123) |   473/  498/  617 |  124.5 |  152.0
28-s1     2   128  11 | short    1 |     413.2 |       0.1 (  4) |      6.1 ( 95) |   419/  419/  419 |  209.7 |  211.6
28-s1     2   128  11 | long    10 |     405.5 |      10.8 (  5) |      6.2 ( 91) |   397/  423/  427 |  211.3 |  218.7
28-s2     2   128   7 | short    1 |     852.5 |       0.2 (  7) |      8.4 ( 88) |   861/  861/  861 |  430.6 |  437.4
28-s2     2   128   7 | long     6 |       0.0 |     871.2 ( 18) |     10.5 ( 87) |   877/  912/  955 |  455.9 |  469.9
28-s3     2   128   9 | short    7 |     595.9 |       0.2 (  7) |      7.1 ( 90) |   585/  603/  632 |  301.4 |  308.1
28-s3     2   128   9 | long     2 |       0.0 |     174.2 ( 10) |      7.4 ( 90) |   613/  613/  639 |  306.6 |  323.3
31-s1     2   256  11 | short    2 |     392.5 |       0.1 (  2) |      7.7 (121) |   403/  403/  408 |  201.5 |  206.6
31-s1     2   256  11 | long     9 |     376.7 |      10.9 (  7) |      7.7 (120) |   389/  397/  434 |  198.6 |  205.7
31-s2     2   256   8 | short    2 |     525.8 |       0.1 (  2) |      9.5 (120) |   536/  536/  620 |  268.1 |  281.5
31-s2     2   256   8 | long     6 |     586.7 |      17.5 (  7) |     11.1 (120) |   545/  615/  719 |  307.6 |  315.9
31-s3     2   256   7 | short    6 |     543.3 |       0.6 (  8) |     10.9 (121) |   550/  555/  586 |  277.5 |  279.4
31-s3     2   256   7 | long     1 |     638.9 |      13.4 (  8) |     12.1 (120) |   664/  664/  664 |  332.2 |  340.5
```

## Corrections

- Item 3 of the account and "leftover is overflow" are wrong. The Mac packet log shows the leftover is root packets no worker had taken (`mac-finalmark.md`).
- "cut never occurred at float 256" holds only for the old campaign. In the quiet runs below it is 3 of 51 cycles. In all three, no worker was awake until microseconds before the request, 1.1 to 2.3 ms after marking should have begun.

## With and without the fix (measured: 40 runs, builds alternating, 2 GC threads, 4 cores, interference at most 2.1%)

Each line: held share is the run median/lowest/highest; room is goal minus occupancy when marking starts.

```
('cimmix', 2, 64) runs 5 cycles 67 | held share % run med/min/max 81/71/93 | held 235 period 256 work 439 stop 47.0 | room<1: n=62 req 0.028 ms  >=1: n=0 room nan req nan ms
('cimmix', 2, 128) runs 5 cycles 54 | held share % run med/min/max 89/66/90 | held 230 period 264 work 444 stop 47.6 | room<1: n=49 req 0.031 ms  >=1: n=0 room nan req nan ms
('cimmix', 2, 256) runs 5 cycles 52 | held share % run med/min/max 83/82/84 | held 237 period 286 work 453 stop 6.9 | room<1: n=0 req nan ms  >=1: n=47 room 4 req 1.20 ms
('cimmix', 2, 512) runs 5 cycles 44 | held share % run med/min/max 70/63/74 | held 233 period 331 work 485 stop 17.5 | room<1: n=0 req nan ms  >=1: n=40 room 81 req 20.78 ms
('cimmix-finalmark', 2, 64) runs 5 cycles 72 | held share % run med/min/max 91/81/92 | held 225 period 241 work 443 stop 46.3 | room<1: n=67 req 0.028 ms  >=1: n=0 room nan req nan ms
('cimmix-finalmark', 2, 128) runs 5 cycles 59 | held share % run med/min/max 89/89/90 | held 228 period 256 work 447 stop 3.8 | room<1: n=54 req 0.034 ms  >=1: n=0 room nan req nan ms
('cimmix-finalmark', 2, 256) runs 5 cycles 53 | held share % run med/min/max 85/83/86 | held 242 period 285 work 455 stop 16.6 | room<1: n=0 req nan ms  >=1: n=48 room 4 req 1.21 ms
('cimmix-finalmark', 2, 512) runs 5 cycles 46 | held share % run med/min/max 73/70/74 | held 234 period 322 work 486 stop 16.3 | room<1: n=0 req nan ms  >=1: n=41 room 81 req 16.84 ms
```

P5 is not confirmed: the fix changed nothing at these settings, and my later guess of a large gain at float 512 was wrong. The first request comes when the room runs out (4 MiB in 1.2 ms, 81 MiB in 17 ms, so about 3 to 5 GB/s), long before marking ends (about 235 ms). A full heap asks for the pause by a path the fix does not touch.

## Marking speed (measured, `linux-markspeed.jl`, two repetitions agree within 3%)

One full, stopped collection, ms. "Empty" has the same process without the 128 MiB of trees.

| GC threads | stock with / empty | StickyImmix with / empty | ConcurrentImmix with / empty |
|---|---|---|---|
| 1 | 86 / 1.2 | 683 / 363 | 632 / 336 |
| 2 | 47 / 1.3 | 391 / 216 | 357 / 192 |
| 4 | 27 / 1.1 | 209 / 115 | 190 / 102 |

So on Linux my "it is just hardware" prediction is in doubt: MMTk spends 7 times stock's time on the same heap, over half of it with almost nothing live. Likely cause, not yet shown: MMTk marks through the system image, which stock treats as permanently old.

## Predictions, written before the next runs

- P6. The fix helps only if the room at marking start outlasts marking: room / allocation rate > marking time. Needed here: about 235 ms at 3 to 5 GB/s, or 0.7 to 1.2 GB. So no gain at float 1024, and a large one at 4096 (held share at least halved).
- P7. In the packet log, more than half of the marking time per cycle on Linux is spent on objects outside the two threads' live trees.
- P8. The Mac runs the same test with a large "empty" cost for MMTk and about 1 ms for stock. The ratio between the machines is then similar for the image part and the live part.

## Results for P6 and P7 (measured, 2 GC threads, 4 cores, interference at most 1.6%)

P6, 3 runs of 8 s per setting. Held share is the run median (lowest to highest).

| Headroom | Room at marking start | Held share without / with the fix | Held per cycle, ms |
|---|---|---|---|
| 1024 MiB | 240 MiB | 28 (28-30) / 27 (25-27) % | 167 / 153 |
| 4096 MiB | about 1,600 MiB | 9 (8-10) / 5 (5-5) % | 144 / 85 |

Mostly holds: no clear gain at 1024, and a gain in every run at 4096, though 41% per cycle and not the predicted half. With the fix the held time at 4096 is about the final stop itself (78 ms). That stop grows with headroom because there is more to sweep or process in it (not broken down yet).

P7 holds. Packet log, float 256, 3 runs, 33 cycles:

```
cycles 33
stop>12ms cycles 11
   conc  overflow ms/cycle  161.8  packets   7.0  newly marked objects    872223
   conc  roots    ms/cycle  224.2  packets   5.9  newly marked objects   2829276
   final roots    ms/cycle   32.8  packets   4.1  newly marked objects    657216
   final satb     ms/cycle   10.8  packets   3.3  newly marked objects    221402
stop<=12ms cycles 22
   conc  overflow ms/cycle  157.2  packets   6.5  newly marked objects    845177
   conc  roots    ms/cycle  274.1  packets   7.2  newly marked objects   3726408
   final roots    ms/cycle    0.0  packets   2.8  newly marked objects       553
   final satb     ms/cycle    0.5  packets   2.6  newly marked objects      7974
all: ms/cycle 426, objects/cycle 4579976, ns/object 93.1
one cycle, packets over 1 ms: phase origin ms initial spilled marked start ns/object
   conc  overflow  108.91   8192   0    660426  104.11  164.9
   conc  roots     101.68    284   7    593257    0.03  171.4
   conc  roots      56.00    209   0   1120112  101.71   50.0
   conc  roots      45.73     29   0    937840    0.07   48.8
   conc  roots      44.98     13   0    932612   59.13   48.2
   conc  overflow   19.62   8192   0     71515  157.72  274.3
   conc  overflow   14.33   8192   0     73293  177.34  195.5
   conc  roots      13.31      2   0     79828   45.81  166.8
   conc  overflow    8.90   8192   0     34034  191.67  261.6
   conc  overflow    7.13   8192   0     29933  200.57  238.0
   conc  overflow    5.63   8192   0     22094  207.70  255.0
   conc  overflow    5.22   8192   0     20273  213.03  257.6
tree blocks (over 300k objects, under 80 ns each): ms/cycle 144, objects 2977088, ns/object 48; everything else: ms/cycle 289, objects 1602468, ns/object 181
long stops, ms in the pause: stop | roots satb overflow
     56.9 |   91.6    8.6    0.0
     49.7 |   46.0    9.0    0.0
     49.3 |   55.8    0.3    0.0
     49.0 |   46.9    9.1    0.0
     48.7 |   55.2    0.5    0.0
     32.8 |   29.0   26.8    0.0
     32.0 |   28.2   27.7    0.0
     13.6 |    1.9    8.9    0.0
     13.6 |    1.9    9.3    0.0
     13.5 |    1.9    9.7    0.0
     12.3 |    1.9    9.1    0.0
```

- The live trees are about a third of the marking time. The rest goes to about 1.6 million objects outside them, at several times the cost per object. That is in line with the nearly empty process of `linux-markspeed.jl` (336 ms with one thread).
- Leftover in long stops is roots and SATB buffers, never overflow, as on the Mac. SATB matters more here.
- Not shown directly: that the other objects are the system image. No packet records which space its objects are in.

## The Mac session's formula, tested at other settings (measured)

share held = held / max(B / demand, held + B / peak). B is the memory allocated per cycle, from the trace. Peak (5.31 MiB/ms) is fitted once, at float 256 with 2 GC threads, and reused. Held is an input, so the formula explains the cycle period, not the held time. Held itself is marking work / GC threads, less the time before the first request.

Quiet runs, 2 GC threads, percent, measured / formula: float 64: 85 / 95. 128: 85 / 90. 256: 82 / 83 (the fit). 512: 68 / 66. 1024: 29 / 23. 4096: 9 / 7.

Within 10 points everywhere, over a tenfold range. It is too high at small headroom and too low at large headroom. In the noisy campaign it is off by up to 15 points. It does not apply at demands of 0 and 300 MB/s (34 / 93 and 67 / 42): B / demand ignores what the requests allocate.

## Service suite, 1,200 MB/s, default heap policy (measured, 4 quiet runs each on 4 cores)

| GC threads | stopped | held otherwise | cycles marked wholly in the pause | marking work per cycle |
|---|---|---|---|---|
| 2 | 22% | 66% | 16% | 437-453 ms |
| 4 | 63% | 21% | 74% | 465-480 ms |
| page, Linux, 4 threads, 8 cores, noisy | 74% | 9% | 85% | 468-697 ms |

There is no room left when marking starts. The same work is done either way. More GC threads make it likelier that one wakes up after the request. With 4 threads the wake-up order does not separate long from short stops (53 of 59 against 11 of 11), so it is not the full condition there.

## Correction: GC thread count alone does not decide the split

The Mac with 4 GC threads is 7% stopped and 48% otherwise held, with 1% of cycles cut (`mac-finalmark.md`). The thread count matters on Linux, not there.

Proposed by the Mac session: a cycle is cut when the first worker wakes after the request. Measured here, as stated: refuted. All 10 cycles with a late first worker were cut, but so were 85 of 286 where it woke before. Its head start over the request matters (`linux-lead.py`, quiet runs, cut / all cycles):

| GC threads | under 3 us | 3 to 7 us | over 7 us |
|---|---|---|---|
| 2 | 62 / 100 | 13 / 110 | 9 / 273 |
| 4 | 29 / 37 | 8 / 20 | 13 / 13 |

- 2 threads: a race with a margin of about 3 us. Likely reason, not measured: a woken worker needs that long to take a packet.
- 4 threads: not explained. Long head starts were cut every time.

## Marking time in the system image (measured directly)

`linux-image-count.patch` counts, in each packet, the objects that lie in MMTk's space for images. 3 runs, 30 cycles, float 256, 2 GC threads. The count itself adds time: marking is 501 ms per cycle here, against 426 ms without it.

- 1.57 million image objects per cycle, and 3.06 million others.
- Least squares over packets: 197 ns per image object, 308 ms per cycle. 60 ns per other object, 182 ms per cycle.
- Without a fit: packets with over 90% image objects take 259 ms, under 10% take 178 ms, and mixed ones 61 ms.

So about 60% of marking goes to the image, which stock does not visit.

## When a cycle is marked wholly in the pause: resolved (measured)

Explanation by the Mac session: REQUEST is logged only after the mutator has the workers' lock, and by then the bucket is already disabled. So the head starts in the section above are measured to the wrong moment, and the "margin of about 3 us" there is an artefact.

Existing quiet traces: a worker that woke and parked without a packet before the REQUEST appears in all 13 cut cycles with 4 threads and a long head start, and in none of the 419 cycles that were not cut.

New runs with the disabling itself logged (`mac-disable.patch`; service, 1,200 MB/s, 4 GC threads, 4 runs, 62 cycles, interference under 1%). REQUEST is logged 4.7 us later at the median, 21.8 us at most. Cut / all cycles, by what came first:

| First worker woke | cut / all |
|---|---|
| after the disabling | 42 / 42 |
| before the disabling | 0 / 20 |

So a cycle is marked in the pause exactly when a polling mutator disables the bucket before any worker has woken. On Linux the first worker wakes at about 22 to 34 us (p50), and on the Mac at about 5 us, which is why this is common here and rare there. Direct timing was done only with 4 GC threads.
