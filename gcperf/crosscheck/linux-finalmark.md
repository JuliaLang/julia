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
