# ConcurrentImmix's final pause on the Mac

Companion to `linux-finalmark.md`. Apple M4, 4 fast cores, same mmtk-core 5025c5c without the final-mark fix. Setting: 128 MiB live, 1,500 MB/s, 6 s runs. "Busy thread" is a plain thread of the process that never sleeps (`keep=1`, `probe.c`). The collector does not know about it.

## What is left for the pause (measured, one trace event per marking packet, 128 cycles)

Root packets that no worker had taken when the request disabled the bucket. Not overflow, and hardly any SATB work.

| ms of worker time per cycle inside the pause | overflow | SATB | roots |
|---|---|---|---|
| long stops, 4 runs | 0 | 0 to 0.6 | 46 to 66 |
| short stops, 4 runs | 0 | 0 to 1.0 | 0 to 3 |

Overflow does not reach the disabled bucket: while the bucket is open, `add_work` keeps up to 16 packets in the worker's own buffer (read from code). The large block is always about 1.398 million objects and 40 ms, the live data of one background thread (64 MiB of 48-byte objects, calculated). So the pause grows by whole blocks.

## When it is left (measured, `mac-race.py`, 803 cycles with 2 or 4 GC threads)

The request comes about 13 us after marking starts. A stop is over 20 ms in 331 of 589 cycles where a marking worker woke up after the request or not at all, and in 6 of 214 where all woke before it. The busy thread makes late wake-ups common with 2 GC threads: 292 of 352 cycles, against 52 of 192 without it.

## Why the request comes at once (measured, `mac-room.py`, 2 GC threads)

| Headroom | Room left when marking starts | First request | Stops over 20 ms |
|---|---|---|---|
| 64, 128, 256 MiB | 0 MiB | 0.01 ms | common |
| 512 MiB | 74 MiB | 40 ms | none |

With a full heap every allocating thread waits, and the first to poll asks.

## Predictions of `linux-finalmark.md`

- P1, blocked within 10% of packet time / 2: holds without the busy thread (0.96 to 0.99), fails with it (0.84 to 0.88). The marking work is the same (about 217 ms per cycle), but it is shared less evenly.
- P2, sum steady while the split varies: holds.
- P3: holds. Packet time inside long stops accounts for them.
- P4, all requests from a mutator: holds.
- P5: waits for the fix.
- "Long stops are mostly overflow packets": refuted here, see above.

## GC threads and the busy thread (4 runs each, medians)

| GC threads | Busy | stopped | stopped + blocked | marking work per cycle | p99 delay |
|---|---|---|---|---|---|
| 2 | no | 9% | 58% | 212 ms | 118 ms |
| 2 | yes | 18% | 64% | 217 ms | 126 ms |
| 4 | no | 5% | 40% | 220 ms | 80 ms |
| 4 | yes | 13% | 48% | 246 ms | 101 ms |

With 4 GC threads and the busy thread, 13% to 15% of CPU time was on slow cores, over the limit of 5%.

## Predictions for `linux-finalmark-fix.patch`, written before building it here

2 GC threads, no busy thread, 128 MiB live, 1,500 MB/s. Marking takes about 110 ms, and the program allocates about 1.4 MiB per ms.

- M1. 256 MiB of headroom: no room when marking starts, so the request still comes at once because the heap is full. First request, stopped + blocked and p99 change by less than their spread between runs.
- M2. 512 MiB: about 74 MiB of room fills in about 50 ms, before marking ends. The first request moves from 40 ms to about 50 ms, and blocked falls by 10 to 20 ms of about 75, not to the length of the stop.
- M3. 256 MiB, marking started at 25% of the headroom: about 190 MiB of room, enough for the whole of marking. Without the fix the request comes long before marking ends. With it, blocked falls to about the stop itself (under 15 ms).

## Results for the fix (measured, `mac-fix.py`, 3 runs each, builds alternating, median and range)

| Headroom, start of marking | Fix | First request | Held per cycle | p99 delay |
|---|---|---|---|---|
| 256 MiB, default | no | 0.01 ms | 108 ms (103-108) | 114 ms (113-121) |
| 256 MiB, default | yes | 0.01 ms | 104 ms (102-104) | 109 ms (103-109) |
| 512 MiB, default | no | 40 ms | 71 ms (70-74) | 68 ms (67-69) |
| 512 MiB, default | yes | 40 ms | 71 ms (71-72) | 67 ms (65-69) |
| 256 MiB, at 25% | no | 85 ms (47-96) | 25 ms (11-59) | 60 ms (58-92) |
| 256 MiB, at 25% | yes | 101 ms (100-102) | 5.3 ms (5.3-5.6) | 4.3 ms (3.9-4.5) |

- M1: request and held time as predicted. The p99 ranges do not overlap, so "less than the spread" fails narrowly.
- M2: wrong. The heap is already full at 40 ms, so the fix changes nothing.
- M3: holds.
- One of the three unfixed runs at 512 MiB had 6% of its CPU time on slow cores, over the limit of 5%.

So the fix needs marking to start early enough, and starting early needs the fix. At 25% the peak memory was 804 MiB with the fix and 788 without, against 630 at the default start.

## Service suite, 1,200 MB/s, no busy thread (measured, 4 runs each)

| GC threads | stopped | blocked otherwise | cycles marked wholly in the pause | marking work per cycle |
|---|---|---|---|---|
| 2 | 11% | 62% | 0% | 217 ms |
| 4 | 7% | 48% | 1% | 220 ms |

The prediction that 4 threads move the split towards "stopped" fails here. The first worker wakes about 5 us after marking starts and the request comes at about 12 us, so a worker nearly always holds a root packet by then. All marking was left for the pause in 10 of 1,717 cycles, over all settings (`mac-first.py`).

Predicted for Linux, where 74% of cycles are of that kind: the first worker mostly wakes after the request.

## Time outside the live trees (measured, `mac-outside.py`, 64 cycles)

29 ns per object in the trees and 56 ns outside, against 48 and 181 on Linux. Outside the trees: 136 ms per cycle, 2.42 M objects, which includes tree blocks that were split between packets.

## Correction: cut cycles and the time of the request

The rule above, that a cycle is cut when the first worker wakes after the request, was refuted on Linux. Long head starts were cut there too.

Proposed reason: REQUEST is logged too late. `GCTrigger::request` first disables the bucket, then `make_request` takes the workers' lock, and only then is the event logged (read from code). Workers that are just waking hold that lock in turn, and more workers hold it longer.

- Measured with an event just before the bucket is disabled (`mac-disable.patch`, `mac-disable.py`, 324 cycles, none cut): REQUEST is logged 0.2 us later at the median, and up to 18.8 us later.
- Measured on existing traces (`mac-empty.py`, 3,270 cycles): a worker woke before REQUEST and parked without a packet in 12 of 13 cut cycles, and in 0 of 3,257 others. Root packets were waiting then, so the bucket was already closed to it.

Prediction for Linux, with 4 GC threads above all: the same pattern in nearly all cut cycles with a long head start. With `mac-disable.patch`, those cycles have a short or negative head start over the disabling, and a long lag until REQUEST.

Not shown: this link on a cut cycle with the new event, because the Mac had none in those runs.

Confirmed on Linux afterwards, see the end of `linux-finalmark.md`: with 4 GC threads, 42 of 42 cycles were cut when no worker woke before the disabling, and 0 of 20 otherwise.
