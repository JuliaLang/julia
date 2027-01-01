Wait for ConcurrentImmix workers to park before requesting FinalMark

ConcurrentImmix requested `FinalMark` as soon as the `Concurrent` bucket was empty. Workers remove a packet from the bucket before tracing it, and one packet can trace for a long time from its local queue. A mutator that polled in that window requested the pause, and all mutators then blocked until marking finished, even if the heap was far below its limit.

This PR also requires all workers to be parked. Normally the last parked worker requests the pause. If collection was disabled at that point, a later mutator poll does. A full heap still triggers a pause as before.

Barriers can add packets while the last worker is parking, so it checks the bucket again before it sleeps. Packets added after that are finished in `FinalMark`.

In a Julia latency test with marking set to start early, median latency fell from 480-940 ms to 16-54 ms, and completed background work rose from 20-24% to 51-56% (3 runs each, busy machine).

This is not a gain at equal memory. Mutators now run during marking and can use the headroom they were given, so mean resident memory rose from 450-500 MiB to about 790 MiB, and the longest pauses from 3-11 ms to 14-52 ms (over two sets of runs). With less headroom, so that memory was about the same, the results were similar to before. Previously, adding headroom did not help.

The change was drafted with Codex and Claude Code. [Cody: say here how far you have reviewed it.]
