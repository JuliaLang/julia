Do not count GCs triggered by gc_poll as failed allocation attempts

A binding may allocate memory outside MMTk, report its size with `Collection::vm_live_bytes`, and call `memory_manager::gc_poll`. Such allocation never reaches the allocator slow path, which is the only place that sets `allocation_success`. If a mutator allocates almost nothing else, every GC looks like another attempt to satisfy an allocation that keeps failing, `cur_collection_attempts` keeps growing, and the generational plans do nothing but full-heap GCs.

This PR remembers when `gc_poll` finds that no GC is required. If a later `gc_poll` triggers the next GC, the binding was able to allocate in between, so that counts as progress. A poll that passes does not count by itself, as it would hide an allocation that keeps failing in one of MMTk's spaces.

We found this with Julia and StickyImmix, in a program that allocates 1 MiB arrays on 4 threads with almost nothing live. Before, 40 of 41 GCs were full-heap; after, all are nursery GCs, and throughput rises from about 650 to more than 70,000 arrays/s on a busy machine. The Julia build also had two heap-size accounting fixes that are not upstream yet. A workload dominated by small objects did not change measurably.

The change was drafted with Codex and Claude Code. [Cody: say here how far you have reviewed it.]
