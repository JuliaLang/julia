--------------------------- MODULE IoLoopRegion ---------------------------
(***************************************************************************)
(* A TLA+ model of how pool threads share the libuv event loop inside a    *)
(* threaded region, and of finalizers that take the iolock (`uvfinalize`)  *)
(* while they do so. `IoLoopWake` models the same handoff outside a        *)
(* threaded region.                                                        *)
(*                                                                         *)
(* Inside a threaded region any pool thread runs the loop on its way to    *)
(* sleep, if it can take the iolock. The sleep transition of               *)
(* `jl_task_get_next`:                                                     *)
(*                                                                         *)
(*   s1  publish sleep_check_state = sleeping, re-check the queue          *)
(*   s2  trylock the iolock; if it is held, park                           *)
(*   s3  if still sleeping and no thread waits for the iolock              *)
(*       (jl_uv_n_waiters == 0): uv_run(UV_RUN_ONCE), which returns        *)
(*       whether the loop is still alive (`active`); else skip the loop    *)
(*       and leave it to the waiter; then JL_UV_UNLOCK                     *)
(*   s4  JL_UV_UNLOCK runs pending finalizers, which may take the iolock   *)
(*   s5  if not active: check the loop again under a trylock, released     *)
(*       without running finalizers; if the iolock is busy or the loop has *)
(*       work, start over; else set jl_uv_loop_unwatched                   *)
(*   s6  if active or woken: start over; else park until woken             *)
(*                                                                         *)
(* A thread that leaves work in the loop while jl_uv_loop_unwatched is set *)
(* clears it and wakes io_loop_tid (`jl_iolock_end`). A thread outside the *)
(* thread pools ("X", e.g. a libuv worker running finalizers) wakes        *)
(* io_loop_tid whenever it releases the iolock.                            *)
(*                                                                         *)
(* A finalizer run at s4 makes its thread look like any other holder of or *)
(* waiter for the iolock, so that a second thread parks at s2 or skips the *)
(* loop at s3, but the first thread is past running the loop. The check at *)
(* s5 is what makes it come back. `Check` selects when and how it is made: *)
(*                                                                         *)
(*   "always"  as above (what `jl_task_get_next` does)                     *)
(*   "idle"    s5 only after uv_run, not after skipping the loop           *)
(*   "flag"    no s5: a thread that skips the loop for a waiter sets       *)
(*             `active` from uv_loop_alive at s3, and every thread sets    *)
(*             jl_uv_loop_unwatched = !active at s3, before the unlock     *)
(*                                                                         *)
(* For the bounds in the .cfg files, TLC finds a lost wakeup with "idle"   *)
(* and "flag", which decide before s4 runs, and none with "always".        *)
(*                                                                         *)
(* Actions are atomic; `uv_run` and the unlock that follows it are a       *)
(* single step, and `uv_run` delivers the events of any subset of the      *)
(* armed handles. Blocking in `uv_run`, weak memory, n_threads_running,    *)
(* the sleep threshold, finalizers run anywhere but at s4, work that a     *)
(* finalizer leaves in the loop (`uv_close`), and entering and leaving the *)
(* threaded region are abstracted away. This is a safety                   *)
(* model: it checks that armed handles are never stranded with every pool  *)
(* thread parked, not that the loop gets serviced while a thread keeps     *)
(* running.                                                                *)
(***************************************************************************)
EXTENDS Naturals, FiniteSets

CONSTANTS
    Threads,            \* set of pool thread ids
    IoThread,           \* io_loop_tid
    Cycles,             \* how many times each thread arms a handle
    GCs,                \* how many times a GC leaves finalizers pending
    Foreign,            \* how many times X takes the iolock
    Check               \* the check before parking, see above

X == "X"
NoOwner == "none"

ASSUME /\ IsFiniteSet(Threads)
       /\ IoThread \in Threads
       /\ X \notin Threads /\ NoOwner \notin Threads
       /\ Cycles \in Nat /\ GCs \in Nat /\ Foreign \in Nat
       /\ Check \in {"always", "idle", "flag"}

VARIABLES
    st,         \* st[t] in {"running", "sleeping"} -- the sleep_check_state
    pc,         \* pc[t]: the step thread t is about to take
    owner,      \* holder of jl_uv_mutex (the iolock), or NoOwner
    armed,      \* armed[t]: t's handle waits for uv_run to deliver its event
    ready,      \* ready[t]: t's task is runnable
    cycles,     \* cycles[t]: handles t has yet to arm
    enter,      \* enter[t]: t ran the loop at s3
    active,     \* active[t]: t's view of whether the loop has work
    unwatched,  \* jl_uv_loop_unwatched
    pending,    \* finalizers are pending (jl_gc_have_pending_finalizers)
    gcs,        \* GCs left
    xpc,        \* the step X is about to take
    xn          \* times X has yet to take the iolock

vars == <<st, pc, owner, armed, ready, cycles, enter, active, unwatched,
          pending, gcs, xpc, xn>>

Steps == {"task", "lockwait", "arming", "s1", "s2", "s3", "s4", "finwait",
          "fin", "s5", "s6", "parked"}

TypeOK ==
    /\ st        \in [Threads -> {"running", "sleeping"}]
    /\ pc        \in [Threads -> Steps]
    /\ owner     \in Threads \cup {X, NoOwner}
    /\ armed     \in [Threads -> BOOLEAN]
    /\ ready     \in [Threads -> BOOLEAN]
    /\ cycles    \in [Threads -> 0..Cycles]
    /\ enter     \in [Threads -> BOOLEAN]
    /\ active    \in [Threads -> BOOLEAN]
    /\ unwatched \in BOOLEAN
    /\ pending   \in BOOLEAN
    /\ gcs       \in 0..GCs
    /\ xpc       \in {"idle", "wait", "held"}
    /\ xn        \in 0..Foreign

(* The iolock is held exactly by threads in a critical section. *)
LockOK ==
    /\ \A t \in Threads : owner = t <=> pc[t] \in {"arming", "s3", "fin"}
    /\ owner = X <=> xpc = "held"

Init ==
    /\ st        = [t \in Threads |-> "running"]
    /\ pc        = [t \in Threads |-> "task"]
    /\ owner     = NoOwner
    /\ armed     = [t \in Threads |-> FALSE]
    /\ ready     = [t \in Threads |-> TRUE]
    /\ cycles    = [t \in Threads |-> Cycles]
    /\ enter     = [t \in Threads |-> FALSE]
    /\ active    = [t \in Threads |-> FALSE]
    /\ unwatched = FALSE
    /\ pending   = FALSE
    /\ gcs       = GCs
    /\ xpc       = "idle"
    /\ xn        = Foreign

----------------------------------------------------------------------------
(* Helpers. *)

Goto(t, l) == pc' = [pc EXCEPT ![t] = l]

(* Threads waiting in JL_UV_LOCK (jl_uv_n_waiters > 0). *)
Waiting == {t \in Threads : pc[t] \in {"lockwait", "finwait"}}
NoWaiters == Waiting = {} /\ xpc # "wait"

(* uv_loop_alive *)
Alive == \E t \in Threads : armed[t]

(* jl_wake_io_loop_thread, called by `by`: a no-op on io_loop_tid itself. *)
WakeIo(by) ==
    st' = IF by = IoThread THEN st ELSE [st EXCEPT ![IoThread] = "running"]

(* JL_UV_LOCK at step `from`: take the iolock and continue at `to`, or wait *)
(* for it at `wait`.                                                        *)
Lock(t, from, wait, to) ==
    /\ pc[t] = from
    /\ IF owner = NoOwner
          THEN owner' = t /\ Goto(t, to)
          ELSE Goto(t, wait) /\ UNCHANGED owner

Acquire(t, wait, to) ==
    /\ pc[t] = wait
    /\ owner = NoOwner
    /\ owner' = t
    /\ Goto(t, to)

----------------------------------------------------------------------------
(* Some thread allocates and collects; the finalizers of the garbage cannot *)
(* run right away (the collector holds a lock, or has them disabled).       *)
GC ==
    /\ gcs > 0
    /\ gcs' = gcs - 1
    /\ pending' = TRUE
    /\ UNCHANGED <<st, pc, owner, armed, ready, cycles, enter, active, unwatched,
                   xpc, xn>>

----------------------------------------------------------------------------
(* X, a thread outside the thread pools, takes the iolock and wakes        *)
(* io_loop_tid when it releases it.                                        *)

XLock ==
    /\ xpc = "idle"
    /\ xn > 0
    /\ xn' = xn - 1
    /\ IF owner = NoOwner
          THEN owner' = X /\ xpc' = "held"
          ELSE xpc' = "wait" /\ UNCHANGED owner
    /\ UNCHANGED <<st, pc, armed, ready, cycles, enter, active, unwatched,
                   pending, gcs>>

XAcquire ==
    /\ xpc = "wait"
    /\ owner = NoOwner
    /\ owner' = X
    /\ xpc' = "held"
    /\ UNCHANGED <<st, pc, armed, ready, cycles, enter, active, unwatched,
                   pending, gcs, xn>>

XUnlock ==
    /\ xpc = "held"
    /\ owner' = NoOwner
    /\ xpc' = "idle"
    /\ unwatched' = (unwatched /\ ~Alive)
    /\ WakeIo(X)
    /\ UNCHANGED <<pc, armed, ready, cycles, enter, active, pending, gcs, xn>>

----------------------------------------------------------------------------
(* Pool threads. *)

(* The thread's task calls JL_UV_LOCK to arm a handle. *)
TaskLock(t) ==
    /\ ready[t]
    /\ cycles[t] > 0
    /\ Lock(t, "task", "lockwait", "arming")
    /\ UNCHANGED <<st, armed, ready, cycles, enter, active, unwatched, pending,
                   gcs, xpc, xn>>

TaskAcquire(t) ==
    /\ Acquire(t, "lockwait", "arming")
    /\ UNCHANGED <<st, armed, ready, cycles, enter, active, unwatched, pending,
                   gcs, xpc, xn>>

(* Under the iolock, arm the handle (e.g. `uv_queue_work`, `uv_timer_start`) *)
(* and release the iolock with `jl_iolock_end`, which wakes io_loop_tid if   *)
(* nobody watches the loop. The task then waits for its event.               *)
TaskArm(t) ==
    /\ pc[t] = "arming"
    /\ armed' = [armed EXCEPT ![t] = TRUE]
    /\ ready' = [ready EXCEPT ![t] = FALSE]
    /\ cycles' = [cycles EXCEPT ![t] = @ - 1]
    /\ owner' = NoOwner
    /\ unwatched' = FALSE
    /\ IF unwatched THEN WakeIo(t) ELSE UNCHANGED st
    /\ Goto(t, "task")
    /\ UNCHANGED <<enter, active, pending, gcs, xpc, xn>>

(* s1: the task blocks, on its handle or on something that never wakes it. *)
Sleep(t) ==
    /\ pc[t] = "task"
    /\ st' = [st EXCEPT ![t] = "sleeping"]
    /\ ready' = [ready EXCEPT ![t] = FALSE]
    /\ Goto(t, "s1")
    /\ UNCHANGED <<owner, armed, cycles, enter, active, unwatched, pending, gcs,
                   xpc, xn>>

(* Re-check the queue after publishing `sleeping`. *)
Recheck(t) ==
    /\ pc[t] = "s1"
    /\ IF ready[t]
          THEN st' = [st EXCEPT ![t] = "running"] /\ Goto(t, "task")
          ELSE Goto(t, "s2") /\ UNCHANGED st
    /\ UNCHANGED <<owner, armed, ready, cycles, enter, active, unwatched,
                   pending, gcs, xpc, xn>>

TryLock(t) ==
    /\ pc[t] = "s2"
    /\ IF owner = NoOwner
          THEN owner' = t /\ Goto(t, "s3")
          ELSE Goto(t, "parked") /\ UNCHANGED owner
    /\ UNCHANGED <<st, armed, ready, cycles, enter, active, unwatched, pending,
                   gcs, xpc, xn>>

(* s3: run the loop once, delivering the events of some of the armed       *)
(* handles and waking the threads whose tasks wait for them; or skip it    *)
(* for a waiter. Then release the iolock.                                  *)
RunLoop(t) ==
    /\ pc[t] = "s3"
    /\ st[t] = "sleeping" /\ NoWaiters
    /\ \E S \in SUBSET {w \in Threads : armed[w]} :
          /\ armed' = [w \in Threads |-> armed[w] /\ w \notin S]
          /\ ready' = [w \in Threads |-> ready[w] \/ w \in S]
          /\ st' = [w \in Threads |-> IF w \in S THEN "running" ELSE st[w]]
    /\ enter' = [enter EXCEPT ![t] = TRUE]
    /\ active' = [active EXCEPT ![t] = \E w \in Threads : armed'[w]]
    /\ unwatched' = (Check = "flag" /\ ~active'[t])
    /\ owner' = NoOwner
    /\ Goto(t, "s4")
    /\ UNCHANGED <<cycles, pending, gcs, xpc, xn>>

SkipLoop(t) ==
    /\ pc[t] = "s3"
    /\ ~(st[t] = "sleeping" /\ NoWaiters)
    /\ enter' = [enter EXCEPT ![t] = FALSE]
    /\ active' = [active EXCEPT ![t] = Check = "flag" /\ ~NoWaiters /\ Alive]
    /\ unwatched' = IF Check = "flag" THEN ~active'[t] ELSE unwatched
    /\ owner' = NoOwner
    /\ Goto(t, "s4")
    /\ UNCHANGED <<st, armed, ready, cycles, pending, gcs, xpc, xn>>

(* s4: the unlock runs the pending finalizers, which take the iolock, or   *)
(* there are none, or they can't run on this thread.                       *)
FinLock(t) ==
    /\ pending
    /\ pending' = FALSE
    /\ Lock(t, "s4", "finwait", "fin")
    /\ UNCHANGED <<st, armed, ready, cycles, enter, active, unwatched, gcs,
                   xpc, xn>>

FinAcquire(t) ==
    /\ Acquire(t, "finwait", "fin")
    /\ UNCHANGED <<st, armed, ready, cycles, enter, active, unwatched, pending,
                   gcs, xpc, xn>>

FinUnlock(t) ==
    /\ pc[t] = "fin"
    /\ owner' = NoOwner
    /\ unwatched' = (unwatched /\ ~Alive)
    /\ IF unwatched /\ Alive THEN WakeIo(t) ELSE UNCHANGED st
    /\ Goto(t, "s5")
    /\ UNCHANGED <<armed, ready, cycles, enter, active, pending, gcs, xpc, xn>>

NoFin(t) ==
    /\ pc[t] = "s4"
    /\ Goto(t, "s5")
    /\ UNCHANGED <<st, owner, armed, ready, cycles, enter, active, unwatched,
                   pending, gcs, xpc, xn>>

(* s5: check the loop again under a trylock. *)
Revalidate(t) ==
    /\ pc[t] = "s5"
    /\ IF /\ ~active[t]
          /\ \/ Check = "always"
             \/ Check = "idle" /\ enter[t]
          THEN IF owner = NoOwner
                  THEN /\ active' = [active EXCEPT ![t] = Alive]
                       /\ unwatched' = ~Alive
                  ELSE /\ active' = [active EXCEPT ![t] = TRUE]
                       /\ UNCHANGED unwatched
          ELSE UNCHANGED <<active, unwatched>>
    /\ Goto(t, "s6")
    /\ UNCHANGED <<st, owner, armed, ready, cycles, enter, pending, gcs, xpc, xn>>

Park(t) ==
    /\ pc[t] = "s6"
    /\ IF active[t] \/ st[t] = "running"
          THEN st' = [st EXCEPT ![t] = "running"] /\ Goto(t, "task")
          ELSE Goto(t, "parked") /\ UNCHANGED st
    /\ UNCHANGED <<owner, armed, ready, cycles, enter, active, unwatched,
                   pending, gcs, xpc, xn>>

Resume(t) ==
    /\ pc[t] = "parked"
    /\ st[t] = "running"
    /\ Goto(t, "task")
    /\ UNCHANGED <<st, owner, armed, ready, cycles, enter, active, unwatched,
                   pending, gcs, xpc, xn>>

ThreadNext(t) ==
    \/ TaskLock(t) \/ TaskAcquire(t) \/ TaskArm(t)
    \/ Sleep(t) \/ Recheck(t) \/ TryLock(t)
    \/ RunLoop(t) \/ SkipLoop(t)
    \/ FinLock(t) \/ FinAcquire(t) \/ FinUnlock(t) \/ NoFin(t)
    \/ Revalidate(t) \/ Park(t) \/ Resume(t)

----------------------------------------------------------------------------
Next ==
    \/ GC
    \/ XLock \/ XAcquire \/ XUnlock
    \/ \E t \in Threads : ThreadNext(t)

Spec == Init /\ [][Next]_vars

----------------------------------------------------------------------------
(* Properties. *)

(* A pool thread is blocked once it parked and nobody woke it. *)
Blocked(t) == pc[t] = "parked" /\ st[t] = "sleeping"

(* An armed handle cannot coexist with every pool thread blocked, unless X *)
(* still holds or waits for the iolock and will wake io_loop_tid.          *)
NoLostWakeup ==
    Alive => (xpc # "idle" \/ \E t \in Threads : ~Blocked(t))

=============================================================================
