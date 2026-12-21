-------------------------- MODULE DbCommitNotice --------------------------
\* DB's commit notice on a local store (src/lib/db.f NOTICE-OPEN, DRAIN,
\* PARK, AWAIT-COMMIT) and a waiter that loops on it: each turn reads the
\* store as it stands, and an idle one calls AWAIT-COMMIT. The scope's first
\* call opens the notice, an inotify instance with one watch, and answers
\* true at once, so the waiter's next turn reads the store after the watch
\* exists. Any process's commit, the waiter's own included, publishes by
\* renaming its root file into the store's directory (PUBLISH-ROOT), which
\* queues an IN-MOVED-TO event on the watch while it lives; at a full queue
\* the kernel queues its overflow marker in the event's place, once. The
\* queue's capacity is the host's max_queued_events, which inotify_init1
\* reads and which may be 0. The kernel drops the watch once the directory
\* is removed or unmounted and nothing holds it (a database that has read
\* keeps its pages file mapped, which holds it), queueing IN-IGNORED through
\* the same queue, so at a full queue the marker stands in its place.
\* AWAIT-COMMIT drains the queue (DRAIN), which at the marker watches the
\* directory again to learn whether the watch ended, and with nothing
\* drained waits for the descriptor to turn readable (PARK), which it is
\* while the queue holds an event (level, not edge), or spuriously; a halt
\* ends that wait. Every throw but gone's (a failed open, read or wait)
\* ends the waiter as failed. The deadline is left out, so a wake lost here
\* is a wait that never ends.
EXTENDS Naturals

CONSTANTS MaxPublish, MaxQueue

VARIABLES
  pc,        \* the waiter: turn, inturn, taking (AWAIT-COMMIT called),
             \* drained (DRAIN's answer), parked (PARK), failed, stopped
  watch,     \* absent (not yet opened), live, gone
  cap,       \* the queue's capacity, fixed when the notice opens
  queued,    \* events in the watch's queue, the marker and IN-IGNORED apart
  marker,    \* the overflow marker queued and not yet drained
  ignored,   \* IN-IGNORED queued and not yet drained
  got,       \* the last drain read an event
  gone,      \* the waker's gone state, set by a drain that read IN-IGNORED or that,
             \* at the overflow marker, found the watch ended (REWATCH)
  published, \* commits published by any process
  unseen,    \* a commit published after the waiter's last turn began
  halted     \* TASK:HALT came

vars == <<pc, watch, cap, queued, marker, ignored, got, gone, published,
          unseen, halted>>

States == {"turn", "inturn", "taking", "drained", "parked", "failed",
           "stopped"}

TypeOK ==
  /\ pc \in States
  /\ watch \in {"absent", "live", "gone"}
  /\ cap \in 0..MaxQueue
  /\ queued \in 0..MaxQueue
  /\ marker \in BOOLEAN
  /\ ignored \in BOOLEAN
  /\ got \in BOOLEAN
  /\ gone \in BOOLEAN
  /\ published \in 0..MaxPublish
  /\ unseen \in BOOLEAN
  /\ halted \in BOOLEAN

Init ==
  /\ pc = "turn"
  /\ watch = "absent"
  /\ cap = 0
  /\ queued = 0
  /\ marker = FALSE
  /\ ignored = FALSE
  /\ got = FALSE
  /\ gone = FALSE
  /\ published = 0
  /\ unseen = FALSE
  /\ halted = FALSE

\* A commit by any process renames its root file into the directory: an
\* event while the watch lives and the queue has room, else the marker.
Publish ==
  /\ published < MaxPublish
  /\ published' = published + 1
  /\ unseen' = TRUE
  /\ IF watch # "live" THEN UNCHANGED <<queued, marker>>
     ELSE IF queued < cap THEN queued' = queued + 1 /\ UNCHANGED marker
     ELSE marker' = TRUE /\ UNCHANGED queued
  /\ UNCHANGED <<pc, watch, cap, ignored, got, gone, halted>>

\* The kernel drops the watch: the directory removed or unmounted, and
\* nothing holding it. IN-IGNORED goes through the queue as any event does:
\* at a full queue the marker stands in its place, once.
Gone ==
  /\ watch = "live"
  /\ watch' = "gone"
  /\ IF queued < cap THEN ignored' = TRUE /\ UNCHANGED marker
     ELSE marker' = TRUE /\ UNCHANGED ignored
  /\ UNCHANGED <<pc, cap, queued, got, gone, published, unseen, halted>>

Halt ==
  /\ ~halted
  /\ halted' = TRUE
  /\ UNCHANGED <<pc, watch, cap, queued, marker, ignored, got, gone,
                 published, unseen>>

\* The waiter's turn: halted, else it reads the store as it stands.
TurnBegin ==
  /\ pc = "turn"
  /\ IF halted THEN pc' = "stopped" /\ UNCHANGED unseen
     ELSE pc' = "inturn" /\ unseen' = FALSE
  /\ UNCHANGED <<watch, cap, queued, marker, ignored, got, gone, published,
                 halted>>

TurnHalt ==
  /\ pc = "inturn"
  /\ halted
  /\ pc' = "stopped"
  /\ UNCHANGED <<watch, cap, queued, marker, ignored, got, gone, published,
                 unseen, halted>>

\* More to do goes round; idle calls AWAIT-COMMIT.
TurnMore ==
  /\ pc = "inturn"
  /\ ~halted
  /\ pc' = "turn"
  /\ UNCHANGED <<watch, cap, queued, marker, ignored, got, gone, published,
                 unseen, halted>>

TurnIdle ==
  /\ pc = "inturn"
  /\ ~halted
  /\ pc' = "taking"
  /\ UNCHANGED <<watch, cap, queued, marker, ignored, got, gone, published,
                 unseen, halted>>

\* AWAIT-COMMIT's first call: NOTICE-OPEN makes the instance, its queue's
\* capacity the host's at that moment, and the watch; the call answers true
\* and the waiter turns.
Open ==
  /\ pc = "taking"
  /\ watch = "absent"
  /\ watch' = "live"
  /\ cap' \in 0..MaxQueue
  /\ pc' = "turn"
  /\ UNCHANGED <<queued, marker, ignored, got, gone, published, unseen,
                 halted>>

\* DRAIN: reads every queued event, the marker among them; IN-IGNORED makes
\* it gone, and so does the marker once the watch has ended, which DRAIN's
\* new watch of the directory finds.
Drain ==
  /\ pc = "taking"
  /\ watch # "absent"
  /\ got' = (queued > 0 \/ marker \/ ignored)
  /\ gone' = (gone \/ ignored \/ (marker /\ watch = "gone"))
  /\ queued' = 0
  /\ marker' = FALSE
  /\ ignored' = FALSE
  /\ pc' = "drained"
  /\ UNCHANGED <<watch, cap, published, unseen, halted>>

\* DRAIN's answer and AWAIT-COMMIT's branch on it: gone is E-STORE-FILE,
\* an event answers true and the waiter turns, none parks.
Decide ==
  /\ pc = "drained"
  /\ pc' = IF gone THEN "failed" ELSE IF got THEN "turn" ELSE "parked"
  /\ UNCHANGED <<watch, cap, queued, marker, ignored, got, gone, published,
                 unseen, halted>>

\* PARK: the descriptor readable while the queue holds an event ends the
\* wait, and AWAIT-COMMIT drains again.
Wake ==
  /\ pc = "parked"
  /\ queued > 0 \/ marker \/ ignored
  /\ pc' = "taking"
  /\ UNCHANGED <<watch, cap, queued, marker, ignored, got, gone, published,
                 unseen, halted>>

\* AIO:WAIT-READY serves a halt: the wait unwinds.
ParkHalt ==
  /\ pc = "parked"
  /\ halted
  /\ pc' = "stopped"
  /\ UNCHANGED <<watch, cap, queued, marker, ignored, got, gone, published,
                 unseen, halted>>

\* PARK's ready with nothing queued (AIO:POLL: a ready may be spurious):
\* AWAIT-COMMIT drains again. A halt is served first (aio.f WAIT-PASS).
Spurious ==
  /\ pc = "parked"
  /\ ~halted
  /\ pc' = "taking"
  /\ UNCHANGED <<watch, cap, queued, marker, ignored, got, gone, published,
                 unseen, halted>>

\* A throw other than gone's ends the waiter: NOTICE-OPEN's, a failed read
\* in DRAIN, a failed wait in PARK.
Fault ==
  /\ pc \in {"taking", "parked"}
  /\ pc' = "failed"
  /\ UNCHANGED <<watch, cap, queued, marker, ignored, got, gone, published,
                 unseen, halted>>

Waiter == TurnBegin \/ TurnHalt \/ TurnMore \/ TurnIdle \/ Open \/ Drain
          \/ Decide \/ Wake \/ ParkHalt

Next == Waiter \/ Publish \/ Gone \/ Halt \/ Spurious \/ Fault

Spec == Init /\ [][Next]_vars /\ WF_vars(Waiter)

Ended == pc \in {"stopped", "failed"}

\* Every publication while the watch lives is read by a turn that began
\* after it, unless the waiter stopped or failed; once the watch is gone,
\* GoneFails holds the waiter.
Seen == unseen ~> (~unseen \/ Ended \/ watch = "gone")

HaltStops == halted ~> Ended

\* With the watch gone, no park lasts: the waiter fails or stops.
GoneFails == (pc = "parked" /\ watch = "gone") ~> Ended
=============================================================================
