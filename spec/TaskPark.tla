------------------------------ MODULE TaskPark ------------------------------
(* A task's park, the hint cell beside it, its owner and the tasks that   *)
(* wake it (PARK-NONE src/lib/task.f:400-490, the park machine). The park *)
(* is a counting semaphore; the cell (TCB.HINT src/habu/task-abi.f:64, or *)
(* MAIN-HINT) is NONE (0), no park and no hint; OWED (1), no park and one *)
(* hint owed to the owner's first wait; LIVE (2), the park live with no   *)
(* hint; HINTED (3), one hint posted, its post in flight, or taken by a   *)
(* wait that has not cleared it. A waker changes the owner's state, then  *)
(* sets the hint bit by one CAS that succeeds whatever it met             *)
(* (PARK-HINT src/lib/task.f:418-420, by                                  *)
(* HINT-TRY src/lib/task.f:413-416): NONE becomes OWED, LIVE becomes      *)
(* HINTED and the waker posts the park, OWED and HINTED stay. The owner   *)
(* re-checks its state, then waits: its first wait makes the park when    *)
(* the cell holds none (PARK-SELF src/lib/task.f:467-473;                 *)
(* MAIN-PARK-CREATE src/lib/task.f:459-463;                               *)
(* PARK-MAKE src/lib/task.f:427-431), moving NONE to LIVE, or OWED to     *)
(* HINTED and posting its own new park; a host that refuses main's        *)
(* semaphore ends the process there. A wait that takes the count moves    *)
(* HINTED to LIVE (PARK-TAKE src/lib/task.f:433-434) before the caller    *)
(* re-checks; a timed wait may end at its deadline having taken nothing   *)
(* and leave the cell. A task's run may end and the next one start, whose *)
(* activation takes a posted count and clears the cell as a wait does,    *)
(* else changes nothing (PARK-DRAIN src/lib/task.f:445-446). For a task   *)
(* the maker is PREPARE's PARK-CREATE src/lib/task.f:438-441, before any  *)
(* waker can find the task running, so a waker never meets NONE there,    *)
(* and a task whose PREPARE fails never runs; the model lets wakers come  *)
(* first, as they do for the main thread.                                 *)
(*                                                                         *)
(* Each step is one atomic step of an interleaving. On arm64 atomic@ is   *)
(* LDAR, atomic! STLR and atomic-cas CASAL; on x86-64 atomic! is xchg and *)
(* atomic-cas lock cmpxchg, full barriers. A waker's CAS always stores,   *)
(* so its earlier store of the owner's state is released before the cell *)
(* moves on; the owner's CAS of HINTED to LIVE acquires before its        *)
(* re-check reads the state. A semaphore post and a wait that takes it    *)
(* order memory as well. So a change and its hint, and a clear and the    *)
(* re-check after it, are each seen in order, and the interleaving below  *)
(* is sequentially consistent. HINT-TRY's read and CAS are one step: a    *)
(* CAS that meets a moved cell changes nothing and is tried again. The    *)
(* owner's re-check and PARK-SELF's read of the cell are one step: only   *)
(* the owner moves the cell's park bit.                                   *)
EXTENDS Naturals, FiniteSets

(* Two wakers let both meet LIVE around one post; two wakes each let a    *)
(* waker meet the hint its own first wake left.                           *)
Wakers == {"w1", "w2"}
Wakes == 2
MaxGen == Cardinality(Wakers) * Wakes

None == 0
Owed == 1
Live == 2
Hinted == 3

(* cell: the hint cell; sem: the park's count; gen: the owner's state,    *)
(* one step per change a waker makes; seen: the state the owner's last    *)
(* re-check read; opc: the owner's place; wpc and wn: each waker's place  *)
(* and the changes it has made.                                           *)
VARIABLES cell, sem, gen, seen, opc, wpc, wn
vars == <<cell, sem, gen, seen, opc, wpc, wn>>

TypeOK ==
    /\ cell \in {None, Owed, Live, Hinted}
    /\ sem \in Nat
    /\ gen \in 0..MaxGen
    /\ seen \in 0..gen
    /\ opc \in {"check", "make", "post", "wait", "clear", "drain"}
    /\ wpc \in [Wakers -> {"idle", "hint", "post"}]
    /\ wn \in [Wakers -> 0..Wakes]

Init ==
    /\ cell = None
    /\ sem = 0
    /\ gen = 0
    /\ seen = 0
    /\ opc = "check"
    /\ wpc = [w \in Wakers |-> "idle"]
    /\ wn = [w \in Wakers |-> 0]

(* ---- the owner -------------------------------------------------------- *)
(* The caller's re-check of its state, then WAIT, WAIT-MS or WAIT-UNTIL   *)
(* (TASK-STOP src/lib/task.f:477-480,                                     *)
(* TASK-STOP-UNTIL src/lib/task.f:1940-1942): PARK-SELF makes the park    *)
(* when the cell's park bit is clear.                                     *)
Check ==
    /\ opc = "check"
    /\ seen' = gen
    /\ opc' = IF cell \in {None, Owed} THEN "make" ELSE "wait"
    /\ UNCHANGED <<cell, sem, gen, wpc, wn>>

(* PARK-MAKE, once the maker made the semaphore: NONE -> LIVE by CAS, or  *)
(* OWED -> HINTED with its own post still to make. Only the maker leaves  *)
(* OWED. A refused semaphore is no step here: main's ends the process     *)
(* (MAIN-PARK-CREATE), and a task's fails its PREPARE, whose task never   *)
(* runs.                                                                  *)
Make ==
    /\ opc = "make"
    /\ cell' = IF cell = Owed THEN Hinted ELSE Live
    /\ opc' = IF cell = Owed THEN "post" ELSE "wait"
    /\ UNCHANGED <<sem, gen, seen, wpc, wn>>

SelfPost ==
    /\ opc = "post"
    /\ sem' = sem + 1
    /\ opc' = "wait"
    /\ UNCHANGED <<cell, gen, seen, wpc, wn>>

(* SEM-WAIT, or SEM-WAIT-UNTIL answering true, takes the count.           *)
Take ==
    /\ opc = "wait" /\ sem > 0
    /\ sem' = sem - 1
    /\ opc' = "clear"
    /\ UNCHANGED <<cell, gen, seen, wpc, wn>>

(* SEM-WAIT-UNTIL answers false at its deadline, having taken nothing.    *)
TimeOut ==
    /\ opc = "wait" /\ sem = 0
    /\ opc' = "check"
    /\ UNCHANGED <<cell, sem, gen, seen, wpc, wn>>

(* PARK-TAKE: the CAS HINTED -> LIVE.                                     *)
Clear ==
    /\ opc = "clear"
    /\ cell' = IF cell = Hinted THEN Live ELSE cell
    /\ opc' = "check"
    /\ UNCHANGED <<sem, gen, seen, wpc, wn>>

(* A task's run ends and TASK-START opens the next                        *)
(* (PARK-DRAIN src/lib/task.f:1415).                                      *)
Restart ==
    /\ opc = "check" /\ cell \in {Live, Hinted}
    /\ opc' = "drain"
    /\ UNCHANGED <<cell, sem, gen, seen, wpc, wn>>

(* PARK-DRAIN: SEM-TRY-WAIT, then PARK-TAKE when it took the count.       *)
Drain ==
    /\ opc = "drain"
    /\ IF sem > 0
          THEN /\ sem' = sem - 1
               /\ opc' = "clear"
          ELSE /\ opc' = "check"
               /\ UNCHANGED sem
    /\ UNCHANGED <<cell, gen, seen, wpc, wn>>

Owner == Check \/ Make \/ SelfPost \/ Take \/ TimeOut \/ Clear
         \/ Restart \/ Drain

(* ---- a waker: TASK-WAKE or HALT --------------------------------------- *)
(* TASK-WAKE src/lib/task.f:484-490 or HALT src/lib/task.f:1529-1532.     *)
Change(w) ==
    /\ wpc[w] = "idle" /\ wn[w] < Wakes
    /\ gen' = gen + 1
    /\ wn' = [wn EXCEPT ![w] = @ + 1]
    /\ wpc' = [wpc EXCEPT ![w] = "hint"]
    /\ UNCHANGED <<cell, sem, seen, opc>>

(* HINT-TRY's CAS that sets the bit, answering the state it met.          *)
Hint(w) ==
    /\ wpc[w] = "hint"
    /\ cell' = IF cell \in {None, Live} THEN cell + 1 ELSE cell
    /\ wpc' = [wpc EXCEPT ![w] = IF cell = Live THEN "post" ELSE "idle"]
    /\ UNCHANGED <<sem, gen, seen, opc, wn>>

Post(w) ==
    /\ wpc[w] = "post"
    /\ sem' = sem + 1
    /\ wpc' = [wpc EXCEPT ![w] = "idle"]
    /\ UNCHANGED <<cell, gen, seen, opc, wn>>

Waker(w) == Change(w) \/ Hint(w) \/ Post(w)

Next == Owner \/ \E w \in Wakers : Waker(w)

(* A wait that can take a count takes it, and a waker that has changed    *)
(* the state hints and posts: the scheduler runs a thread that has a step *)
(* to take. Nothing is assumed of the owner's own code, which may stop    *)
(* re-checking, end its run or time out.                                  *)
Spec ==
    /\ Init /\ [][Next]_vars
    /\ WF_vars(Take)
    /\ \A w \in Wakers : WF_vars(Hint(w) \/ Post(w))

(* The posts made, in flight and taken but not cleared. *)
Pending ==
    sem
    + Cardinality({w \in Wakers : wpc[w] = "post"})
    + (IF opc \in {"post", "clear"} THEN 1 ELSE 0)

(* At most one outstanding post: the park's count never passes one, so   *)
(* no post meets SEM_VALUE_MAX; and the cell holds HINTED exactly while   *)
(* one post is outstanding.                                               *)
OnePost == Pending = IF cell = Hinted THEN 1 ELSE 0

(* An owner about to block on an empty park with no hint outstanding has *)
(* read every change made so far, or a waker still to hint will post.     *)
WakeKept ==
    (opc = "wait" /\ cell = Live)
        => (seen = gen \/ \E w \in Wakers : wpc[w] = "hint")

(* No lost wake: an owner blocked in its wait while a change is unread    *)
(* leaves the wait.                                                        *)
WaitEnds == (opc = "wait" /\ seen < gen) ~> (opc # "wait")
=============================================================================
