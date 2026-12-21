----------------------------- MODULE TaskQueue -----------------------------
(* A task's queue and the wakes other tasks post to it                     *)
(* (src/lib/task.f QUEUE, CELL-WAKE, QUEUE-WAKE and QUEUE-RELEASE). The    *)
(* TCB's QUEUE cell is a machine of three states: EMPTY (0), no queue and  *)
(* no wake owed; WOKEN, no queue and one wake owed to the owner's next     *)
(* wait; MADE, the queue's descriptor. Its WAKERS cell counts the          *)
(* QUEUE-WAKEs in flight. A waker adds 1 to WAKERS and makes one CAS of    *)
(* EMPTY to WOKEN, whose answer is the state it met: EMPTY or WOKEN ends   *)
(* the wake, MADE has it write to the descriptor; then it adds -1. The     *)
(* owner's run opens the queue, then CASes EMPTY to MADE; when that meets  *)
(* WOKEN it stores MADE and posts one wake to its own new queue before it  *)
(* waits. The releaser, once the owner's thread is joined, reads the cell: *)
(* WOKEN it stores EMPTY and has nothing to close; MADE it stores EMPTY,   *)
(* waits for WAKERS to read 0, then closes the queue. A waker whose CAS    *)
(* comes after the releaser's read or store of EMPTY moves the cell to     *)
(* WOKEN, which holds nothing.                                             *)
(* A closed number may be opened again by anything else in the process,   *)
(* so a write to it after the close lands on another descriptor. The       *)
(* queue's epoll descriptor and eventfd open and close together, so one    *)
(* number stands for the pair. The queue keeps at most one pending wake    *)
(* (an edge-triggered eventfd that is never read, or an auto-reset event), *)
(* which the owner's next wait takes.                                      *)
(* The post to a queue just made cannot fail: a new eventfd's count is far *)
(* below its limit and a new event takes SetEvent, so Post has no failing  *)
(* step.                                                                   *)
(*                                                                         *)
(* Each step below is one atomic step of an interleaving. On arm64         *)
(* atomic-add is LDADDAL, atomic! STLR, atomic@ LDAR and atomic-cas CASAL; *)
(* on x86-64 atomic-add is lock xadd, atomic! xchg and atomic-cas lock     *)
(* cmpxchg, all full barriers. The releaser's store of 0 then load of      *)
(* WAKERS, and a waker's atomic-add then CAS of the cell, are therefore    *)
(* not reordered, and these accesses are sequentially consistent with each *)
(* other. The owner's two moves out of EMPTY or WOKEN are one step: only   *)
(* a waker moves the cell while the owner runs, and only out of EMPTY.     *)
EXTENDS Naturals

(* Two descriptor numbers: the queue takes one and the process may open    *)
(* the other, or the queue's own once it is closed. Two wakers let one be  *)
(* counted before the store of 0 and the other after it, and two wakes     *)
(* meet the cell before the queue. Woken is a value no descriptor equals.  *)
Fds == {1, 2}
Woken == 3
Wakers == {"w1", "w2"}

(* cell: the QUEUE cell; wakers: the WAKERS cell; fdOwner: what each       *)
(* descriptor number is open as; opc and oq: the owner run's place and the *)
(* queue it opened; signal: the queue's pending wake; owed: a wake was     *)
(* posted to the run that its next wait has not taken; rpc and rq: the     *)
(* releaser's place and the cell it read; wpc and wval: each waker's place *)
(* and the descriptor it met.                                              *)
VARIABLES cell, wakers, fdOwner, opc, oq, signal, owed, rpc, rq, wpc, wval
vars == <<cell, wakers, fdOwner, opc, oq, signal, owed, rpc, rq, wpc, wval>>

TypeOK ==
    /\ cell \in {0, Woken} \cup Fds
    /\ wakers \in 0..2
    /\ fdOwner \in [Fds -> {"free", "queue", "other"}]
    /\ opc \in {"start", "opened", "post", "running", "ended"}
    /\ oq \in {0} \cup Fds
    /\ signal \in BOOLEAN
    /\ owed \in BOOLEAN
    /\ rpc \in {"join", "read", "clear", "store", "wait", "close", "done"}
    /\ rq \in {0, Woken} \cup Fds
    /\ wpc \in [Wakers -> {"idle", "cas", "write", "uncount", "done"}]
    /\ wval \in [Wakers -> {0} \cup Fds]

Init ==
    /\ cell = 0
    /\ wakers = 0
    /\ fdOwner = [d \in Fds |-> "free"]
    /\ opc = "start"
    /\ oq = 0
    /\ signal = FALSE
    /\ owed = FALSE
    /\ rpc = "join"
    /\ rq = 0
    /\ wpc = [w \in Wakers |-> "idle"]
    /\ wval = [w \in Wakers |-> 0]

(* A wake posted while the run has not ended is owed to its next wait.     *)
Owe == IF opc # "ended" THEN TRUE ELSE owed

(* ---- the owner's run: TASK:QUEUE opens the queue and stores the cell ---- *)
Open ==
    /\ opc = "start"
    /\ \E d \in Fds :
        /\ fdOwner[d] = "free"
        /\ fdOwner' = [fdOwner EXCEPT ![d] = "queue"]
        /\ oq' = d
    /\ opc' = "opened"
    /\ UNCHANGED <<cell, wakers, signal, owed, rpc, rq, wpc, wval>>

(* EMPTY -> MADE; WOKEN -> MADE with the owed wake still to post.          *)
Make ==
    /\ opc = "opened"
    /\ cell' = oq
    /\ opc' = IF cell = Woken THEN "post" ELSE "running"
    /\ UNCHANGED <<wakers, fdOwner, oq, signal, owed, rpc, rq, wpc, wval>>

Post ==
    /\ opc = "post"
    /\ signal' = TRUE
    /\ opc' = "running"
    /\ UNCHANGED <<cell, wakers, fdOwner, oq, owed, rpc, rq, wpc, wval>>

(* A wait on the queue ends on its pending wake and takes it.              *)
Wait ==
    /\ opc = "running" /\ signal
    /\ signal' = FALSE
    /\ owed' = FALSE
    /\ UNCHANGED <<cell, wakers, fdOwner, opc, oq, rpc, rq, wpc, wval>>

End ==
    /\ opc \in {"start", "running"}
    /\ opc' = "ended"
    /\ UNCHANGED <<cell, wakers, fdOwner, oq, signal, owed, rpc, rq, wpc, wval>>

Owner == Open \/ Make \/ Post \/ Wait \/ End

(* ---- the rest of the process opens and closes descriptors -------------- *)
OtherOpen ==
    /\ \E d \in Fds :
        /\ fdOwner[d] = "free"
        /\ fdOwner' = [fdOwner EXCEPT ![d] = "other"]
    /\ UNCHANGED <<cell, wakers, opc, oq, signal, owed, rpc, rq, wpc, wval>>

OtherClose ==
    /\ \E d \in Fds :
        /\ fdOwner[d] = "other"
        /\ fdOwner' = [fdOwner EXCEPT ![d] = "free"]
    /\ UNCHANGED <<cell, wakers, opc, oq, signal, owed, rpc, rq, wpc, wval>>

(* ---- the releaser: TASK-JOIN-RELEASE's QUEUE-RELEASE -------------------- *)
Join ==
    /\ rpc = "join" /\ opc = "ended"
    /\ rpc' = "read"
    /\ UNCHANGED <<cell, wakers, fdOwner, opc, oq, signal, owed, rq, wpc, wval>>

ReadCell ==
    /\ rpc = "read"
    /\ rq' = cell
    /\ rpc' = CASE cell = 0 -> "done"
                [] cell = Woken -> "clear"
                [] OTHER -> "store"
    /\ UNCHANGED <<cell, wakers, fdOwner, opc, oq, signal, owed, wpc, wval>>

(* WOKEN -> EMPTY: no queue, so nothing to wait for or close.             *)
Clear ==
    /\ rpc = "clear"
    /\ cell' = 0
    /\ rpc' = "done"
    /\ UNCHANGED <<wakers, fdOwner, opc, oq, signal, owed, rq, wpc, wval>>

Store ==
    /\ rpc = "store"
    /\ cell' = 0
    /\ rpc' = "wait"
    /\ UNCHANGED <<wakers, fdOwner, opc, oq, signal, owed, rq, wpc, wval>>

(* The yield loop: a read of WAKERS that is not 0 changes nothing. *)
WaitDone ==
    /\ rpc = "wait" /\ wakers = 0
    /\ rpc' = "close"
    /\ UNCHANGED <<cell, wakers, fdOwner, opc, oq, signal, owed, rq, wpc, wval>>

Close ==
    /\ rpc = "close"
    /\ fdOwner' = [fdOwner EXCEPT ![rq] = "free"]
    /\ rpc' = "done"
    /\ UNCHANGED <<cell, wakers, opc, oq, signal, owed, rq, wpc, wval>>

Releaser == Join \/ ReadCell \/ Clear \/ Store \/ WaitDone \/ Close

(* ---- a waker: QUEUE-WAKE on the owner's TCB, at any time --------------- *)
Count(w) ==
    /\ wpc[w] = "idle"
    /\ wakers' = wakers + 1
    /\ wpc' = [wpc EXCEPT ![w] = "cas"]
    /\ UNCHANGED <<cell, fdOwner, opc, oq, signal, owed, rpc, rq, wval>>

(* CELL-WAKE's move, one step here: the code retries its CAS until one     *)
(* stores, and a try that fails changes nothing. It answers the state it   *)
(* met: EMPTY becomes WOKEN and WOKEN stays, each keeping the wake for the *)
(* owner's queue; MADE is left as it is for the write.                     *)
WakerCas(w) ==
    /\ wpc[w] = "cas"
    /\ IF cell \in Fds
          THEN /\ wval' = [wval EXCEPT ![w] = cell]
               /\ wpc' = [wpc EXCEPT ![w] = "write"]
               /\ UNCHANGED <<cell, owed>>
          ELSE /\ cell' = Woken
               /\ owed' = Owe
               /\ wpc' = [wpc EXCEPT ![w] = "uncount"]
               /\ UNCHANGED wval
    /\ UNCHANGED <<wakers, fdOwner, opc, oq, signal, rpc, rq>>

Write(w) ==
    /\ wpc[w] = "write"
    /\ signal' = TRUE
    /\ owed' = Owe
    /\ wpc' = [wpc EXCEPT ![w] = "uncount"]
    /\ UNCHANGED <<cell, wakers, fdOwner, opc, oq, rpc, rq, wval>>

Uncount(w) ==
    /\ wpc[w] = "uncount"
    /\ wakers' = wakers - 1
    /\ wpc' = [wpc EXCEPT ![w] = "done"]
    /\ UNCHANGED <<cell, fdOwner, opc, oq, signal, owed, rpc, rq, wval>>

Waker(w) == Count(w) \/ WakerCas(w) \/ Write(w) \/ Uncount(w)

Next ==
    \/ Owner \/ OtherOpen \/ OtherClose \/ Releaser
    \/ \E w \in Wakers : Waker(w)

(* A waker that has begun finishes; an owner that opened its queue stores  *)
(* it and posts what it owes; the owner's run ends and the releaser runs   *)
(* on. A waker that never starts, and a wait or an open that never         *)
(* happens, are allowed.                                                   *)
Spec ==
    /\ Init /\ [][Next]_vars
    /\ WF_vars(Make) /\ WF_vars(Post)
    /\ WF_vars(End) /\ WF_vars(Releaser)
    /\ \A w \in Wakers :
        WF_vars(WakerCas(w) \/ Write(w) \/ Uncount(w))

(* A waker about to write holds the queue's descriptor while it is open.   *)
NoWriteToClosed ==
    \A w \in Wakers : wpc[w] = "write" => fdOwner[wval[w]] = "queue"

(* A released run leaves no queue open.                                    *)
NoLeak == rpc = "done" => \A d \in Fds : fdOwner[d] # "queue"

(* A wake posted to the run, before its queue or after, is pending on the  *)
(* queue whenever the owner can wait, so its next wait ends.               *)
WakeKept == (opc = "running" /\ owed) => signal

ReleaseEnds == <>(rpc = "done")
=============================================================================
