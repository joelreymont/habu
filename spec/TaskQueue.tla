----------------------------- MODULE TaskQueue -----------------------------
(* A task's queue and the wakes other tasks post to it                     *)
(* (src/lib/task.f QUEUE-WAKE and QUEUE-RELEASE). The TCB's QUEUE cell is  *)
(* 0 or the queue's descriptor; its WAKERS cell counts the QUEUE-WAKEs in  *)
(* flight. The owner's run stores the cell once it has opened the queue;   *)
(* only the owner stores it non-zero. A waker adds 1 to WAKERS, reads the  *)
(* cell, writes to the descriptor it read when that is not 0, and adds -1. *)
(* The releaser, once the owner's thread is joined, reads the cell; when   *)
(* it is not 0 it stores 0, waits for WAKERS to read 0, then closes the    *)
(* queue. A closed number may be opened again by anything else in the      *)
(* process, so a write to it after the close lands on another descriptor.  *)
(* The queue's epoll descriptor and eventfd open and close together, so    *)
(* one number stands for the pair.                                         *)
(*                                                                         *)
(* Each step below is one atomic step of an interleaving. On arm64         *)
(* atomic-add is LDADDAL, atomic! STLR and atomic@ LDAR; on x86-64         *)
(* atomic-add is lock xadd and atomic! xchg, both full barriers. The       *)
(* releaser's store of 0 then load of WAKERS, and a waker's atomic-add     *)
(* then load of the cell, are therefore not reordered, and these accesses  *)
(* are sequentially consistent with each other.                            *)
EXTENDS Naturals

(* Two descriptor numbers: the queue takes one and the process may open    *)
(* the other, or the queue's own once it is closed. Two wakers let one be  *)
(* counted before the store of 0 and the other after it.                   *)
Fds == {1, 2}
Wakers == {"w1", "w2"}

(* cell: the QUEUE cell; wakers: the WAKERS cell; fdOwner: what each       *)
(* descriptor number is open as; opc: the owner run's place; rpc and rq:   *)
(* the releaser's place and the cell it read; wpc and wval: each waker's   *)
(* place and the cell it read.                                             *)
VARIABLES cell, wakers, fdOwner, opc, rpc, rq, wpc, wval
vars == <<cell, wakers, fdOwner, opc, rpc, rq, wpc, wval>>

TypeOK ==
    /\ cell \in {0} \cup Fds
    /\ wakers \in 0..2
    /\ fdOwner \in [Fds -> {"free", "queue", "other"}]
    /\ opc \in {"start", "running", "ended"}
    /\ rpc \in {"join", "read", "store", "wait", "close", "done"}
    /\ rq \in {0} \cup Fds
    /\ wpc \in [Wakers -> {"idle", "read", "write", "uncount", "done"}]
    /\ wval \in [Wakers -> {0} \cup Fds]

Init ==
    /\ cell = 0
    /\ wakers = 0
    /\ fdOwner = [d \in Fds |-> "free"]
    /\ opc = "start"
    /\ rpc = "join"
    /\ rq = 0
    /\ wpc = [w \in Wakers |-> "idle"]
    /\ wval = [w \in Wakers |-> 0]

(* ---- the owner's run: TASK:QUEUE opens the queue and stores the cell ---- *)
Open ==
    /\ opc = "start"
    /\ \E d \in Fds :
        /\ fdOwner[d] = "free"
        /\ fdOwner' = [fdOwner EXCEPT ![d] = "queue"]
        /\ cell' = d
    /\ opc' = "running"
    /\ UNCHANGED <<wakers, rpc, rq, wpc, wval>>

End ==
    /\ opc \in {"start", "running"}
    /\ opc' = "ended"
    /\ UNCHANGED <<cell, wakers, fdOwner, rpc, rq, wpc, wval>>

(* ---- the rest of the process opens and closes descriptors -------------- *)
OtherOpen ==
    /\ \E d \in Fds :
        /\ fdOwner[d] = "free"
        /\ fdOwner' = [fdOwner EXCEPT ![d] = "other"]
    /\ UNCHANGED <<cell, wakers, opc, rpc, rq, wpc, wval>>

OtherClose ==
    /\ \E d \in Fds :
        /\ fdOwner[d] = "other"
        /\ fdOwner' = [fdOwner EXCEPT ![d] = "free"]
    /\ UNCHANGED <<cell, wakers, opc, rpc, rq, wpc, wval>>

(* ---- the releaser: TASK-JOIN-RELEASE's QUEUE-RELEASE -------------------- *)
Join ==
    /\ rpc = "join" /\ opc = "ended"
    /\ rpc' = "read"
    /\ UNCHANGED <<cell, wakers, fdOwner, opc, rq, wpc, wval>>

ReadCell ==
    /\ rpc = "read"
    /\ rq' = cell
    /\ rpc' = IF cell = 0 THEN "done" ELSE "store"
    /\ UNCHANGED <<cell, wakers, fdOwner, opc, wpc, wval>>

Store ==
    /\ rpc = "store"
    /\ cell' = 0
    /\ rpc' = "wait"
    /\ UNCHANGED <<wakers, fdOwner, opc, rq, wpc, wval>>

(* The yield loop: a read of WAKERS that is not 0 changes nothing. *)
WaitDone ==
    /\ rpc = "wait" /\ wakers = 0
    /\ rpc' = "close"
    /\ UNCHANGED <<cell, wakers, fdOwner, opc, rq, wpc, wval>>

Close ==
    /\ rpc = "close"
    /\ fdOwner' = [fdOwner EXCEPT ![rq] = "free"]
    /\ rpc' = "done"
    /\ UNCHANGED <<cell, wakers, opc, rq, wpc, wval>>

Releaser == Join \/ ReadCell \/ Store \/ WaitDone \/ Close

(* ---- a waker: QUEUE-WAKE on the owner's TCB, at any time --------------- *)
Count(w) ==
    /\ wpc[w] = "idle"
    /\ wakers' = wakers + 1
    /\ wpc' = [wpc EXCEPT ![w] = "read"]
    /\ UNCHANGED <<cell, fdOwner, opc, rpc, rq, wval>>

WakerRead(w) ==
    /\ wpc[w] = "read"
    /\ wval' = [wval EXCEPT ![w] = cell]
    /\ wpc' = [wpc EXCEPT ![w] = IF cell = 0 THEN "uncount" ELSE "write"]
    /\ UNCHANGED <<cell, wakers, fdOwner, opc, rpc, rq>>

Write(w) ==
    /\ wpc[w] = "write"
    /\ wpc' = [wpc EXCEPT ![w] = "uncount"]
    /\ UNCHANGED <<cell, wakers, fdOwner, opc, rpc, rq, wval>>

Uncount(w) ==
    /\ wpc[w] = "uncount"
    /\ wakers' = wakers - 1
    /\ wpc' = [wpc EXCEPT ![w] = "done"]
    /\ UNCHANGED <<cell, fdOwner, opc, rpc, rq, wval>>

Waker(w) == Count(w) \/ WakerRead(w) \/ Write(w) \/ Uncount(w)

Next ==
    \/ Open \/ End \/ OtherOpen \/ OtherClose \/ Releaser
    \/ \E w \in Wakers : Waker(w)

(* A waker that has begun finishes; the owner's run ends and the releaser  *)
(* runs on. A waker that never starts is allowed.                          *)
Spec ==
    /\ Init /\ [][Next]_vars
    /\ WF_vars(End) /\ WF_vars(Releaser)
    /\ \A w \in Wakers :
        WF_vars(WakerRead(w) \/ Write(w) \/ Uncount(w))

(* A waker about to write holds the queue's descriptor while it is open.   *)
NoWriteToClosed ==
    \A w \in Wakers : wpc[w] = "write" => fdOwner[wval[w]] = "queue"

(* A released run leaves no queue open.                                    *)
NoLeak == rpc = "done" => \A d \in Fds : fdOwner[d] # "queue"

ReleaseEnds == <>(rpc = "done")
=============================================================================
