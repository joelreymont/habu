------------------------------- MODULE Queue -------------------------------
(* QUEUE (src/lib/queue.f): any task's PUT and CLOSE, the owner's OPEN and *)
(* one reader in GET, over a ring of Cap places. Each word takes the       *)
(* queue's lock (LOCK src/lib/queue.f:67) for its whole step, and the lock *)
(* orders the memory it covers, so one lock section is one step here. The  *)
(* wake a PUT or CLOSE makes is the last thing in its section: a reader it *)
(* lets out of its wait next needs the lock, so it sees the whole section. *)
(* The reader's section and its wait are two steps.                        *)
(*                                                                         *)
(* The reader's park is one kept hint: a wake leaves it whatever the reader*)
(* is doing, a second changes nothing, and a wait takes it without         *)
(* blocking (TaskPark.tla). A wake from elsewhere, which the park allows,  *)
(* may leave one at any time.                                              *)
(*                                                                         *)
(* Records are numbered in the order their PUTs held the lock while the    *)
(* queue was not closed. A PUT is one step, so it does not matter which    *)
(* task makes it: Puts, 4, stands for two writers of two. Cap is 1 or 2,   *)
(* chosen at the start: the ring index wraps in both, and a record waits   *)
(* behind another in one. The owner opens once, and one CLOSE changes the  *)
(* queue: by ClosedEmpty and ParkedInGet a closed queue whose reader ended *)
(* is as it was before its first OPEN, but for old numbers in the ring, so *)
(* a later OPEN begins the same and a second CLOSE changes nothing.        *)
(* Left out: how PUT and GET copy a record's bytes, inside the lock        *)
(* section; a deadline's clock, any wait and any look at an empty queue    *)
(* may find it past. A TASK:HALT of the reader and its wake are one step:  *)
(* between the two the reader can only end sooner.                         *)
EXTENDS Naturals, FiniteSets

Puts == 4
Caps == {1, 2}

(* cap: the capacity OPEN gave; state, first, count, parked: the queue's   *)
(* fields; room: the ring, the number of the record each place holds, 0    *)
(* for none yet; hint: the reader's park; rpc: the reader's place, off     *)
(* before OPEN, out between GETs, look at its lock section, wait in its    *)
(* park, done once told closed, ended once a halt ended it; halted: that a *)
(* TASK:HALT reached the reader. For the claims alone: opened, that OPEN   *)
(* ran; calls, the PUTs made, those a closed queue ignored too; last, the  *)
(* newest number; got, the numbers taken; told, the newest number when the *)
(* reader was last told missed.                                            *)
VARIABLES cap, state, first, count, room, parked, hint, rpc, halted,
          opened, calls, last, got, told
fields == <<cap, state, first, count, room, parked>>
ghosts == <<opened, calls, last, got, told>>
vars == <<fields, hint, rpc, halted, ghosts>>

TypeOK ==
    /\ cap \in Caps
    /\ state \in {"closed", "open", "missed"}
    /\ first \in 0..(cap - 1)
    /\ count \in 0..cap
    /\ room \in [0..(cap - 1) -> 0..Puts]
    /\ parked \in BOOLEAN /\ hint \in BOOLEAN /\ opened \in BOOLEAN
    /\ halted \in BOOLEAN
    /\ rpc \in {"off", "out", "look", "wait", "done", "ended"}
    /\ calls \in 0..Puts /\ last \in 0..calls
    /\ got \in SUBSET (1..Puts) /\ told \in 0..last

Init ==
    /\ cap \in Caps
    /\ state = "closed" /\ first = 0 /\ count = 0 /\ parked = FALSE
    /\ room = [i \in 0..(cap - 1) |-> 0]
    /\ hint = FALSE /\ rpc = "off" /\ halted = FALSE
    /\ opened = FALSE /\ calls = 0 /\ last = 0 /\ got = {} /\ told = 0

(* PLACE src/lib/queue.f:75: the place k past the oldest record's.         *)
Place(k) == (first + k) % cap

(* BECOME src/lib/queue.f:80: a state with nothing waiting.                *)
Become(s) == state' = s /\ first' = 0 /\ count' = 0

(* WAKE-READER src/lib/queue.f:86, by TASK:WAKE.                           *)
WakeReader ==
    /\ parked' = FALSE
    /\ hint' = (hint \/ parked)

(* ---- the owner -------------------------------------------------------- *)
(* OPEN src/lib/queue.f:135. The owner then starts the reader.             *)
Open ==
    /\ ~opened /\ opened' = TRUE
    /\ Become("open")
    /\ rpc' = "out"
    /\ UNCHANGED <<cap, room, parked, hint, halted, calls, last, got, told>>

(* CLOSE src/lib/queue.f:167, by any task.                                 *)
Close ==
    /\ opened /\ state # "closed"
    /\ Become("closed")
    /\ WakeReader
    /\ UNCHANGED <<cap, room, rpc, halted, ghosts>>

(* ---- a writer --------------------------------------------------------- *)
(* PUT src/lib/queue.f:145 and, on an open queue, ADD src/lib/queue.f:103. *)
Put ==
    /\ calls < Puts /\ calls' = calls + 1
    /\ last' = IF state = "closed" THEN last ELSE last + 1
    /\ IF state # "open"
          THEN UNCHANGED <<state, first, count, room, parked, hint>>
          ELSE /\ IF count = cap
                     THEN Become("missed") /\ UNCHANGED room
                     ELSE /\ room' = [room EXCEPT ![Place(count)] = last + 1]
                          /\ count' = count + 1
                          /\ UNCHANGED <<state, first>>
               /\ WakeReader
    /\ UNCHANGED <<cap, rpc, halted, opened, got, told>>

(* ---- the reader, in GET src/lib/queue.f:157 --------------------------- *)
(* GET src/lib/queue.f:157 serves a halt before each look, the first       *)
(* included; one that comes after leaves its hint for the wait.            *)
Enter == rpc' = IF halted THEN "ended" ELSE "look"

Call ==
    /\ rpc = "out" /\ Enter
    /\ UNCHANGED <<fields, hint, halted, ghosts>>

(* LOOK src/lib/queue.f:122, and NEXT src/lib/queue.f:113 on an open queue:*)
(* COPY-OUT src/lib/queue.f:107 takes the oldest record; else the deadline *)
(* is past, or PARKS src/lib/queue.f:91 records the reader, which waits.   *)
Look ==
    /\ rpc = "look"
    /\ \/ /\ state = "closed"
          /\ rpc' = "done" /\ parked' = FALSE
          /\ UNCHANGED <<state, first, count, got, told>>
       \/ /\ state = "missed"
          /\ Become("open") /\ told' = last
          /\ rpc' = "out" /\ parked' = FALSE
          /\ UNCHANGED got
       \/ /\ state = "open" /\ count > 0
          /\ got' = got \cup {room[first]}
          /\ first' = Place(1) /\ count' = count - 1
          /\ rpc' = "out" /\ parked' = FALSE
          /\ UNCHANGED <<state, told>>
       \/ /\ state = "open" /\ count = 0
          /\ \/ rpc' = "out" /\ parked' = FALSE
             \/ rpc' = "wait" /\ parked' = TRUE
          /\ UNCHANGED <<state, first, count, got, told>>
    /\ UNCHANGED <<cap, room, hint, halted, opened, calls, last>>

(* TASK:WAIT-UNTIL takes the hint, and GET looks again.                    *)
Woken ==
    /\ rpc = "wait" /\ hint
    /\ hint' = FALSE /\ Enter
    /\ UNCHANGED <<fields, halted, ghosts>>

(* TASK:WAIT-UNTIL ends at the deadline.                                   *)
TimeOut ==
    /\ rpc = "wait" /\ ~hint /\ Enter
    /\ UNCHANGED <<fields, hint, halted, ghosts>>

(* A wake from elsewhere, or one an earlier wait left.                     *)
Stray ==
    /\ ~hint /\ hint' = TRUE
    /\ UNCHANGED <<fields, rpc, halted, ghosts>>

(* TASK:HALT of the reader, which leaves a hint.                           *)
Halt ==
    /\ rpc \in {"out", "look", "wait"} /\ ~halted
    /\ halted' = TRUE /\ hint' = TRUE
    /\ UNCHANGED <<fields, rpc, ghosts>>

(* Between GETs the reader waits for something else and takes the hint, a  *)
(* halt's included.                                                        *)
Elsewhere ==
    /\ rpc = "out" /\ hint /\ hint' = FALSE
    /\ UNCHANGED <<fields, rpc, halted, ghosts>>

Next == Open \/ Close \/ Put \/ Call \/ Look \/ Woken \/ TimeOut \/ Stray
        \/ Halt \/ Elsewhere

(* The reader calls GET again after each answer but closed, and its steps  *)
(* run while they can. Nothing is assumed of the deadline, of a stray wake,*)
(* of a PUT or of a CLOSE.                                                 *)
Spec == Init /\ [][Next]_vars /\ WF_vars(Call) /\ WF_vars(Look) /\ WF_vars(Woken)

Waiting == {room[Place(k)] : k \in 0..(count - 1)}

(* The records waiting stand in the order they were put, each newer than   *)
(* every one taken: none is taken twice or out of order.                   *)
InOrder ==
    \A k \in 0..(count - 1) :
        /\ \A m \in got : m < room[Place(k)]
        /\ k > 0 => room[Place(k - 1)] < room[Place(k)]

(* A record put while the queue was open was taken, waits, or is one the   *)
(* reader was told it missed or will be; a close ends the promise.         *)
Accounted ==
    state = "open" => \A m \in 1..last : m \in got \cup Waiting \/ m <= told

(* A closed queue, and one with a `missed` to tell, holds nothing.         *)
ClosedEmpty == state # "open" => first = 0 /\ count = 0

(* A reader parked with no hint has nothing to be told, a halt included.   *)
WakeKept ==
    (rpc = "wait" /\ ~hint) =>
        (parked /\ state = "open" /\ count = 0 /\ ~halted)

(* A PUT or CLOSE wakes only a reader inside GET or one a halt ended there,*)
(* and a closed queue wakes none.                                          *)
ParkedInGet ==
    parked => state # "closed" /\ rpc \in {"look", "wait", "ended"}

(* The next two hold even if no wait ever ends at its deadline.            *)
(* Every record put is taken, or the reader is told missed or closed.      *)
Delivered ==
    \A m \in 1..Puts :
        (last >= m) ~> (m \in got \/ told >= m \/ rpc \in {"done", "ended"})

(* A close ends the reader.                                                *)
CloseEnds == (opened /\ state = "closed") ~> (rpc \in {"done", "ended"})
=============================================================================
