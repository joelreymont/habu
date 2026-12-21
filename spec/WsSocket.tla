------------------------------ MODULE WsSocket ------------------------------
(* WebSocket handler calls on their socket's own connection task, as WS    *)
(* (src/lib/net/ws.f) is to run them: one I/O task reads and writes every  *)
(* socket, and each socket's calls, `opened`, its messages and `closed`,   *)
(* run in order on the task that ACCEPTed it.                              *)
(*                                                                         *)
(* ACCEPT, on the connection's task, RESERVEs a slot that is none: an      *)
(* entry of a POOL, whose entries never move and which holds no count, so  *)
(* Slots has one for every socket and a slot a socket held earlier may be  *)
(* taken again; the handle is slot and generation. Under LOCK it then      *)
(* takes the connection, opens the slot, names itself the slot's runner    *)
(* and queues `opened` in the slot's one call, or, with WS stopping or its *)
(* I/O task left, gives the slot back. The route handler that called       *)
(* ACCEPT runs on; once it returns the task loops: under LOCK it ends when *)
(* its slot has been retired (the generation moved), takes a queued call,  *)
(* copying the slot's handler, argument and message, or else WAITs; it     *)
(* re-checks after every wait. A call's end, under LOCK, retires the slot  *)
(* after `closed`, and after any call once the I/O task has left           *)
(* (LEFT-OFF); the task ends after `closed`. A halt, HTTP:STOP's or any    *)
(* other, may come at any time and ends the task in its route handler, at  *)
(* its wait or at its call's end; however the task ends, under LOCK it     *)
(* then gives up a slot still its own (ABANDON, registered on the task's   *)
(* end before ADOPT): the slot names no runner, an open or closing socket  *)
(* is lost and a queued call dropped, and the I/O task retires the slot,   *)
(* or the task itself once the I/O task has left.                          *)
(*                                                                         *)
(* The I/O task queues a message or `closed` and WAKEs the slot's runner   *)
(* in one LOCK hold, which io = "wake" stands for: no step that takes LOCK *)
(* comes between. It reads a message only while the slot is taking and its *)
(* call is free, so it reads no more from a socket whose call is out. Once *)
(* the phase is closed and no call is out it queues `closed` (FINISH), or  *)
(* retires a slot with no runner. A WAKE that comes before the WAIT is     *)
(* kept: the park holds at most one hint (TaskPark.tla), a WAKE while it   *)
(* holds one changing nothing, and a WAIT takes it. TaskPark's take and    *)
(* clear are one step here: a hint that comes between them, which the code *)
(* drops, is the same hint coming just before the take, since the task     *)
(* re-checks its slot under LOCK only after the clear. A WAKE's or HALT's  *)
(* CAS and its post are one step too: while the post is in flight a WAIT   *)
(* blocks and another WAKE or HALT changes nothing, as after it, and the   *)
(* waker goes on to post (TaskPark's Spec).                                *)
(*                                                                         *)
(* A sender holds a socket's handle from ACCEPT on and may CLOSE through   *)
(* it at any time; it reaches the slot only while its handle is CURRENT?,  *)
(* as a SEND does, whose frame the model leaves out. The peer sends        *)
(* messages, closes or is lost at any time. START claims an idle run       *)
(* unless a call is not free (CLAIM-START). STOP has the I/O task send     *)
(* 1001 to every open socket, waits for it to leave, which it does once no *)
(* slot is set, else kills it at the deadline, its CLEANUP retiring every  *)
(* slot that holds a socket and no call and waking the slot's runner; then *)
(* waits for every handshake inside ACCEPT and, until the deadline, for    *)
(* every call, and drops each call still queued (DROP-QUEUED).             *)
(*                                                                         *)
(* Bounds: two sockets, Msgs messages each (two in WsSocket.cfg, one in    *)
(* WsSocket-live.cfg), one restart, and a halt of the first socket's task  *)
(* only. A handler call that fails shuts the socket under 1011, a phase    *)
(* change the peer's PeerEnd stands for.                                   *)
EXTENDS Naturals, Sequences, FiniteSets

Socks == 1..2
(* A slot for every socket: SLOTS holds no count.                          *)
Slots == Socks
(* The most messages read from each socket, `opened` and `closed` not      *)
(* counted.                                                                *)
CONSTANT Msgs
MaxStarts == 2
(* The sockets whose task a halt may end.                                  *)
Halts == {1}

(* The messages a handler is told: `opened`, 1..Msgs, `closed`.            *)
Opened == 0
Closed == Msgs + 1

(* The run (ws.f ENUM run; stopped is idle here, since only ACCEPT's      *)
(* throw before RESERVE tells them apart) and the stopper: claimed,       *)
(* awaiting the task's leaving, killing it, awaiting handshakes and       *)
(* calls. stopping: STOPPING. left: LEFT. sawStop: the I/O task has sent  *)
(* its 1001 frames. passed: this STOP's deadline passed. epoch: the run's *)
(* number. cut: the runs whose STOP passed its deadline.                  *)
VARIABLES run, epoch, starts, stopPc, stopping, left, sawStop, passed, cut
(* io: the I/O task off, serving, or about to WAKE ioTo's task.            *)
VARIABLES io, ioTo
(* Per slot: phase, generation, the socket it holds, delivery, its one     *)
(* call and the message queued in it, and whether it names its socket's    *)
(* task (RUNNER).                                                          *)
VARIABLES phase, gen, owner, deliv, call, callMsg, runner
(* Per socket and its task: pc; its slot, generation, run; its handle      *)
(* published (known); its park's hint, 0 or 1; halted; the call's copy     *)
(* <<socket, message>> taken under LOCK; the calls its handler was told;   *)
(* messages read; times retired. misdirect: a send reached another socket. *)
VARIABLES pc, slot, hgen, epochOf, known, hint, halted, copy, told, read,
          retired, misdirect

vars == <<run, epoch, starts, stopPc, stopping, left, sawStop, passed, cut,
          io, ioTo, phase, gen, owner, deliv, call, callMsg, runner, pc, slot,
          hgen, epochOf, known, hint, halted, copy, told, read, retired,
          misdirect>>
runVars == <<run, epoch, starts, stopPc, stopping, left, sawStop, passed,
             cut>>
slotVars == <<phase, gen, owner, deliv, call, callMsg, runner>>
sockVars == <<pc, slot, hgen, epochOf, known, hint, halted, copy, told,
              read, retired, misdirect>>

Init ==
    /\ run = "idle"
    /\ epoch = 0
    /\ starts = 0
    /\ stopPc = "none"
    /\ stopping = FALSE
    /\ left = FALSE
    /\ sawStop = FALSE
    /\ passed = FALSE
    /\ cut = {}
    /\ io = "off"
    /\ ioTo = 0
    /\ phase = [k \in Slots |-> "none"]
    /\ gen = [k \in Slots |-> 0]
    /\ owner = [k \in Slots |-> 0]
    /\ deliv = [k \in Slots |-> "free"]
    /\ call = [k \in Slots |-> "free"]
    /\ callMsg = [k \in Slots |-> Opened]
    /\ runner = [k \in Slots |-> FALSE]
    /\ pc = [s \in Socks |-> "new"]
    /\ slot = [s \in Socks |-> 1]
    /\ hgen = [s \in Socks |-> 0]
    /\ epochOf = [s \in Socks |-> 0]
    /\ known = [s \in Socks |-> FALSE]
    /\ hint = [s \in Socks |-> 0]
    /\ halted = [s \in Socks |-> FALSE]
    /\ copy = [s \in Socks |-> <<0, 0>>]
    /\ told = [s \in Socks |-> <<>>]
    /\ read = [s \in Socks |-> 0]
    /\ retired = [s \in Socks |-> 0]
    /\ misdirect = FALSE

(* VACATE of each slot in K: its handles stale, the slot none and free.    *)
(* Its runner is history nothing reads, dropped to merge states.           *)
Vacate(K) ==
    /\ gen' = [k \in Slots |-> IF k \in K THEN gen[k] + 1 ELSE gen[k]]
    /\ phase' = [k \in Slots |-> IF k \in K THEN "none" ELSE phase[k]]
    /\ owner' = [k \in Slots |-> IF k \in K THEN 0 ELSE owner[k]]
    /\ deliv' = [k \in Slots |-> IF k \in K THEN "free" ELSE deliv[k]]
    /\ call' = [k \in Slots |-> IF k \in K THEN "free" ELSE call[k]]
    /\ runner' = [k \in Slots |-> IF k \in K THEN FALSE ELSE runner[k]]
    /\ retired' = [s \in Socks |->
                    retired[s] + Cardinality({k \in K : owner[k] = s})]

(* CLEANUP, as the I/O task leaves: LEFT, and every slot that holds a      *)
(* socket and no call retired, its runner woken (DISCARD).                 *)
Cleanup ==
    LET K == {k \in Slots : phase[k] \notin {"none", "reserved"}
                            /\ deliv[k] = "taking" /\ call[k] = "free"}
    IN
    /\ left' = TRUE
    /\ io' = "off"
    /\ ioTo' = 0
    /\ Vacate(K)
    /\ hint' = [s \in Socks |->
                 IF \E k \in K : owner[k] = s /\ runner[k] THEN 1 ELSE hint[s]]

(* ---- ACCEPT and the socket's task                                       *)

(* RESERVE: any slot that is none, as POOL gives its free stack's top or   *)
(* an entry never claimed, while the run runs and is not stopping.         *)
Reserve(s) ==
    /\ pc[s] = "new"
    /\ IF run = "running" /\ ~stopping /\ ~left
       THEN \E k \in Slots :
               /\ phase[k] = "none"
               /\ phase' = [phase EXCEPT ![k] = "reserved"]
               /\ owner' = [owner EXCEPT ![k] = s]
               /\ slot' = [slot EXCEPT ![s] = k]
               /\ hgen' = [hgen EXCEPT ![s] = gen[k]]
               /\ epochOf' = [epochOf EXCEPT ![s] = epoch]
               /\ pc' = [pc EXCEPT ![s] = "reserved"]
               /\ UNCHANGED <<gen, deliv, call, callMsg, runner, known, hint,
                              halted, copy, told, read, retired, misdirect>>
       ELSE /\ pc' = [pc EXCEPT ![s] = "end"]
            /\ UNCHANGED <<slotVars, slot, hgen, epochOf, known, hint,
                           halted, copy, told, read, retired, misdirect>>
    /\ UNCHANGED <<runVars, io, ioTo>>

(* ADOPT and OPEN-CALL under LOCK, or GIVE-BACK.                           *)
Adopt(s) ==
    LET k == slot[s] IN
    /\ pc[s] = "reserved"
    /\ io /= "wake"
    /\ IF stopping \/ left
       THEN /\ Vacate({k})
            /\ pc' = [pc EXCEPT ![s] = "end"]
            /\ UNCHANGED <<callMsg, known>>
       ELSE /\ phase' = [phase EXCEPT ![k] = "open"]
            /\ deliv' = [deliv EXCEPT ![k] = "opening"]
            /\ call' = [call EXCEPT ![k] = "queued"]
            /\ callMsg' = [callMsg EXCEPT ![k] = Opened]
            /\ runner' = [runner EXCEPT ![k] = TRUE]
            /\ known' = [known EXCEPT ![s] = TRUE]
            /\ pc' = [pc EXCEPT ![s] = "handler"]
            /\ UNCHANGED <<gen, owner, retired>>
    /\ UNCHANGED <<runVars, io, ioTo, slot, hgen, epochOf, hint, halted,
                   copy, told, read, misdirect>>

(* The route handler returns and the task's turns begin. A halt that ends *)
(* the handler leads to the same end as a halt at check: Abandon, or       *)
(* Check's end once the slot has been retired.                             *)
Return(s) ==
    /\ pc[s] = "handler"
    /\ pc' = [pc EXCEPT ![s] = "check"]
    /\ UNCHANGED <<runVars, io, ioTo, slotVars, slot, hgen, epochOf, known,
                   hint, halted, copy, told, read, retired, misdirect>>

(* Under LOCK: end, take the queued call, or wait. The task ends. Its      *)
(* hints, and what it was told and read, are history the properties have   *)
(* checked while it ran; nothing tells it more (StaleNeverReaches), so it  *)
(* drops them, which merges the states that differ only there.             *)
Ends(s) ==
    /\ pc' = [pc EXCEPT ![s] = "end"]
    /\ hint' = [hint EXCEPT ![s] = 0]
    /\ told' = [told EXCEPT ![s] = <<>>]
    /\ read' = [read EXCEPT ![s] = 0]

Check(s) ==
    LET k == slot[s] IN
    /\ pc[s] = "check"
    /\ io /= "wake"
    /\ gen[k] = hgen[s] => ~halted[s]
    /\ CASE gen[k] /= hgen[s] ->
              /\ Ends(s)
              /\ UNCHANGED <<call, copy>>
         [] call[k] = "queued" ->
              /\ call' = [call EXCEPT ![k] = "running"]
              /\ copy' = [copy EXCEPT ![s] = <<owner[k], callMsg[k]>>]
              /\ told' = [told EXCEPT ![owner[k]] =
                            Append(told[owner[k]], callMsg[k])]
              /\ pc' = [pc EXCEPT ![s] = "call"]
              /\ UNCHANGED <<hint, read>>
         [] OTHER ->
              /\ pc' = [pc EXCEPT ![s] = "wait"]
              /\ UNCHANGED <<call, copy, told, hint, read>>
    /\ UNCHANGED <<runVars, io, ioTo, phase, gen, owner, deliv, callMsg,
                   runner, slot, hgen, epochOf, known, halted, retired,
                   misdirect>>

(* A halted task, its slot still its own, ends under LOCK (ABANDON): the   *)
(* slot names no runner and an open or closing socket is lost; a queued    *)
(* call is dropped, `closed`'s retiring the slot and any other's leaving   *)
(* it taking; with the I/O task left the slot is retired (LEFT-OFF).       *)
Abandon(s) ==
    LET k == slot[s] IN
    /\ pc[s] = "check"
    /\ io /= "wake"
    /\ halted[s]
    /\ gen[k] = hgen[s]
    /\ Ends(s)
    /\ IF left \/ (call[k] = "queued" /\ deliv[k] = "closing")
       THEN /\ Vacate({k})
            /\ UNCHANGED callMsg
       ELSE /\ phase' = [phase EXCEPT ![k] =
                            IF @ \in {"open", "closing"} THEN "closed" ELSE @]
            /\ deliv' = [deliv EXCEPT ![k] = "taking"]
            /\ call' = [call EXCEPT ![k] = "free"]
            /\ runner' = [runner EXCEPT ![k] = FALSE]
            /\ UNCHANGED <<gen, owner, callMsg, retired>>
    /\ UNCHANGED <<runVars, io, ioTo, slot, hgen, epochOf, known, halted,
                   copy, misdirect>>

(* TASK:WAIT returns on a hint, which it takes, or on a halt.              *)
Wait(s) ==
    /\ pc[s] = "wait"
    /\ hint[s] > 0 \/ halted[s]
    /\ hint' = [hint EXCEPT ![s] = IF @ > 0 THEN @ - 1 ELSE 0]
    /\ pc' = [pc EXCEPT ![s] = "check"]
    /\ UNCHANGED <<runVars, io, ioTo, slotVars, slot, hgen, epochOf, known,
                   halted, copy, told, read, retired, misdirect>>

(* The call's end under LOCK: `closed`'s retires the slot and ends the     *)
(* task; any other's, with the I/O task left, retires it (LEFT-OFF).       *)
End(s) ==
    LET k == slot[s] IN
    /\ pc[s] = "call"
    /\ io /= "wake"
    /\ copy' = [copy EXCEPT ![s] = <<0, 0>>]
    /\ CASE deliv[k] = "closing" ->
              /\ Vacate({k})
              /\ Ends(s)
         [] left ->
              /\ Vacate({k})
              /\ pc' = [pc EXCEPT ![s] = "check"]
              /\ UNCHANGED <<hint, told, read>>
         [] OTHER ->
              /\ call' = [call EXCEPT ![k] = "free"]
              /\ deliv' = [deliv EXCEPT ![k] = "taking"]
              /\ pc' = [pc EXCEPT ![s] = "check"]
              /\ UNCHANGED <<phase, gen, owner, runner, retired, hint, told,
                             read>>
    /\ UNCHANGED <<runVars, io, ioTo, callMsg, slot, hgen, epochOf, known,
                   halted, misdirect>>

(* A halt, HTTP:STOP's or any other, of a socket task, at any time; it     *)
(* also stands for the task's own end at HTTP:STOP and for a throw that    *)
(* ends the task before its turns.                                         *)
Halt(s) ==
    /\ pc[s] \in {"handler", "check", "wait", "call"}
    /\ ~halted[s]
    /\ halted' = [halted EXCEPT ![s] = TRUE]
    /\ UNCHANGED <<runVars, io, ioTo, slotVars, pc, slot, hgen, epochOf,
                   known, hint, copy, told, read, retired, misdirect>>

SockStep(s) ==
    Adopt(s) \/ Return(s) \/ Check(s) \/ Abandon(s) \/ Wait(s) \/ End(s)

(* ---- The sender                                                         *)

(* CURRENT?: the handle names its slot's socket.                           *)
Current(s) ==
    /\ known[s]
    /\ gen[slot[s]] = hgen[s]
    /\ phase[slot[s]] \notin {"none", "reserved"}

(* CLOSE: an open socket sends its close frame and awaits the peer's.      *)
Close(s) ==
    /\ Current(s)
    /\ phase[slot[s]] = "open"
    /\ phase' = [phase EXCEPT ![slot[s]] = "closing"]
    /\ misdirect' = (misdirect \/ owner[slot[s]] /= s)
    /\ UNCHANGED <<runVars, io, ioTo, gen, owner, deliv, call, callMsg, runner,
                   pc, slot, hgen, epochOf, known, hint, halted, copy, told,
                   read, retired>>

(* ---- The I/O task                                                       *)

(* Under LOCK: message m queued in slot k's call; its WAKE comes next, in  *)
(* the same hold.                                                          *)
Queue(k, m) ==
    /\ call' = [call EXCEPT ![k] = "queued"]
    /\ callMsg' = [callMsg EXCEPT ![k] = m]
    /\ io' = "wake"
    /\ ioTo' = owner[k]

(* A message read whole, while the slot is taking and no call is out.      *)
Read(k) ==
    /\ io = "serve"
    /\ phase[k] \in {"open", "closing"}
    /\ deliv[k] = "taking"
    /\ call[k] = "free"
    /\ read[owner[k]] < Msgs
    /\ Queue(k, read[owner[k]] + 1)
    /\ read' = [read EXCEPT ![owner[k]] = @ + 1]
    /\ UNCHANGED <<runVars, phase, gen, owner, deliv, runner, pc, slot, hgen,
                   epochOf, known, hint, halted, copy, told, retired,
                   misdirect>>

(* FINISH: the phase is closed and no call is out; `closed` is queued, or  *)
(* the slot retired when it names no runner (TAKE-CLOSED).                 *)
Finish(k) ==
    /\ io = "serve"
    /\ phase[k] = "closed"
    /\ deliv[k] = "taking"
    /\ call[k] = "free"
    /\ IF runner[k]
       THEN /\ Queue(k, Closed)
            /\ deliv' = [deliv EXCEPT ![k] = "closing"]
            /\ UNCHANGED <<phase, gen, owner, runner, retired>>
       ELSE /\ Vacate({k})
            /\ UNCHANGED <<io, ioTo, callMsg>>
    /\ UNCHANGED <<runVars, pc, slot, hgen, epochOf, known, hint, halted,
                   copy, told, read, misdirect>>

IoWake ==
    /\ io = "wake"
    /\ hint' = [hint EXCEPT ![ioTo] = 1]
    /\ io' = "serve"
    /\ ioTo' = 0
    /\ UNCHANGED <<runVars, slotVars, pc, slot, hgen, epochOf, known, halted,
                   copy, told, read, retired, misdirect>>

(* The peer closes or is lost, or a handler call fails: 1011.              *)
PeerEnd(k) ==
    /\ io = "serve"
    /\ phase[k] = "open"
    /\ phase' = [phase EXCEPT ![k] = "closed"]
    /\ UNCHANGED <<runVars, io, ioTo, gen, owner, deliv, call, callMsg, runner,
                   sockVars>>

(* A closing socket gets the peer's close, or gives up on it.              *)
GiveUp(k) ==
    /\ io = "serve"
    /\ phase[k] = "closing"
    /\ phase' = [phase EXCEPT ![k] = "closed"]
    /\ UNCHANGED <<runVars, io, ioTo, gen, owner, deliv, call, callMsg, runner,
                   sockVars>>

(* The I/O task sees the stop: 1001 to every open socket.                  *)
Farewell ==
    /\ io = "serve"
    /\ stopping
    /\ ~sawStop
    /\ sawStop' = TRUE
    /\ phase' = [k \in Slots |-> IF phase[k] = "open" THEN "closing"
                                 ELSE phase[k]]
    /\ UNCHANGED <<run, epoch, starts, stopPc, stopping, left, passed, cut,
                   io, ioTo, gen, owner, deliv, call, callMsg, runner, sockVars>>

(* A stopping I/O task leaves once no slot is set.                         *)
Leave ==
    /\ io = "serve"
    /\ sawStop
    /\ \A k \in Slots : phase[k] = "none"
    /\ Cleanup
    /\ UNCHANGED <<run, epoch, starts, stopPc, stopping, sawStop, passed,
                   cut, callMsg, pc, slot, hgen, epochOf, known, halted, copy,
                   told, read, misdirect>>

(* ---- START and STOP                                                     *)

(* CLAIM-START: an idle run with every call free.                          *)
Start ==
    /\ run = "idle"
    /\ stopPc = "none"
    /\ starts < MaxStarts
    /\ \A k \in Slots : call[k] = "free"
    /\ run' = "starting"
    /\ UNCHANGED <<epoch, starts, stopPc, stopping, left, sawStop, passed,
                   cut, io, ioTo, slotVars, sockVars>>

(* SET-UP, CLEANUP registered on the task and the task activated.         *)
Launch ==
    /\ run = "starting"
    /\ run' = "running"
    /\ epoch' = epoch + 1
    /\ starts' = starts + 1
    /\ stopping' = FALSE
    /\ left' = FALSE
    /\ sawStop' = FALSE
    /\ passed' = FALSE
    /\ io' = "serve"
    /\ UNCHANGED <<stopPc, cut, ioTo, slotVars, sockVars>>

StopClaim ==
    /\ run = "running"
    /\ stopPc = "none"
    /\ stopping' = TRUE
    /\ stopPc' = "left"
    /\ UNCHANGED <<run, epoch, starts, left, sawStop, passed, cut, io, ioTo,
                   slotVars, sockVars>>

Deadline ==
    /\ stopPc \in {"left", "kill", "given"}
    /\ ~passed
    /\ passed' = TRUE
    /\ cut' = cut \cup {epoch}
    /\ UNCHANGED <<run, epoch, starts, stopPc, stopping, left, sawStop, io,
                   ioTo, slotVars, sockVars>>

AwaitLeft ==
    /\ stopPc = "left"
    /\ left \/ passed
    /\ stopPc' = "kill"
    /\ UNCHANGED <<run, epoch, starts, stopping, left, sawStop, passed, cut,
                   io, ioTo, slotVars, sockVars>>

(* TASK:KILL: a task not yet left leaves through CLEANUP at its next       *)
(* pause, which no LOCK hold contains.                                     *)
Kill ==
    /\ stopPc = "kill"
    /\ io /= "wake"
    /\ stopPc' = "given"
    /\ IF io /= "off"
       THEN Cleanup
       ELSE UNCHANGED <<left, io, ioTo, phase, gen, owner, deliv, call,
                        runner, retired, hint>>
    /\ UNCHANGED <<run, epoch, starts, stopping, sawStop, passed, cut,
                   callMsg, pc, slot, hgen, epochOf, known, halted, copy, told,
                   read, misdirect>>

(* AWAIT-GIVEN, then STOPPED: each call still queued dropped.              *)
Stopped ==
    /\ stopPc = "given"
    /\ \A k \in Slots : phase[k] /= "reserved"
    /\ passed \/ \A k \in Slots : call[k] = "free"
    /\ Vacate({k \in Slots : call[k] = "queued"})
    /\ stopping' = FALSE
    /\ run' = "idle"
    /\ stopPc' = "none"
    /\ UNCHANGED <<epoch, starts, left, sawStop, passed, cut, io, ioTo,
                   callMsg, pc, slot, hgen, epochOf, known, hint, halted,
                   copy, told, read, misdirect>>

(* Every run done and every task ended.                                    *)
Done ==
    /\ run = "idle"
    /\ stopPc = "none"
    /\ starts = MaxStarts
    /\ \A s \in Socks : pc[s] = "end"
    /\ UNCHANGED vars

Next ==
    \/ \E s \in Socks : Reserve(s) \/ SockStep(s) \/ Close(s)
    \/ \E s \in Halts : Halt(s)
    \/ \E k \in Slots : Read(k) \/ Finish(k) \/ PeerEnd(k) \/ GiveUp(k)
    \/ IoWake \/ Farewell \/ Leave
    \/ Start \/ Launch \/ StopClaim \/ Deadline \/ AwaitLeft \/ Kill
    \/ Stopped
    \/ Done

(* A socket's task, the I/O task's own steps, a closing socket's timer and *)
(* a claimed STOP or START go on. A connection's arrival, the peer, a      *)
(* sender, a halt and STOP's deadline do not.                              *)
Fairness ==
    /\ \A s \in Socks : WF_vars(SockStep(s))
    /\ \A k \in Slots : WF_vars(Finish(k)) /\ WF_vars(GiveUp(k))
    /\ WF_vars(IoWake) /\ WF_vars(Farewell) /\ WF_vars(Leave)
    /\ WF_vars(Launch) /\ WF_vars(AwaitLeft) /\ WF_vars(Kill)
    /\ WF_vars(Stopped)

Spec == Init /\ [][Next]_vars /\ Fairness

-----------------------------------------------------------------------------
(* Properties *)

TypeOK ==
    /\ run \in {"idle", "starting", "running"}
    /\ stopPc \in {"none", "left", "kill", "given"}
    /\ io \in {"off", "serve", "wake"}
    /\ phase \in [Slots -> {"none", "reserved", "open", "closing", "closed"}]
    /\ deliv \in [Slots -> {"free", "opening", "taking", "closing"}]
    /\ call \in [Slots -> {"free", "queued", "running"}]
    /\ runner \in [Slots -> BOOLEAN]
    /\ pc \in [Socks -> {"new", "reserved", "handler", "check", "wait", "call",
                          "end"}]
    /\ hint \in [Socks -> 0..1]
    /\ retired \in [Socks -> Nat]

(* The sockets whose call a task is running.                               *)
Calling(s) == {t \in Socks : pc[t] = "call" /\ copy[t][1] = s}

(* `opened` is a socket's first call, and its only `opened`.               *)
OpenedFirst ==
    \A s \in Socks :
        /\ told[s] /= <<>> => told[s][1] = Opened
        /\ \A i \in 2..Len(told[s]) : told[s][i] /= Opened

(* Messages are told in the order read, each once.                         *)
InOrder ==
    \A s \in Socks :
        \A i \in 2..Len(told[s]) : told[s][i] \in {i - 1, Closed}

(* A socket has at most one call running, `opened` alone.                  *)
OneAtATime == \A s \in Socks : Cardinality(Calling(s)) <= 1

(* `closed` is told at most once, last.                                    *)
ClosedLast ==
    \A s \in Socks :
        \A i \in 1..Len(told[s]) : told[s][i] = Closed => i = Len(told[s])

TellsClosed(s) == told[s] /= <<>> /\ told[s][Len(told[s])] = Closed

(* A socket retired untold is one whose STOP passed its deadline; its      *)
(* task, once ended, has dropped what it was told (Ends).                  *)
ClosedUnlessCut ==
    \A s \in Socks :
        known[s] /\ retired[s] > 0 /\ pc[s] /= "end"
            => TellsClosed(s) \/ epochOf[s] \in cut

(* A slot is retired once per socket, with none of its calls running.      *)
RetiredOnce ==
    \A s \in Socks :
        /\ retired[s] <= 1
        /\ retired[s] = 1 => Calling(s) = {}

(* A stale handle reaches no later socket: no send through it, and no      *)
(* socket task runs another socket's call.                                 *)
StaleNeverReaches ==
    /\ ~misdirect
    /\ \A t \in Socks : pc[t] = "call" => copy[t][1] = t

(* START is rejected while a call is out: a run holds only its own         *)
(* sockets.                                                                *)
StartWaitsForCalls ==
    run /= "idle" =>
        \A k \in Slots : phase[k] /= "none" => epochOf[owner[k]] = epoch

Live(s) == known[s] /\ gen[slot[s]] = hgen[s]

(* A socket whose phase is closed is told `closed`, unless its STOP passed *)
(* its deadline or its task was halted.                                    *)
ClosedTold ==
    \A s \in Socks :
        (Live(s) /\ phase[slot[s]] = "closed")
            ~> (TellsClosed(s) \/ epochOf[s] \in cut \/ halted[s])

(* No lost wake: a queued call is run, or its socket retired.              *)
NoLostWake ==
    \A s \in Socks :
        (Live(s) /\ call[slot[s]] = "queued")
            ~> (pc[s] = "call" \/ retired[s] > 0)

(* No wake goes to an ended task: a slot that holds a socket names only a  *)
(* task still running, and the I/O task's wake is the slot's runner's.     *)
NoWakeToEnded ==
    /\ \A k \in Slots :
          (phase[k] \notin {"none", "reserved"} /\ runner[k])
              => pc[owner[k]] \notin {"new", "end"}
    /\ io = "wake" => pc[ioTo] \notin {"new", "end"}

(* Every socket task ends once its socket is closed or retired, or WS's    *)
(* I/O task has left.                                                      *)
TaskEnds ==
    \A s \in Socks :
        (known[s] /\ (left \/ ~Live(s) \/ phase[slot[s]] = "closed"))
            ~> pc[s] = "end"
=============================================================================
