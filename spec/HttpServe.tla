------------------------------ MODULE HttpServe ------------------------------
(* The HTTP server of src/lib/net/http.f with a task per accepted          *)
(* connection: BIND, START and STOP on the main thread, the listener task, *)
(* one task per connection, and the clients. The run cell is idle, bound,  *)
(* starting, running or stopping. BIND moves idle to bound: it binds, or   *)
(* adopts the socket systemd passed, which is bound already, and serves    *)
(* nothing; STOP moves bound back to idle, closing the socket unless       *)
(* systemd passed it. START moves idle or bound to starting; from idle it  *)
(* binds or adopts as BIND does, from bound it serves the socket BIND      *)
(* holds. It opens the waker and activates the listener, which arms its    *)
(* polls; START goes running once it has, and rolls back to idle, its      *)
(* socket closed unless passed, when the bind or the listener's start      *)
(* fails.                                                                  *)
(*                                                                         *)
(* Beside it the server listens on a unix socket it binds itself, never    *)
(* one systemd passed: BIND and START open it in the step that opens the   *)
(* IPv4 one, and every step that closes the IPv4 one, or would but for a   *)
(* passed socket, closes it, dropping the connections pending on it. The   *)
(* listener arms an accept poll on each socket and waits on both at once,  *)
(* so one Accept step stands for either. A client connects to either       *)
(* socket while it is open. Without a passed socket the two open and close *)
(* together (UnixWithTcp), so a connection to the unix one takes the steps *)
(* of a TCP one, and clients connect over TCP only; with one, the unix     *)
(* socket's life differs and clients connect over either.                  *)
(*                                                                         *)
(* The listener waits on its accept poll and the waker. A pending          *)
(* connection is accepted in one step, ACCEPTED: the record made, a task   *)
(* made with HTTP's cleanup registered on it first, the record linked into *)
(* LIVE and the task activated. Nothing in ACCEPTED pauses, so the         *)
(* listener's halt falls before or after it. A thread-start failure gives  *)
(* back what was made, answers the connection 500 and closes it, and the   *)
(* listener goes on; a task never activated runs no cleanup. An accept     *)
(* short of descriptors gives up the listener's spare descriptor, accepts  *)
(* the connection with it, answers 500 and shuts the connection down,      *)
(* whose socket is the spare after; no record or task is made, and the     *)
(* listener goes on. Nothing waits for a descriptor. An accept that fails  *)
(* again once the spare is given up, or a spare not opened again, ends the *)
(* process, which closes every socket: it is left out, as are a broken     *)
(* accept, a failed accept or wake poll and a throw once the listener has  *)
(* armed its polls, each of which ends the process too. A pending          *)
(* connection the OS dropped itself, or one that aborted before accept     *)
(* took it, is gone as a dropped pending connection is: it is left out. On *)
(* the waker the listener drains it, then swaps ENDED to empty, and reaps  *)
(* each record it took: unlinks it from LIVE and joins its task, then      *)
(* frees the task and the record. JOIN waits on a semaphore, which a halt  *)
(* does not end, so a batch is reaped whole before the listener's next     *)
(* pause. It leaves at the top of its loop once the run is stopping, or at *)
(* a pause once halted, and closes the listening socket as it leaves,      *)
(* unless systemd passed it; the kernel drops what was still pending on    *)
(* one it closes. A passed socket stays open for good, so connections      *)
(* queue on it for the next START.                                         *)
(*                                                                         *)
(* A connection's task serves it for its whole life: idle (waiting for a   *)
(* request, kept alive or first), reading, handling, draining (reading the *)
(* body the handler left unread before its answer), lingering after an    *)
(* answer that closes, taken by the handler, and running the record's      *)
(* after once taken. Its body ends on a peer close, a deadline, a wait or  *)
(* a handler that throws, an answer that closes, the end of after, or a    *)
(* halt at any of these pauses. The body's finally closes the socket if a  *)
(* CAS of live from 1 to 0 wins; a take-over stores live 0 and the taker   *)
(* closes the socket itself, on its own time. HTTP's cleanup runs last on  *)
(* the record the run was given: it closes the socket if the live CAS      *)
(* wins, counts the task left, pushes the record on ENDED and wakes the    *)
(* waker. Then the thread ends. No halt is served before the body, but the *)
(* task's run may throw there, registering its thread; the cleanup runs    *)
(* all the same, and its CAS closes the socket the body never served.      *)
(*                                                                         *)
(* The body stores the record, then opens the task's queue inside its      *)
(* catch: an open that throws answers the connection 500 and ends the body *)
(* through its finally, which closes it. A wake posted to an open queue    *)
(* stays pending until a wait of the task takes it; one posted to a task   *)
(* whose queue is not open is dropped. A wait for a request (idle) reads   *)
(* STOPPING? first: once it is true the wait lingers, parked until bytes,  *)
(* a peer close or the linger's end, and takes a wake without leaving.     *)
(* Else, and in a wait for more of a request or of its unread body         *)
(* (reading, draining), which reads no STOPPING?, it parks until bytes, a  *)
(* peer close, its deadline or a wake, and a wake sends it back to the     *)
(* read. A handler's own waits may take the wake. An answer that reads     *)
(* STOPPING? true before its send closes the connection.                   *)
(*                                                                         *)
(* STOP moves running to stopping, wakes the waker and kills the listener  *)
(* (halts it and joins it), walks LIVE waking each record's task's queue   *)
(* and its park, reads the count of started tasks, and waits until every   *)
(* task has left or the bound passes; the kill count is the tasks not left *)
(* then. It walks LIVE again: kills each task, frees it, closes the        *)
(* socket if the live CAS wins, frees the record; then it releases the     *)
(* waker, empties ENDED, whose records the walk freed, and goes idle.      *)
(*                                                                         *)
(* Time is not modelled: a deadline and the bound may pass at any step. A  *)
(* handler may run for ever; a halted one reaches a pause. The hint a      *)
(* leaving task gives the stopper is left out: its wait re-checks the      *)
(* counts, and a lost hint would only make it wait to its bound. Bounds:   *)
(* Clients clients, each connecting at most Visits times, and Runs STARTs. *)
(* Passed: systemd passed the IPv4 listening socket, which neither BIND    *)
(* nor START binds and nothing closes.                                     *)
EXTENDS Integers, FiniteSets

CONSTANTS Clients, Runs, Visits, None, Passed

ASSUME Passed \in BOOLEAN

Reads == {"idle", "reading", "draining"}
Waits == Reads \cup {"lingering"}
Pauses == Waits \cup {"handling", "taken", "after"}
InBody == {"accepted", "serving", "leaving"}
Linked == InBody \cup {"ended"}

(* run, runs, fail: the run cell, the STARTs called, and whether this      *)
(* START failed. lis: the listener: none, started (activated, arming its   *)
(* polls), armed, listening (in its loop), left (its body). lstep: its     *)
(* place in the loop. lhalt: STOP halted it. bound: the IPv4 listening     *)
(* socket is open. ubound: the unix listening socket is open. wake: the    *)
(* waker is signalled. LIVE, ENDED: the lists. batch, reap: the records    *)
(* the listener swapped off ENDED, and the one it has joined and not yet   *)
(* freed. stop, cur: STOP's step and the record its walk is killing. snap: *)
(* the count of started tasks STOP read, -1 before. started, left, killed: *)
(* the counts. woke: the records whose task's queue STOP's walk has woken. *)
(* Per client c: conn, the record's state; serve, its serving state; live, *)
(* the cell; closes, joins, frees, recs: closes of its socket, joins and   *)
(* frees of its task, frees of its record; halt: STOP halted its task;     *)
(* took: no, held by a taker, or closed by it; starved: its task did not   *)
(* start; tdone: its thread ended; visits: its connects; via: the socket   *)
(* of its pending connect, tcp otherwise; queue: its task's queue is open; *)
(* pend: a wake is pending on it; wstep: a wait's step, its check to come  *)
(* (a wait for a request reads STOPPING? there), checked, parked, or       *)
(* lingering once STOPPING? read true.                                     *)
VARIABLES run, runs, fail, lis, lstep, lhalt, bound, ubound, wake,
          LIVE, ENDED, batch, reap, stop, cur, snap, started, left, killed,
          woke, conn, serve, live, closes, joins, frees, recs, halt, took,
          starved, tdone, visits, via, queue, pend, wstep

mainV == <<run, runs, fail>>
lisV == <<lis, lstep, lhalt, bound, ubound, wake>>
listV == <<LIVE, ENDED, batch, reap>>
stopV == <<stop, cur, snap, started, left, killed, woke>>
qV == <<queue, pend, wstep>>
connV == <<conn, serve, live, closes, joins, frees, recs, halt, took,
           starved, tdone, visits, via, qV>>
vars == <<mainV, lisV, listV, stopV, connV>>

Init ==
    /\ run = "idle"
    /\ runs = 0
    /\ fail = FALSE
    /\ lis = "none"
    /\ lstep = "top"
    /\ lhalt = FALSE
    /\ bound = Passed
    /\ ubound = FALSE
    /\ wake = FALSE
    /\ LIVE = {}
    /\ ENDED = {}
    /\ batch = {}
    /\ reap = None
    /\ stop = "none"
    /\ cur = None
    /\ snap = -1
    /\ started = 0
    /\ left = 0
    /\ killed = 0
    /\ woke = {}
    /\ conn = [c \in Clients |-> "none"]
    /\ serve = [c \in Clients |-> "idle"]
    /\ live = [c \in Clients |-> 0]
    /\ closes = [c \in Clients |-> 0]
    /\ joins = [c \in Clients |-> 0]
    /\ frees = [c \in Clients |-> 0]
    /\ recs = [c \in Clients |-> 0]
    /\ halt = [c \in Clients |-> FALSE]
    /\ took = [c \in Clients |-> "no"]
    /\ starved = [c \in Clients |-> FALSE]
    /\ tdone = [c \in Clients |-> FALSE]
    /\ visits = [c \in Clients |-> 0]
    /\ via = [c \in Clients |-> "tcp"]
    /\ queue = [c \in Clients |-> FALSE]
    /\ pend = [c \in Clients |-> FALSE]
    /\ wstep = [c \in Clients |-> "check"]

(* The kernel drops every pending connection when the listening sockets   *)
(* close; a passed one stays open. via is read only while a connection is  *)
(* pending, so it goes back to tcp once one stops pending.                 *)
Dropped(c) == conn[c] = "pending" /\ (~Passed \/ via[c] = "unix")

DropPending ==
    /\ conn' = [c \in Clients |-> IF Dropped(c) THEN "none" ELSE conn[c]]
    /\ via' = [c \in Clients |-> IF Dropped(c) THEN "tcp" ELSE via[c]]

(* The sockets a client connects to.                                       *)
Sockets == IF Passed THEN {"tcp", "unix"} ELSE {"tcp"}

(* ---- START                                                              *)

(* A START from bound whose config names another address, or a port        *)
(* neither 0 nor the bound one, is rejected: its claim and its move back   *)
(* to bound are one step, a stutter no action need show.                   *)
StartCall ==
    /\ run \in {"idle", "bound"}
    /\ runs < Runs
    /\ run' = "starting"
    /\ runs' = runs + 1
    /\ fail' = FALSE
    /\ started' = 0
    /\ left' = 0
    /\ killed' = 0
    /\ UNCHANGED <<lisV, listV, stop, cur, snap, woke, connV>>

(* The bind or adoption, the waker's open or the listener's thread start   *)
(* throws. START closes the socket BIND or START bound unless systemd      *)
(* passed it; Bind stands for START's own bind, so from idle none is open  *)
(* here.                                                                   *)
BindFails ==
    /\ run = "starting"
    /\ lis = "none"
    /\ run' = "idle"
    /\ fail' = TRUE
    /\ bound' = Passed
    /\ ubound' = FALSE
    /\ DropPending
    /\ UNCHANGED <<runs, lis, lstep, lhalt, wake, listV, stopV,
                   serve, live, closes, joins, frees, recs, halt, took,
                   starved, tdone, visits, qV>>

Bind ==
    /\ run = "starting"
    /\ lis = "none"
    /\ bound' = TRUE
    /\ ubound' = TRUE
    /\ wake' = FALSE
    /\ lis' = "started"
    /\ lstep' = "top"
    /\ lhalt' = FALSE
    /\ UNCHANGED <<mainV, listV, stopV, connV>>

Arm ==
    /\ lis = "started"
    /\ lis' = "armed"
    /\ UNCHANGED <<mainV, lstep, lhalt, bound, ubound, wake, listV, stopV,
                   connV>>

ArmFails ==
    /\ lis = "started"
    /\ lis' = "left"
    /\ fail' = TRUE
    /\ UNCHANGED <<run, runs, lstep, lhalt, bound, ubound, wake, listV, stopV,
                   connV>>

Started ==
    /\ run = "starting"
    /\ lis \in {"armed", "listening"}
    /\ run' = "running"
    /\ UNCHANGED <<runs, fail, lisV, listV, stopV, connV>>

(* START joins the listener that failed, closes the listening socket       *)
(* unless systemd passed it, and releases the waker.                       *)
Rollback ==
    /\ run = "starting"
    /\ lis = "left"
    /\ run' = "idle"
    /\ lis' = "none"
    /\ bound' = Passed
    /\ ubound' = FALSE
    /\ wake' = FALSE
    /\ DropPending
    /\ UNCHANGED <<runs, fail, lstep, lhalt, listV, stopV,
                   serve, live, closes, joins, frees, recs, halt, took,
                   starved, tdone, visits, qV>>

(* ---- BIND                                                               *)

(* BIND's claim of the run, its bind or adoption and its move to bound are *)
(* one step: no other actor reads the run but whether it is stopping, and  *)
(* a BIND that fails leaves the run idle and no socket open, as before it. *)
(* A BIND of a run not idle is rejected and changes nothing. BIND needs a  *)
(* START left to call, so none follows the last START; a BIND and its STOP *)
(* may repeat before any START.                                            *)
BindCall ==
    /\ run = "idle"
    /\ runs < Runs
    /\ run' = "bound"
    /\ bound' = TRUE
    /\ ubound' = TRUE
    /\ UNCHANGED <<runs, fail, lis, lstep, lhalt, wake, listV, stopV, connV>>

(* STOP of a run BIND holds: no listener, waker or task was made, so it    *)
(* closes the socket unless systemd passed it and goes idle. Its claim of  *)
(* the run as stopping is in the same step: nothing that reads stopping    *)
(* runs then.                                                              *)
StopBound ==
    /\ run = "bound"
    /\ run' = "idle"
    /\ bound' = Passed
    /\ ubound' = FALSE
    /\ DropPending
    /\ UNCHANGED <<runs, fail, lis, lstep, lhalt, wake, listV, stopV,
                   serve, live, closes, joins, frees, recs, halt, took,
                   starved, tdone, visits, qV>>

(* ---- STOP                                                               *)

StopCall ==
    /\ run = "running"
    /\ run' = "stopping"
    /\ stop' = "kill"
    /\ UNCHANGED <<runs, fail, lisV, listV, cur, snap, started, left, killed,
                   woke, connV>>

(* AIO:WAKE, then TASK:KILL's halt.                                        *)
StopKill ==
    /\ stop = "kill"
    /\ wake' = TRUE
    /\ lhalt' = TRUE
    /\ stop' = "join"
    /\ UNCHANGED <<mainV, lis, lstep, bound, ubound, listV, cur, snap,
                   started, left, killed, woke, connV>>

(* TASK:KILL's join returns once the listener has left; STOP walks LIVE    *)
(* and reads the count of started tasks only then.                         *)
StopJoin ==
    /\ stop = "join"
    /\ lis = "left"
    /\ lis' = "none"
    /\ lhalt' = FALSE
    /\ stop' = "wake"
    /\ UNCHANGED <<mainV, lstep, bound, ubound, wake, listV, cur, snap,
                   started, left, killed, woke, connV>>

(* A wake on a queue not open is dropped; one on an open queue is kept     *)
(* until a wait of the task takes it.                                      *)
StopWake(r) ==
    /\ stop = "wake"
    /\ r \in LIVE \ woke
    /\ pend' = [pend EXCEPT ![r] = @ \/ queue[r]]
    /\ woke' = woke \cup {r}
    /\ UNCHANGED <<mainV, lisV, listV, stop, cur, snap, started, left, killed,
                   conn, serve, live, closes, joins, frees, recs, halt, took,
                   starved, tdone, visits, via, queue, wstep>>

StopWoken ==
    /\ stop = "wake"
    /\ LIVE \subseteq woke
    /\ stop' = "count"
    /\ snap' = started
    /\ UNCHANGED <<mainV, lisV, listV, cur, started, left, killed, woke,
                   connV>>

Count ==
    /\ killed' = snap + 1 - left
    /\ stop' = "walk"
    /\ UNCHANGED <<mainV, lisV, listV, cur, snap, started, left, woke,
                   connV>>

AllLeft ==
    /\ stop = "count"
    /\ left = snap + 1
    /\ Count

BoundPassed ==
    /\ stop = "count"
    /\ Count

(* TASK:KILL halts a task that has not ended, then joins it.               *)
StopHalt(r) ==
    /\ stop = "walk"
    /\ cur = None
    /\ r \in LIVE
    /\ cur' = r
    /\ halt' = [halt EXCEPT ![r] = TRUE]
    /\ UNCHANGED <<mainV, lisV, listV, stop, snap, started, left, killed,
                   woke, conn, serve, live, closes, joins, frees, recs, took,
                   starved, tdone, visits, via, qV>>

StopReap ==
    /\ stop = "walk"
    /\ cur # None
    /\ tdone[cur]
    /\ joins' = [joins EXCEPT ![cur] = @ + 1]
    /\ frees' = [frees EXCEPT ![cur] = @ + 1]
    /\ live' = [live EXCEPT ![cur] = 0]
    /\ closes' = [closes EXCEPT ![cur] = IF live[cur] = 1 THEN @ + 1 ELSE @]
    /\ recs' = [recs EXCEPT ![cur] = @ + 1]
    /\ conn' = [conn EXCEPT ![cur] = "reaped"]
    /\ LIVE' = LIVE \ {cur}
    /\ cur' = None
    /\ UNCHANGED <<mainV, lisV, ENDED, batch, reap, stop, snap, started, left,
                   killed, woke, serve, halt, took, starved, tdone, visits,
                   via, qV>>

StopRelease ==
    /\ stop = "walk"
    /\ cur = None
    /\ LIVE = {}
    /\ wake' = FALSE
    /\ ENDED' = {}
    /\ stop' = "none"
    /\ snap' = -1
    /\ woke' = {}
    /\ run' = "idle"
    /\ UNCHANGED <<runs, fail, lis, lstep, lhalt, bound, ubound, batch, reap,
                   LIVE, cur, started, left, killed, connV>>

(* ---- The listener                                                       *)

Listen ==
    /\ lis = "armed"
    /\ lis' = "listening"
    /\ lstep' = "top"
    /\ UNCHANGED <<mainV, lhalt, bound, ubound, wake, listV, stopV, connV>>

Top ==
    /\ lis = "listening"
    /\ lstep = "top"
    /\ run # "stopping"
    /\ lstep' = "wait"
    /\ UNCHANGED <<mainV, lis, lhalt, bound, ubound, wake, listV, stopV,
                   connV>>

Leave ==
    /\ lis = "listening"
    /\ \/ lstep = "top" /\ run = "stopping"
       \/ lhalt /\ lstep = "wait"
    /\ lis' = "left"
    /\ lstep' = "top"
    /\ bound' = Passed
    /\ ubound' = FALSE
    /\ left' = left + 1
    /\ DropPending
    /\ UNCHANGED <<mainV, lhalt, wake, listV, stop, cur, snap, started,
                   killed, woke, serve, live, closes, joins, frees, recs,
                   halt, took, starved, tdone, visits, qV>>

Accept(c) ==
    /\ lis = "listening"
    /\ lstep = "wait"
    /\ conn[c] = "pending"
    /\ conn' = [conn EXCEPT ![c] = "accepted"]
    /\ live' = [live EXCEPT ![c] = 1]
    /\ LIVE' = LIVE \cup {c}
    /\ started' = started + 1
    /\ lstep' = "top"
    /\ via' = [via EXCEPT ![c] = "tcp"]
    /\ UNCHANGED <<mainV, lis, lhalt, bound, ubound, wake, ENDED, batch, reap,
                   stop, cur, snap, left, killed, woke, serve, closes, joins,
                   frees, recs, halt, took, starved, tdone, visits, qV>>

(* A throw from the record's allocation, TASK:NEW or the thread start:     *)
(* the connection is answered 500 and closed                               *)
(* (ACCEPTED src/lib/net/http.f:928).                                      *)
Starved(c) ==
    /\ lis = "listening"
    /\ lstep = "wait"
    /\ conn[c] = "pending"
    /\ conn' = [conn EXCEPT ![c] = "reaped"]
    /\ closes' = [closes EXCEPT ![c] = @ + 1]
    /\ frees' = [frees EXCEPT ![c] = @ + 1]
    /\ recs' = [recs EXCEPT ![c] = @ + 1]
    /\ starved' = [starved EXCEPT ![c] = TRUE]
    /\ lstep' = "top"
    /\ via' = [via EXCEPT ![c] = "tcp"]
    /\ UNCHANGED <<mainV, lis, lhalt, bound, ubound, wake, listV, stopV,
                   serve, live, joins, halt, took, tdone, visits, qV>>

(* An accept short of descriptors with the spare held: the connection is   *)
(* accepted on the spare's descriptor, answered 500 and shut down, its     *)
(* socket kept as the spare, so it stops pending with no record or task    *)
(* (STARVED src/lib/net/http.f:996, SHED src/lib/net/http.f:961).          *)
Shed(c) ==
    /\ lis = "listening"
    /\ lstep = "wait"
    /\ conn[c] = "pending"
    /\ conn' = [conn EXCEPT ![c] = "none"]
    /\ lstep' = "top"
    /\ via' = [via EXCEPT ![c] = "tcp"]
    /\ UNCHANGED <<mainV, lis, lhalt, bound, ubound, wake, listV, stopV, serve,
                   live, closes, joins, frees, recs, halt, took, starved,
                   tdone, visits, qV>>

Woken ==
    /\ lis = "listening"
    /\ lstep = "wait"
    /\ wake
    /\ lstep' = "woken"
    /\ UNCHANGED <<mainV, lis, lhalt, bound, ubound, wake, listV, stopV,
                   connV>>

Drain ==
    /\ lstep = "woken"
    /\ wake' = FALSE
    /\ lstep' = "drained"
    /\ UNCHANGED <<mainV, lis, lhalt, bound, ubound, listV, stopV, connV>>

Swap ==
    /\ lstep = "drained"
    /\ batch' = ENDED
    /\ ENDED' = {}
    /\ lstep' = "reaping"
    /\ UNCHANGED <<mainV, lis, lhalt, bound, ubound, wake, LIVE, reap, stopV,
                   connV>>

Join(r) ==
    /\ lstep = "reaping"
    /\ reap = None
    /\ r \in batch
    /\ tdone[r]
    /\ LIVE' = LIVE \ {r}
    /\ joins' = [joins EXCEPT ![r] = @ + 1]
    /\ reap' = r
    /\ UNCHANGED <<mainV, lisV, ENDED, batch, stopV, conn, serve, live,
                   closes, frees, recs, halt, took, starved, tdone, visits,
                   via, qV>>

Free ==
    /\ lstep = "reaping"
    /\ reap # None
    /\ frees' = [frees EXCEPT ![reap] = @ + 1]
    /\ recs' = [recs EXCEPT ![reap] = @ + 1]
    /\ conn' = [conn EXCEPT ![reap] = "reaped"]
    /\ batch' = batch \ {reap}
    /\ reap' = None
    /\ UNCHANGED <<mainV, lisV, LIVE, ENDED, stopV, serve, live, closes,
                   joins, halt, took, starved, tdone, visits, via, qV>>

Reaped ==
    /\ lstep = "reaping"
    /\ reap = None
    /\ batch = {}
    /\ lstep' = "top"
    /\ UNCHANGED <<mainV, lis, lhalt, bound, ubound, wake, listV, stopV,
                   connV>>

(* ---- A client                                                           *)

Connect(c) ==
    /\ \E v \in Sockets :
        /\ IF v = "tcp" THEN bound ELSE ubound
        /\ via' = [via EXCEPT ![c] = v]
    /\ visits[c] < Visits
    /\ \/ conn[c] = "none"
       \/ conn[c] = "reaped" /\ closes[c] = 1
    /\ conn' = [conn EXCEPT ![c] = "pending"]
    /\ visits' = [visits EXCEPT ![c] = @ + 1]
    /\ serve' = [serve EXCEPT ![c] = "idle"]
    /\ live' = [live EXCEPT ![c] = 0]
    /\ closes' = [closes EXCEPT ![c] = 0]
    /\ joins' = [joins EXCEPT ![c] = 0]
    /\ frees' = [frees EXCEPT ![c] = 0]
    /\ recs' = [recs EXCEPT ![c] = 0]
    /\ halt' = [halt EXCEPT ![c] = FALSE]
    /\ took' = [took EXCEPT ![c] = "no"]
    /\ starved' = [starved EXCEPT ![c] = FALSE]
    /\ tdone' = [tdone EXCEPT ![c] = FALSE]
    /\ queue' = [queue EXCEPT ![c] = FALSE]
    /\ pend' = [pend EXCEPT ![c] = FALSE]
    /\ wstep' = [wstep EXCEPT ![c] = "check"]
    /\ UNCHANGED <<mainV, lisV, listV, stopV>>

(* The taker closes a socket it took.                                      *)
TakerCloses(c) ==
    /\ took[c] = "held"
    /\ took' = [took EXCEPT ![c] = "closed"]
    /\ closes' = [closes EXCEPT ![c] = @ + 1]
    /\ UNCHANGED <<mainV, lisV, listV, stopV, conn, serve, live, joins,
                   frees, recs, halt, starved, tdone, visits, via, qV>>

(* ---- A connection's task                                                *)

Serving(c, s) ==
    /\ conn[c] = "serving"
    /\ serve[c] \in s

(* A wait for a request or for more of one pauses only once parked or      *)
(* lingering.                                                              *)
Paused(c) == serve[c] \in Reads => wstep[c] \in {"parked", "linger"}

(* Every move starts a wait afresh, at its check.                          *)
Moves(c, s) ==
    /\ serve' = [serve EXCEPT ![c] = s]
    /\ wstep' = [wstep EXCEPT ![c] = "check"]
    /\ UNCHANGED <<mainV, lisV, listV, stopV, conn, live, closes, joins,
                   frees, recs, halt, took, starved, tdone, visits, via, queue,
                   pend>>

Step(c, w) ==
    /\ wstep' = [wstep EXCEPT ![c] = w]
    /\ UNCHANGED <<mainV, lisV, listV, stopV, conn, serve, live, closes,
                   joins, frees, recs, halt, took, starved, tdone, visits, via,
                   queue>>

(* The body's finally closes the socket if the CAS of live wins.           *)
Finally(c) ==
    /\ conn' = [conn EXCEPT ![c] = "leaving"]
    /\ live' = [live EXCEPT ![c] = 0]
    /\ closes' = [closes EXCEPT ![c] = IF live[c] = 1 THEN @ + 1 ELSE @]

(* The body has ended through its finally. serve goes back to idle, which  *)
(* only a serving record reads.                                            *)
End(c) ==
    /\ Finally(c)
    /\ serve' = [serve EXCEPT ![c] = "idle"]
    /\ wstep' = [wstep EXCEPT ![c] = "check"]
    /\ UNCHANGED <<mainV, lisV, listV, stopV, joins, frees, recs,
                   halt, took, starved, tdone, visits, via, queue, pend>>

(* The body stores the record and opens the task's queue before its first  *)
(* STOPPING? read. No halt is served before the body.                      *)
Begin(c) ==
    /\ conn[c] = "accepted"
    /\ conn' = [conn EXCEPT ![c] = "serving"]
    /\ serve' = [serve EXCEPT ![c] = "idle"]
    /\ queue' = [queue EXCEPT ![c] = TRUE]
    /\ wstep' = [wstep EXCEPT ![c] = "check"]
    /\ UNCHANGED <<mainV, lisV, listV, stopV, live, closes, joins, frees,
                   recs, halt, took, starved, tdone, visits, via, pend>>

(* The body stores the record and its queue's open throws, short of a      *)
(* descriptor: the catch answers 500 and reports it                        *)
(* (SERVE-QUEUED src/lib/net/http.f:751), and the finally closes the       *)
(* connection.                                                             *)
QueueFails(c) ==
    /\ conn[c] = "accepted"
    /\ Finally(c)
    /\ UNCHANGED <<mainV, lisV, listV, stopV, serve, joins, frees, recs,
                   halt, took, starved, tdone, visits, via, qV>>

(* The task's run throws before the body, registering its thread: no       *)
(* finally runs, and the socket stays open for the cleanup.                *)
RunThrows(c) ==
    /\ conn[c] = "accepted"
    /\ conn' = [conn EXCEPT ![c] = "leaving"]
    /\ UNCHANGED <<mainV, lisV, listV, stopV, serve, live, closes, joins,
                   frees, recs, halt, took, starved, tdone, visits, via, qV>>

(* A wait for a request reads STOPPING? first, and true parks it to linger *)
(* for the request's first byte; the task may be descheduled between a     *)
(* false read, or a wait for more of a request, and its park.              *)
Check(c) ==
    /\ Serving(c, Reads)
    /\ wstep[c] = "check"
    /\ Step(c, IF run = "stopping" /\ serve[c] = "idle"
                THEN "linger" ELSE "read")
    /\ UNCHANGED pend

Park(c) ==
    /\ Serving(c, Reads)
    /\ wstep[c] = "read"
    /\ Step(c, "parked")
    /\ UNCHANGED pend

(* A wake ends the wait, which starts again at its check; a lingering one  *)
(* waits on.                                                               *)
Rouse(c) ==
    /\ Serving(c, Reads)
    /\ wstep[c] \in {"parked", "linger"}
    /\ pend[c]
    /\ pend' = [pend EXCEPT ![c] = FALSE]
    /\ Step(c, IF wstep[c] = "linger" THEN "linger" ELSE "check")

(* A handler's own AIO wait takes the wake.                                *)
TakeWake(c) ==
    /\ Serving(c, {"handling"})
    /\ pend[c]
    /\ pend' = [pend EXCEPT ![c] = FALSE]
    /\ UNCHANGED <<mainV, lisV, listV, stopV, conn, serve, live, closes,
                   joins, frees, recs, halt, took, starved, tdone, visits, via,
                   queue, wstep>>

(* Where an answer sends a connection: keep-open waits for the next       *)
(* request; answered lingers, then closes. An answer that reads STOPPING? *)
(* true is never keep-open (STOPPING? src/lib/net/http.f:598 in DRAINED). *)
Answered == IF run = "stopping" THEN {"lingering"} ELSE {"idle", "lingering"}

(* Bytes begin a request, complete the one being read, or complete the    *)
(* body being drained, whose answer then goes                             *)
(* (DRAIN-READ src/lib/net/http.f:560; ANSWER's                           *)
(* DRAINED src/lib/net/http.f:612).                                       *)
Bytes(c) ==
    /\ Serving(c, Reads)
    /\ wstep[c] \in {"parked", "linger"}
    /\ IF serve[c] = "draining"
          THEN \E s \in Answered : Moves(c, s)
          ELSE Moves(c, IF serve[c] = "idle" THEN "reading" ELSE "handling")

PeerCloses(c) ==
    /\ Serving(c, Waits)
    /\ Paused(c)
    /\ End(c)

(* The idle time, the head or body deadline, the end of a wait's linger    *)
(* for a request, or the end of the linger after an answer.                *)
Deadline(c) ==
    /\ Serving(c, Waits)
    /\ Paused(c)
    /\ End(c)

(* A wait for a request throws as it arms or polls, for want of memory:    *)
(* the body ends with no answer. A drain's throw is DrainEnds.             *)
WaitThrows(c) ==
    /\ Serving(c, {"idle", "reading"})
    /\ wstep[c] # "check"
    /\ End(c)

(* The handler returns: its answer goes, or first the body it left unread *)
(* is drained (DRAIN src/lib/net/http.f:588, which ANSWER calls through   *)
(* DRAINED src/lib/net/http.f:612). An answer in pieces began inside the  *)
(* handler, after a drain there (FIRST-SEND src/lib/net/http.f:1875), and *)
(* ends here. A head the server rejects is a handler that returns at      *)
(* once: a declared length past the cap is drained before its 413         *)
(* (SERVE-ONE-RUN's DRAIN src/lib/net/http.f:659), then the connection    *)
(* closes (REJECT src/lib/net/http.f:531), an end Bytes and DrainEnds     *)
(* allow.                                                                 *)
Returns(c) ==
    /\ Serving(c, {"handling"})
    /\ \E s \in Answered \cup {"draining"} : Moves(c, s)

(* A drain that ends short of the whole body, at its deadline, a peer's   *)
(* close, a body past the cap or a throw in its read or its wait, sends   *)
(* the answer, which closes (DRAIN-CAUGHT src/lib/net/http.f:579;         *)
(* DRAINED's short src/lib/net/http.f:599). One whose send fails ends the *)
(* body as Deadline or PeerCloses does.                                   *)
DrainEnds(c) ==
    /\ Serving(c, {"draining"})
    /\ wstep[c] # "check"
    /\ Moves(c, "lingering")

(* The handler throws, or its answer in pieces is cut: its head is sent   *)
(* and a send failed, or it fell short of the length it stated, so no     *)
(* other answer follows (CUT src/lib/net/http.f:194).                     *)
Throws(c) ==
    /\ Serving(c, {"handling"})
    /\ End(c)

TakeOver(c) ==
    /\ Serving(c, {"handling"})
    /\ serve' = [serve EXCEPT ![c] = "taken"]
    /\ live' = [live EXCEPT ![c] = 0]
    /\ took' = [took EXCEPT ![c] = "held"]
    /\ UNCHANGED <<mainV, lisV, listV, stopV, conn, closes, joins, frees,
                   recs, halt, starved, tdone, visits, via, qV>>

(* The handler returns with the connection taken: the record's after runs  *)
(* if one is set.                                                          *)
TakenReturns(c) ==
    /\ Serving(c, {"taken"})
    /\ \/ Moves(c, "after")
       \/ End(c)

AfterEnds(c) ==
    /\ Serving(c, {"after"})
    /\ End(c)

Halted(c) ==
    /\ Serving(c, Pauses)
    /\ Paused(c)
    /\ halt[c]
    /\ End(c)

(* HTTP's cleanup, the last to run, on the record the run was given.      *)
Cleanup(c) ==
    /\ conn[c] = "leaving"
    /\ live' = [live EXCEPT ![c] = 0]
    /\ closes' = [closes EXCEPT ![c] = IF live[c] = 1 THEN @ + 1 ELSE @]
    /\ left' = left + 1
    /\ conn' = [conn EXCEPT ![c] = "ended"]
    /\ ENDED' = ENDED \cup {c}
    /\ wake' = TRUE
    /\ UNCHANGED <<mainV, lis, lstep, lhalt, bound, ubound, LIVE, batch, reap,
                   stop, cur, snap, started, killed, woke, serve, joins,
                   frees, recs, halt, took, starved, tdone, visits, via, qV>>

Exit(c) ==
    /\ conn[c] = "ended"
    /\ ~tdone[c]
    /\ tdone' = [tdone EXCEPT ![c] = TRUE]
    /\ UNCHANGED <<mainV, lisV, listV, stopV, conn, serve, live, closes,
                   joins, frees, recs, halt, took, starved, visits, via, qV>>

(* Every START has been called and the last STOP returned.                 *)
Rest ==
    /\ run = "idle"
    /\ runs = Runs
    /\ UNCHANGED vars

Main ==
    \/ BindCall \/ StopBound
    \/ StartCall \/ BindFails \/ Bind \/ Started \/ Rollback
    \/ StopCall \/ StopKill \/ StopJoin
    \/ \E r \in Clients : StopWake(r)
    \/ StopWoken \/ AllLeft \/ BoundPassed
    \/ \E r \in Clients : StopHalt(r)
    \/ StopReap \/ StopRelease

Listener ==
    \/ Arm \/ ArmFails \/ Listen \/ Top \/ Leave
    \/ \E c \in Clients : Accept(c) \/ Starved(c) \/ Shed(c)
    \/ Woken \/ Drain \/ Swap
    \/ \E r \in Clients : Join(r)
    \/ Free \/ Reaped

Task(c) ==
    \/ Begin(c) \/ QueueFails(c) \/ RunThrows(c) \/ Check(c) \/ Park(c)
    \/ Rouse(c) \/ TakeWake(c) \/ Bytes(c) \/ PeerCloses(c)
    \/ Deadline(c) \/ WaitThrows(c) \/ Returns(c) \/ DrainEnds(c)
    \/ Throws(c)
    \/ TakeOver(c) \/ TakenReturns(c) \/ AfterEnds(c) \/ Halted(c)
    \/ Cleanup(c) \/ Exit(c)

Next ==
    \/ Main \/ Listener
    \/ \E c \in Clients : Task(c) \/ Connect(c) \/ TakerCloses(c)
    \/ Rest

(* The code runs and time passes: START's and STOP's steps once called,    *)
(* the listener's, a task's own steps, a wait's deadline, a halted task's  *)
(* unwinding and a taker's close are weakly fair. The callers of BIND,     *)
(* START and STOP, the clients, the handlers and failures are not.         *)
Fair ==
    /\ WF_vars(Bind) /\ WF_vars(Started) /\ WF_vars(Rollback)
    /\ WF_vars(StopKill) /\ WF_vars(StopJoin)
    /\ WF_vars(\E r \in Clients : StopWake(r)) /\ WF_vars(StopWoken)
    /\ WF_vars(AllLeft)
    /\ WF_vars(BoundPassed) /\ WF_vars(\E r \in Clients : StopHalt(r))
    /\ WF_vars(StopReap) /\ WF_vars(StopRelease)
    /\ WF_vars(Arm) /\ WF_vars(Listen) /\ WF_vars(Top) /\ WF_vars(Leave)
    /\ WF_vars(\E c \in Clients : Accept(c) \/ Starved(c) \/ Shed(c))
    /\ WF_vars(Woken) /\ WF_vars(Drain)
    /\ WF_vars(Swap) /\ WF_vars(\E r \in Clients : Join(r))
    /\ WF_vars(Free) /\ WF_vars(Reaped)
    /\ \A c \in Clients :
        /\ WF_vars(Begin(c))
        /\ WF_vars(Check(c)) /\ WF_vars(Park(c)) /\ WF_vars(Rouse(c))
        /\ WF_vars(Deadline(c)) /\ WF_vars(Halted(c))
        /\ WF_vars(Cleanup(c)) /\ WF_vars(Exit(c))
        /\ WF_vars(TakerCloses(c))

Spec == Init /\ [][Next]_vars /\ Fair

TypeOK ==
    /\ run \in {"idle", "bound", "starting", "running", "stopping"}
    /\ runs \in 0..Runs
    /\ fail \in BOOLEAN
    /\ lis \in {"none", "started", "armed", "listening", "left"}
    /\ lstep \in {"top", "wait", "woken", "drained", "reaping"}
    /\ lhalt \in BOOLEAN
    /\ bound \in BOOLEAN
    /\ ubound \in BOOLEAN
    /\ wake \in BOOLEAN
    /\ LIVE \subseteq Clients
    /\ ENDED \subseteq Clients
    /\ batch \subseteq Clients
    /\ reap \in Clients \cup {None}
    /\ stop \in {"none", "kill", "join", "wake", "count", "walk"}
    /\ cur \in Clients \cup {None}
    /\ snap \in -1..(Cardinality(Clients) * Visits)
    /\ started \in 0..(Cardinality(Clients) * Visits)
    /\ left \in 0..(Cardinality(Clients) * Visits + 1)
    /\ killed \in Int
    /\ woke \subseteq Clients
    /\ conn \in [Clients -> {"none", "pending"} \cup Linked \cup {"reaped"}]
    /\ serve \in [Clients -> Pauses]
    /\ live \in [Clients -> {0, 1}]
    /\ closes \in [Clients -> 0..2]
    /\ joins \in [Clients -> 0..2]
    /\ frees \in [Clients -> 0..2]
    /\ recs \in [Clients -> 0..2]
    /\ halt \in [Clients -> BOOLEAN]
    /\ took \in [Clients -> {"no", "held", "closed"}]
    /\ starved \in [Clients -> BOOLEAN]
    /\ tdone \in [Clients -> BOOLEAN]
    /\ visits \in [Clients -> 0..Visits]
    /\ via \in [Clients -> {"tcp", "unix"}]
    /\ queue \in [Clients -> BOOLEAN]
    /\ pend \in [Clients -> BOOLEAN]
    /\ wstep \in [Clients -> {"check", "read", "parked", "linger"}]

(* Each socket is closed at most once; one a task serves untaken is open;  *)
(* a reaped record's socket is closed unless its taker still holds it.     *)
ClosedOnce ==
    \A c \in Clients :
        /\ closes[c] <= 1
        /\ conn[c] \in {"accepted", "serving"} /\ took[c] = "no"
            => live[c] = 1 /\ closes[c] = 0
        /\ conn[c] = "reaped" /\ took[c] # "held" => closes[c] = 1

(* Each task is joined and freed at most once, freed only once joined      *)
(* unless it never started, and its record freed only after that and       *)
(* once off LIVE and the listener's batch; a reaped record's task was      *)
(* joined and freed and its record freed.                                  *)
JoinFree ==
    \A c \in Clients :
        /\ joins[c] <= 1
        /\ frees[c] <= 1
        /\ recs[c] <= 1
        /\ frees[c] = 1 => joins[c] = 1 \/ starved[c]
        /\ recs[c] = 1 => frees[c] = 1 /\ c \notin LIVE \cup batch
        /\ conn[c] = "reaped" => recs[c] = 1

(* LIVE holds every record made and not yet unlinked; while a listener     *)
(* may swap ENDED, every record on it or in its batch is linked; every     *)
(* ended record is on ENDED, in the batch or being reaped.                 *)
Lists ==
    /\ \A c \in Clients : c \in LIVE <=> conn[c] \in Linked /\ c # reap
    /\ lis # "none" => ENDED \cup (batch \ {reap}) \subseteq LIVE
    /\ \A c \in Clients :
        conn[c] = "ended" => c \in ENDED \cup batch \cup {reap}
    /\ lis \in {"none", "left"} => batch = {} /\ reap = None

(* A STOP that returned left nothing: no list, listener, socket BIND or    *)
(* START bound or signalled waker, and every record reaped; a connection   *)
(* on a passed socket may still be pending.                                *)
StopIdle ==
    run = "idle" =>
        /\ LIVE = {}
        /\ ENDED = {}
        /\ batch = {}
        /\ lis = "none"
        /\ bound = Passed
        /\ ~ubound
        /\ ~wake
        /\ stop = "none"
        /\ \A c \in Clients :
            \/ conn[c] \in {"none", "reaped"}
            \/ Passed /\ conn[c] = "pending" /\ via[c] = "tcp"

(* No connection is accepted once STOP has read the count of started       *)
(* tasks.                                                                  *)
NoAcceptAfterStop ==
    [][\A c \in Clients :
        conn[c] = "pending" /\ conn'[c] \in {"accepted", "reaped"}
            => snap = -1]_vars

(* A task parked in a wait for a request after STOP's walk woke it has a   *)
(* wake pending, which starts its linger.                                  *)
NoLostWake ==
    \A c \in Clients :
        c \in woke /\ Serving(c, {"idle"}) /\ wstep[c] = "parked" => pend[c]

(* The kill count is the tasks still in their body when STOP counts.       *)
KillCount ==
    [][stop = "count" /\ stop' = "walk"
        => killed' = Cardinality({c \in Clients : conn[c] \in InBody})]_vars

(* Nothing closes a passed socket.                                         *)
PassedOpen == Passed => bound

(* A run BIND holds has both sockets open and serves nothing: no          *)
(* listener, waker, record or STOP under way; a connection waits on its    *)
(* socket.                                                                 *)
BoundHeld ==
    run = "bound" =>
        /\ bound
        /\ ubound
        /\ lis = "none"
        /\ ~wake
        /\ LIVE = {}
        /\ ENDED = {}
        /\ batch = {}
        /\ stop = "none"
        /\ \A c \in Clients : conn[c] \in {"none", "pending", "reaped"}

(* The sockets BIND opened stay open until the START that follows serves   *)
(* them, unless a STOP or a failed START gives them back: no other process *)
(* can take the port or the path in between.                               *)
PortKept ==
    [][(run \in {"bound", "starting"} /\ run' # "idle")
        => (bound => bound') /\ (ubound => ubound')]_vars

(* Without a passed socket the unix one is open exactly when the IPv4 one  *)
(* is: they open and close in the same steps.                              *)
UnixWithTcp == ~Passed => ubound = bound

(* A listener alive serves both sockets, open until it leaves.             *)
UnixServed == lis \in {"started", "armed", "listening"} => bound /\ ubound

EndedReaped == \A c \in Clients : conn[c] = "ended" ~> conn[c] = "reaped"

SocketClosed == \A c \in Clients : conn[c] = "reaped" ~> closes[c] = 1

StopEnds == run = "stopping" ~> run = "idle"

(* START after a STOP, or the first, goes running unless it failed.        *)
StartWorks == run = "starting" ~> (run = "running" \/ (run = "idle" /\ fail))

(* A connection pending while the listener listens is taken, or the        *)
(* listener leaves: nothing leaves it waiting for a descriptor.            *)
PendingTaken ==
    \A c \in Clients :
        (conn[c] = "pending" /\ lis = "listening")
            ~> (conn[c] # "pending" \/ lis # "listening")
=============================================================================
