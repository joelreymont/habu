----------------------------- MODULE ScrapeHalt -----------------------------
\* SCRAPE-RUN's HALT across the open runs (src/lib/scrape/run.f): tasks that
\* each open a run, make one request in it and close it, and one HALT and one
\* RESUME asked from outside them. The tasks and HALT share the HALT latch
\* (HALTED), the list of open runs (OPEN-RUNS), each run's asker (the run
\* record's `asker` field) and transfer handle (`handle`), and HANDLE-LOCK.
\*
\* A run is its task's: RUN-OPEN links it under the lock (LINKED). A run may
\* open a session (SESSION-OPEN), one handle stored in the run without the
\* lock and kept for its requests. RUN-CLOSE closes the session
\* (SESSION-CLOSE), unlinks the run under the lock (UNLINKED) and only then
\* frees it (RUNS-RELEASE). Instead of closing it, the run's session may be
\* taken out (SESSION-TAKE and DETACH): its handle cleared under the lock and
\* kept, live, by whoever took it.
\*
\* The request (ASK, and its machine REQUEST) publishes its task as the run's
\* asker with atomic!, waits out its pace (PACED, by HALTED-BEFORE?), makes an
\* attempt (ATTEMPTED, by ATTEMPT), and after a "not now" or a lost transfer
\* pauses (ONWARD, by HALTED-BEFORE? again) and paces again before its next
\* attempt. The pause and
\* the pace that follows it are one wait here: both start by reading the latch
\* and nothing shared happens between them. Its machine's FINAL rows end it,
\* and ASK's finally clears the asker.
\*
\* HALTED-BEFORE? reads the latch, set ends the wait at once as a stop; clear,
\* the pace is either over (go) or the task parks (TASK:WAIT-MS) until a hint
\* or the pace's end, then reads the latch again. A hint posted while the task
\* is not parked waits for its next park (task.f:1862-1881).
\*
\* An attempt without a session opens a handle and stores it in the run
\* without the lock (ATTEMPT), starts the transfer (START-TRANSFER or
\* CURL:STREAM-START), reads the latch and cancels its own transfer when set
\* (HELD-BODY; STREAMED), and awaits its end; then CLOSE-HANDLE clears the
\* run's handle under the lock and only after that cleans the handle up.
\* ATTEMPTED reads the latch once more when the site did not answer, and a set
\* latch is the stop.
\*
\* HALT sets the latch, takes the lock and, while the latch is still set,
\* walks the open runs (EACH-HALTED); for each run RUN-HALTED wakes the asker
\* it reads and cancels the run's handle, which answers E-STATE, spared, when
\* no transfer is in flight. RESUME clears the latch under the lock. The wake
\* reads the asker and wakes it with no null check: TASK:WAKE of null posts to
\* the main thread (task.f:1878-1881), here a hint nobody takes.
\*
\* The CURL loop ends a transfer in flight on its own, with an answer, a "not
\* now" or a failure, or never: a silent site holds one past any bound HALT
\* can wait on, so nothing makes it end. A CANCEL marked before the loop
\* settles the transfer wins over libcurl's end (curl.f:2034-2040), so a
\* cancelled transfer ends failed; one that ended before its CANCEL keeps its
\* end, and CANCEL then does nothing (curl.f:2419-2425 and 2725-2732).
\*
\* Left out: the deadline (E-DEADLINE), read only after the latch, so it ends
\* a request only when that read found the latch clear; the address escaper's
\* refusal (E-FEED), made before the asker is published; a fault thrown by a
\* transfer's own start or a truncated answer (E-TRANSFER, E-CAPACITY), which
\* ends it with that fault whatever the latch; and the stream's file writes.
EXTENDS Naturals, Sequences

\* Tasks: the tasks, each with one run of its own, named by its task. Tries:
\* the attempts at one request (RETRY-MAX). None: no task, run or handle.
\* UnlinkFirst, ClearLocked, StartCheck, TriedCheck, Wake, PaceCheck and
\* ResumeLocked are TRUE in the code; each FALSE is a mutant (see
\* ScrapeHalt-*.cfg).
CONSTANTS Tasks, Tries, None,
          UnlinkFirst, ClearLocked, StartCheck, TriedCheck, Wake, PaceCheck,
          ResumeLocked

\* A handle is its run's: 0 its session's, i its i-th attempt's.
Handles == Tasks \X (0..Tries)
Outcomes == {"answered", "notnow", "failed"}
XStates == {"idle", "running", "cancelled"} \cup Outcomes
Ends == {"none", "stopped", "answered", "failed", "unavailable"}
PCs == {"open", "sess", "ask", "pace", "park", "store", "start", "check",
        "await", "clear", "free", "tried", "unask", "close", "sfree",
        "unlink", "release", "done"}
\* A request from ASK until its machine ends.
ReqPhases == {"ask", "pace", "park", "store", "start", "check", "await",
              "clear", "free", "tried"}
\* HALT holds HANDLE-LOCK.
Walking == {"wake", "read", "cancel"}

\* halted: HALTED. hpc: HALT's step; cursor: the run of OPEN-RUNS it is at;
\* hreg: the handle RUN-HALTED read. resumed: RESUME was asked.
\* list: OPEN-RUNS, newest first. rstate: each run's record. handle, session,
\* asker: each run's fields. hstate: each handle's life; xfer: its transfer.
\* pc: each task's step; cur: the handle its attempt or close works on; got:
\* what its last transfer came to; tries: the attempts its request has left;
\* hint: a wake posted to it and not yet taken; res: how its request ended.
\* History: caught, the task's request was under way when HALT set the latch,
\* or began after, with no RESUME since; fresh, the task's request was asked
\* after RESUME and has not ended.
VARIABLES halted, hpc, cursor, hreg, resumed,
          list, rstate, handle, session, asker,
          hstate, xfer,
          pc, cur, got, tries, hint, res,
          caught, fresh
vars == <<halted, hpc, cursor, hreg, resumed, list, rstate, handle, session,
          asker, hstate, xfer, pc, cur, got, tries, hint, res,
          caught, fresh>>

Init ==
    /\ halted = FALSE
    /\ hpc = "idle"
    /\ cursor = 0
    /\ hreg = None
    /\ resumed = FALSE
    /\ list = <<>>
    /\ rstate = [t \in Tasks |-> "none"]
    /\ handle = [t \in Tasks |-> None]
    /\ session = [t \in Tasks |-> FALSE]
    /\ asker = [t \in Tasks |-> None]
    /\ hstate = [h \in Handles |-> "none"]
    /\ xfer = [h \in Handles |-> "idle"]
    /\ pc = [t \in Tasks |-> "open"]
    /\ cur = [t \in Tasks |-> None]
    /\ got = [t \in Tasks |-> "none"]
    /\ tries = [t \in Tasks |-> 0]
    /\ hint = [t \in Tasks |-> FALSE]
    /\ res = [t \in Tasks |-> "none"]
    /\ caught = [t \in Tasks |-> FALSE]
    /\ fresh = [t \in Tasks |-> FALSE]

\* A step under HANDLE-LOCK: HALT does not hold it. The task's own steps under
\* it are one step each, so HALT never waits on them here.
Free == hpc \notin Walking

\* CURL:CANCEL: a transfer in flight is cancelled; none, or one already
\* ended, is left as it is (E-STATE, spared, or nothing to mark).
Cancelled(x) == IF x = "running" THEN "cancelled" ELSE x

\* How the run is closed after its session: unlinked, then freed.
AfterClose == IF UnlinkFirst THEN "unlink" ELSE "release"

\* ---- A task and its run

\* RUN-OPEN: the record made, its handle empty, then LINKED under the lock.
Open(t) ==
    /\ pc[t] = "open"
    /\ Free
    /\ rstate' = [rstate EXCEPT ![t] = "linked"]
    /\ list' = <<t>> \o list
    /\ pc' = [pc EXCEPT ![t] = "sess"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, handle, session, asker,
                   hstate, xfer, cur, got, tries, hint, res, caught, fresh>>

\* No session, or SESSION-OPEN: a handle opened and stored without the lock.
Sess(t) ==
    /\ pc[t] = "sess"
    /\ pc' = [pc EXCEPT ![t] = "ask"]
    /\ \/ UNCHANGED <<handle, session, hstate>>
       \/ /\ hstate' = [hstate EXCEPT ![<<t, 0>>] = "live"]
          /\ handle' = [handle EXCEPT ![t] = <<t, 0>>]
          /\ session' = [session EXCEPT ![t] = TRUE]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, asker,
                   xfer, cur, got, tries, hint, res, caught, fresh>>

\* ASK: the task published as the run's asker, then the machine at pacing.
Ask(t) ==
    /\ pc[t] = "ask"
    /\ asker' = [asker EXCEPT ![t] = t]
    /\ tries' = [tries EXCEPT ![t] = Tries]
    /\ caught' = [caught EXCEPT ![t] = @ \/ halted]
    /\ fresh' = [fresh EXCEPT ![t] = resumed]
    /\ pc' = [pc EXCEPT ![t] = "pace"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   session, hstate, xfer, cur, got, hint, res>>

\* The request's machine reaches a FINAL row: v is how it ended.
End(t, v) ==
    /\ res' = [res EXCEPT ![t] = v]
    /\ caught' = [caught EXCEPT ![t] = FALSE]
    /\ fresh' = [fresh EXCEPT ![t] = FALSE]
    /\ pc' = [pc EXCEPT ![t] = "unask"]

\* HALTED-BEFORE? finds the latch set: PACED or ONWARD answers stop.
PaceStop(t) ==
    /\ pc[t] = "pace"
    /\ PaceCheck
    /\ halted
    /\ End(t, "stopped")
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   session, asker, hstate, xfer, cur, got, tries, hint>>

\* The latch clear (or unread, mutant): the pace over, the machine attempting.
PaceGo(t) ==
    /\ pc[t] = "pace"
    /\ ~PaceCheck \/ ~halted
    /\ IF session[t]
       THEN /\ cur' = [cur EXCEPT ![t] = handle[t]]
            /\ pc' = [pc EXCEPT ![t] = "start"]
       ELSE /\ cur' = [cur EXCEPT ![t] = <<t, Tries - tries[t] + 1>>]
            /\ pc' = [pc EXCEPT ![t] = "store"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   session, asker, hstate, xfer, got, tries, hint, res,
                   caught, fresh>>

\* The latch clear (or unread): the pace not over, TASK:WAIT-MS parks.
PacePark(t) ==
    /\ pc[t] = "pace"
    /\ ~PaceCheck \/ ~halted
    /\ pc' = [pc EXCEPT ![t] = "park"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   session, asker, hstate, xfer, cur, got, tries, hint, res,
                   caught, fresh>>

\* A hint ends the park and is taken; the latch is read again.
Unpark(t) ==
    /\ pc[t] = "park"
    /\ hint[t]
    /\ hint' = [hint EXCEPT ![t] = FALSE]
    /\ pc' = [pc EXCEPT ![t] = "pace"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   session, asker, hstate, xfer, cur, got, tries, res,
                   caught, fresh>>

\* The pace's end ends the park. Not fair: a pace or pause may outlast any
\* wait for HALT to take effect.
Timeout(t) ==
    /\ pc[t] = "park"
    /\ pc' = [pc EXCEPT ![t] = "pace"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   session, asker, hstate, xfer, cur, got, tries, hint, res,
                   caught, fresh>>

\* ATTEMPT without a session: OPEN-HANDLE, stored by GET-HANDLE ! without the
\* lock.
Store(t) ==
    /\ pc[t] = "store"
    /\ hstate' = [hstate EXCEPT ![cur[t]] = "live"]
    /\ handle' = [handle EXCEPT ![t] = cur[t]]
    /\ pc' = [pc EXCEPT ![t] = "start"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, session,
                   asker, xfer, cur, got, tries, hint, res, caught, fresh>>

\* START-TRANSFER or CURL:STREAM-START: the transfer in flight, a connection.
Start(t) ==
    /\ pc[t] = "start"
    /\ xfer' = [xfer EXCEPT ![cur[t]] = "running"]
    /\ pc' = [pc EXCEPT ![t] = "check"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   session, asker, hstate, cur, got, tries, hint, res,
                   caught, fresh>>

\* HELD-BODY's and STREAMED's `HALTED? if h CURL:CANCEL then`.
Check(t) ==
    /\ pc[t] = "check"
    /\ xfer' = IF StartCheck /\ halted
               THEN [xfer EXCEPT ![cur[t]] = Cancelled(@)]
               ELSE xfer
    /\ pc' = [pc EXCEPT ![t] = "await"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   session, asker, hstate, cur, got, tries, hint, res,
                   caught, fresh>>

\* CURL:AWAIT, or RECEIVE's last chunk, collects the transfer's end.
Await(t) ==
    /\ pc[t] = "await"
    /\ xfer[cur[t]] \notin {"idle", "running"}
    /\ got' = [got EXCEPT ![t] = IF xfer[cur[t]] = "cancelled" THEN "failed"
                                 ELSE xfer[cur[t]]]
    /\ xfer' = [xfer EXCEPT ![cur[t]] = "idle"]
    /\ pc' = [pc EXCEPT ![t] = IF session[t] THEN "tried" ELSE "clear"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   session, asker, hstate, cur, tries, hint, res,
                   caught, fresh>>

\* CLOSE-HANDLE: the run's handle cleared under the lock.
Clear(t) ==
    /\ pc[t] = "clear"
    /\ ClearLocked => Free
    /\ handle' = [handle EXCEPT ![t] = None]
    /\ pc' = [pc EXCEPT ![t] = "free"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, session,
                   asker, hstate, xfer, cur, got, tries, hint, res,
                   caught, fresh>>

\* CLOSE-HANDLE: CURL:CLEANUP, after the lock is released.
FreeHandle(t) ==
    /\ pc[t] = "free"
    /\ hstate' = [hstate EXCEPT ![cur[t]] = "freed"]
    /\ pc' = [pc EXCEPT ![t] = "tried"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   session, asker, xfer, cur, got, tries, hint, res,
                   caught, fresh>>

\* SPEND-TRY and NEXT-TRY: another attempt after the pause, or unavailable.
Spend(t) ==
    IF tries[t] > 1
    THEN /\ tries' = [tries EXCEPT ![t] = @ - 1]
         /\ pc' = [pc EXCEPT ![t] = "pace"]
         /\ UNCHANGED <<res, caught, fresh>>
    ELSE /\ tries' = [tries EXCEPT ![t] = 0]
         /\ End(t, "unavailable")

\* ATTEMPTED: no answer with the latch set is the stop; else the site's
\* failure is lost (another try) or rejected or this side's (an end); an
\* answer ends the request or, "not now", spends a try.
Tried(t) ==
    LET stop == TriedCheck /\ halted IN
    /\ pc[t] = "tried"
    /\ \/ /\ got[t] = "answered"
          /\ End(t, "answered")
          /\ UNCHANGED tries
       \/ /\ got[t] = "failed"
          /\ stop
          /\ End(t, "stopped")
          /\ UNCHANGED tries
       \/ /\ got[t] = "failed"
          /\ ~stop
          /\ End(t, "failed")
          /\ UNCHANGED tries
       \/ /\ got[t] = "notnow" \/ (got[t] = "failed" /\ ~stop)
          /\ Spend(t)
    /\ got' = [got EXCEPT ![t] = "none"]
    /\ cur' = [cur EXCEPT ![t] = None]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   session, asker, hstate, xfer, hint>>

\* ASK's finally: the asker cleared with atomic!.
Unask(t) ==
    /\ pc[t] = "unask"
    /\ asker' = [asker EXCEPT ![t] = None]
    /\ pc' = [pc EXCEPT ![t] = "close"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   session, hstate, xfer, cur, got, tries, hint, res,
                   caught, fresh>>

\* RUN-CLOSE's SESSION-CLOSE: no session; or CLOSE-HANDLE's clear under the
\* lock; or, before it, SESSION-TAKE's DETACH, the handle cleared under the
\* lock and kept live by its taker.
Close(t) ==
    /\ pc[t] = "close"
    /\ \/ /\ ~session[t]
          /\ pc' = [pc EXCEPT ![t] = AfterClose]
          /\ UNCHANGED <<handle, session, cur>>
       \/ /\ session[t]
          /\ ClearLocked => Free
          /\ handle' = [handle EXCEPT ![t] = None]
          /\ session' = [session EXCEPT ![t] = FALSE]
          /\ cur' = [cur EXCEPT ![t] = handle[t]]
          /\ pc' = [pc EXCEPT ![t] = "sfree"]
       \/ /\ session[t]
          /\ Free
          /\ handle' = [handle EXCEPT ![t] = None]
          /\ session' = [session EXCEPT ![t] = FALSE]
          /\ pc' = [pc EXCEPT ![t] = AfterClose]
          /\ UNCHANGED cur
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, asker,
                   hstate, xfer, got, tries, hint, res, caught, fresh>>

\* SESSION-CLOSE's CLOSE-HANDLE: CURL:CLEANUP after the lock.
SessFree(t) ==
    /\ pc[t] = "sfree"
    /\ hstate' = [hstate EXCEPT ![cur[t]] = "freed"]
    /\ cur' = [cur EXCEPT ![t] = None]
    /\ pc' = [pc EXCEPT ![t] = AfterClose]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   session, asker, xfer, got, tries, hint, res,
                   caught, fresh>>

\* UNLINKED: the run off OPEN-RUNS under the lock.
Unlink(t) ==
    /\ pc[t] = "unlink"
    /\ Free
    /\ list' = SelectSeq(list, LAMBDA x : x # t)
    /\ rstate' = IF UnlinkFirst THEN [rstate EXCEPT ![t] = "unlinked"]
                 ELSE rstate
    /\ pc' = [pc EXCEPT ![t] = IF UnlinkFirst THEN "release" ELSE "done"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, handle, session, asker,
                   hstate, xfer, cur, got, tries, hint, res,
                   caught, fresh>>

\* RUNS-RELEASE: the record freed, without the lock.
Release(t) ==
    /\ pc[t] = "release"
    /\ rstate' = [rstate EXCEPT ![t] = "freed"]
    /\ pc' = [pc EXCEPT ![t] = IF UnlinkFirst THEN "done" ELSE "unlink"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, handle, session,
                   asker, hstate, xfer, cur, got, tries, hint, res,
                   caught, fresh>>

\* Every step of the task but Timeout.
Step(t) ==
    \/ Open(t) \/ Sess(t) \/ Ask(t)
    \/ PaceStop(t) \/ PaceGo(t) \/ PacePark(t) \/ Unpark(t)
    \/ Store(t) \/ Start(t) \/ Check(t) \/ Await(t)
    \/ Clear(t) \/ FreeHandle(t) \/ Tried(t) \/ Unask(t)
    \/ Close(t) \/ SessFree(t) \/ Unlink(t) \/ Release(t)

\* ---- The CURL loop

\* A transfer in flight ends on its own. Not fair: a silent site holds it.
Finish(h) ==
    /\ xfer[h] = "running"
    /\ \E o \in Outcomes : xfer' = [xfer EXCEPT ![h] = o]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   session, asker, hstate, pc, cur, got, tries, hint, res,
                   caught, fresh>>

\* ---- HALT and RESUME, from any task

\* HALT: `true HALTED atomic!`. Not fair: HALT may never be asked.
HaltSet ==
    /\ hpc = "idle"
    /\ halted' = TRUE
    /\ hpc' = "lock"
    /\ caught' = [t \in Tasks |-> caught[t] \/ pc[t] \in ReqPhases]
    /\ UNCHANGED <<cursor, hreg, resumed, list, rstate, handle, session, asker,
                   hstate, xfer, pc, cur, got, tries, hint, res, fresh>>

\* HALT: HANDLE-LOCK TASK:GET, then, while the latch is still set, EACH-HALTED
\* from the head of OPEN-RUNS.
HaltLock ==
    /\ hpc = "lock"
    /\ hpc' = IF halted THEN "wake" ELSE "done"
    /\ cursor' = IF halted THEN 1 ELSE 0
    /\ UNCHANGED <<halted, hreg, resumed, list, rstate, handle, session, asker,
                   hstate, xfer, pc, cur, got, tries, hint, res,
                   caught, fresh>>

\* RUN-HALTED: the asker read with atomic@ and woken, null included.
HaltWake ==
    LET a == asker[list[cursor]] IN
    /\ hpc = "wake"
    /\ cursor <= Len(list)
    /\ hint' = IF Wake THEN [x \in Tasks |-> hint[x] \/ x = a] ELSE hint
    /\ hpc' = "read"
    /\ UNCHANGED <<halted, cursor, hreg, resumed, list, rstate, handle,
                   session, asker, hstate, xfer, pc, cur, got, tries, res,
                   caught, fresh>>

\* RUN-HALTED: `r RUN-HANDLE @`.
HaltRead ==
    /\ hpc = "read"
    /\ hreg' = handle[list[cursor]]
    /\ hpc' = "cancel"
    /\ UNCHANGED <<halted, cursor, resumed, list, rstate, handle, session,
                   asker, hstate, xfer, pc, cur, got, tries, hint, res,
                   caught, fresh>>

\* RUN-HALTED: CURL:CANCEL, E-STATE spared; EACH-HALTED reads `next`.
HaltCancel ==
    /\ hpc = "cancel"
    /\ xfer' = IF hreg # None THEN [xfer EXCEPT ![hreg] = Cancelled(@)]
               ELSE xfer
    /\ hreg' = None
    /\ cursor' = cursor + 1
    /\ hpc' = "wake"
    /\ UNCHANGED <<halted, resumed, list, rstate, handle, session, asker,
                   hstate, pc, cur, got, tries, hint, res, caught, fresh>>

\* HALT's finally: HANDLE-LOCK TASK:RELEASE at the list's end.
HaltRelease ==
    /\ hpc = "wake"
    /\ cursor > Len(list)
    /\ hpc' = "done"
    /\ cursor' = 0
    /\ UNCHANGED <<halted, hreg, resumed, list, rstate, handle, session, asker,
                   hstate, xfer, pc, cur, got, tries, hint, res,
                   caught, fresh>>

Walk == HaltLock \/ HaltWake \/ HaltRead \/ HaltCancel \/ HaltRelease

\* RESUME: `false HALTED atomic!` under HANDLE-LOCK, once HALT set the latch.
\* Not fair.
Resume ==
    /\ hpc # "idle"
    /\ ~resumed
    /\ ResumeLocked => Free
    /\ halted' = FALSE
    /\ resumed' = TRUE
    /\ caught' = [t \in Tasks |-> FALSE]
    /\ UNCHANGED <<hpc, cursor, hreg, list, rstate, handle, session, asker,
                   hstate, xfer, pc, cur, got, tries, hint, res, fresh>>

\* Every task is done; this step keeps TLC from calling it a deadlock.
Done ==
    /\ \A t \in Tasks : pc[t] = "done"
    /\ UNCHANGED vars

Next ==
    \/ \E t \in Tasks : Step(t) \/ Timeout(t)
    \/ \E h \in Handles : Finish(h)
    \/ HaltSet \/ Walk \/ Resume
    \/ Done

\* Every task's steps but the pace's end are fair, and so is HALT's walk once
\* it set the latch; the pace's end, a transfer's own end, HALT and RESUME
\* are not.
Fairness ==
    /\ \A t \in Tasks : WF_vars(Step(t))
    /\ WF_vars(Walk)

Spec == Init /\ [][Next]_vars /\ Fairness

\* ---- Properties

TypeOK ==
    /\ halted \in BOOLEAN
    /\ hpc \in {"idle", "lock", "done"} \cup Walking
    /\ cursor \in Nat
    /\ hreg \in Handles \cup {None}
    /\ resumed \in BOOLEAN
    /\ list \in Seq(Tasks)
    /\ rstate \in [Tasks -> {"none", "linked", "unlinked", "freed"}]
    /\ handle \in [Tasks -> Handles \cup {None}]
    /\ session \in [Tasks -> BOOLEAN]
    /\ asker \in [Tasks -> Tasks \cup {None}]
    /\ hstate \in [Handles -> {"none", "live", "freed"}]
    /\ xfer \in [Handles -> XStates]
    /\ pc \in [Tasks -> PCs]
    /\ cur \in [Tasks -> Handles \cup {None}]
    /\ got \in [Tasks -> Outcomes \cup {"none"}]
    /\ tries \in [Tasks -> 0..Tries]
    /\ hint \in [Tasks -> BOOLEAN]
    /\ res \in [Tasks -> Ends]
    /\ caught \in [Tasks -> BOOLEAN]
    /\ fresh \in [Tasks -> BOOLEAN]

\* HALT never reads a freed run: every run its walk is at is linked. The
\* handle it cancels is live, never one cleaned up, whose address the next
\* handle opened in any task may take.
ReadsLive ==
    /\ (hpc \in Walking /\ cursor <= Len(list))
           => rstate[list[cursor]] = "linked"
    /\ (hpc = "cancel" /\ hreg # None) => hstate[hreg] = "live"

\* A request under way when HALT set the latch, or begun after, with no RESUME
\* after, ends.
Stops == \A t \in Tasks : caught[t] ~> ~caught[t]

\* ... stopped (E-STOPPED), unless the transfer in flight ended with an answer
\* before its cancel took: answered, or "not now" on its last try.
StopsRight ==
    [][\A t \in Tasks :
          (caught[t] /\ pc[t] # "unask" /\ pc'[t] = "unask")
              => res'[t] \in {"stopped", "answered", "unavailable"}]_vars

\* ... and makes no further attempt: no wait of it ends in an attempt.
NoAttempt ==
    [][\A t \in Tasks :
          caught[t] => ~(pc[t] = "pace" /\ pc'[t] \in {"store", "start"})]_vars

\* HALT cancels no transfer of a request asked after RESUME.
ResumeSpares == [][(hpc = "cancel" /\ hpc' = "wake" /\ hreg # None /\ fresh[hreg[1]])
                    => xfer'[hreg] = xfer[hreg]]_vars

=============================================================================
