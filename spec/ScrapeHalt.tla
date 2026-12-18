----------------------------- MODULE ScrapeHalt -----------------------------
\* SCRAPE-RUN's HALT across the open runs (src/lib/scrape/run.f): tasks that
\* each open a run, make one request in it and close it, and one HALT and one
\* RESUME asked from outside them. The tasks and HALT share the HALT latch
\* (HALTED), the list of open runs (OPEN-RUNS), each run's asker (the run
\* record's `asker` field) and transfer handle (`handle`), and HANDLE-LOCK.
\*
\* A run is its task's: RUN-OPEN links it under the lock (LINKED). RUN-CLOSE
\* unlinks the run under the lock (UNLINKED) and only then frees it
\* (RUNS-RELEASE).
\*
\* The request (ASK) publishes its task as the run's asker with atomic! and
\* runs its machine REQUEST from pacing. The machine's moves are REQUEST's
\* lines, read from ScrapeHaltTable, which src/lib/scrape/run-test.f's TABLE
\* keeps equal to the code's table; its senses are written here: PACED (the
\* pace) and ONWARD (the pause after a "not now" or a lost transfer) wait by
\* HALTED-BEFORE? and answer stop or go, and ATTEMPTED makes an attempt
\* (ATTEMPT) and answers what it came to. The table holds no line's action:
\* SPEND-TRY, the action of each line whose next is NEXT-TRY, is written here,
\* and NEXT-TRY picks pausing while a try is left, else unavailable. A FINAL
\* state ends the machine, and ASK's finally clears the asker.
\*
\* HALTED-BEFORE? reads the latch, set ends the wait at once as a stop; clear,
\* the pace is either over (go) or the task parks (TASK:WAIT-MS) until a hint
\* or the pace's end, then reads the latch again. A hint posted while the task
\* is not parked waits for its next park (WAIT-MS and WAKE in src/lib/task.f).
\*
\* An attempt opens a handle and stores it in the run without the lock
\* (ATTEMPT), starts the transfer (START-TRANSFER or CURL:STREAM-START), reads
\* the latch and cancels its own transfer when set (HELD-BODY; STREAMED), and
\* awaits its end; then CLOSE-HANDLE clears the run's handle under the lock and
\* only after that cleans the handle up. ATTEMPTED reads the latch once more
\* when the site did not answer, and a set latch is the stop.
\*
\* HALT sets the latch, takes the lock and, while the latch is still set,
\* walks the open runs (EACH-HALTED); for each run RUN-HALTED wakes the asker
\* it reads and cancels the run's handle, which answers E-STATE, spared, when
\* no transfer is in flight. RESUME clears the latch under the lock. The wake
\* reads the asker and wakes it with no null check: TASK:WAKE of null posts to
\* the main thread (WAKE in src/lib/task.f), here a hint nobody takes.
\*
\* The CURL loop ends a transfer in flight on its own, with an answer, a "not
\* now" or a failure, or never: a silent site holds one past any bound HALT
\* can wait on, so nothing makes it end. A CANCEL marked before the loop
\* settles the transfer wins over libcurl's end (FINISH in src/lib/net/curl.f),
\* so a cancelled transfer ends failed with CURLE_ABORTED_BY_CALLBACK, which
\* LOCAL? counts as this side's; one that ended before its CANCEL keeps its
\* end, and CANCEL then does nothing (CANCEL-MARK and CANCEL in
\* src/lib/net/curl.f).
\*
\* Left out: the deadline (E-DEADLINE), read only after the latch, so it ends
\* a request only when that read found the latch clear, and no sense here
\* answers late; the address escaper's
\* refusal (E-FEED), made before the asker is published; a fault thrown by a
\* transfer's own start or a truncated answer (E-TRANSFER, E-CAPACITY), which
\* ends it with that fault whatever the latch; the stream's file writes; and a
\* run's session (SESSION-OPEN), whose handle CLOSE-HANDLE clears and cleans
\* up as it does an attempt's, and its taking out (DETACH).
EXTENDS Naturals, Sequences

\* Tasks: the tasks, each with one run of its own, named by its task. Tries:
\* the attempts at one request (RETRY-MAX). None: no task, run or handle.
\* UnlinkFirst, ClearLocked, StartCheck, TriedCheck, Wake, PaceCheck,
\* ResumeLocked and StopMoves are TRUE in the code; each FALSE is a mutant (see
\* ScrapeHalt-*.cfg).
CONSTANTS Tasks, Tries, None,
          UnlinkFirst, ClearLocked, StartCheck, TriedCheck, Wake, PaceCheck,
          ResumeLocked, StopMoves

T == INSTANCE ScrapeHaltTable

\* REQUEST's states, the pick word its lines name, and its FINAL states: each
\* state a line ends in or NEXT-TRY picks that no line starts from.
MStates == {l[1] : l \in T!Lines}
Picks == {"NEXT-TRY"}
Finals == (({l[3] : l \in T!Lines} \ Picks) \cup {"pausing", "unavailable"})
              \ MStates
\* What each state's sense answers here.
Senses(s) ==
    IF s = "attempting"
    THEN {"answered", "not-now", "lost", "rejected", "local", "stop"}
    ELSE {"go", "stop"}

\* The senses written here are the table's states', each answer has its line,
\* and every line's input is one a sense answers or the left-out late.
ASSUME MStates = {"pacing", "attempting", "pausing"}
ASSUME \A s \in MStates : \A i \in Senses(s) :
           \E l \in T!Lines : l[1] = s /\ l[2] = i
ASSUME \A l \in T!Lines : l[2] \in Senses(l[1]) \cup {"late"}
\* Every line ends in a state, NEXT-TRY or one of REQUEST's FINAL states, so a
\* pick word not written here fails rather than ending the request; and every
\* stop line ends it stopped, as HALT says: a pace or a pause ends at once and
\* no attempt follows.
ASSUME Finals \subseteq {"answered", "unavailable", "rejected", "broken",
                         "deadline", "stopped"}
ASSUME \A l \in T!Lines : l[2] = "stop" => l[3] = "stopped"

\* A handle is its run's: i its i-th attempt's.
Handles == Tasks \X (1..Tries)
Outcomes == {"answered", "notnow", "failed"}
XStates == {"idle", "running", "cancelled"} \cup Outcomes
PCs == {"open", "ask", "pace", "park", "store", "start", "check",
        "await", "clear", "free", "tried", "unask", "unlink", "release",
        "done"}
\* A request from ASK until its machine ends.
ReqPhases == {"ask", "pace", "park", "store", "start", "check", "await",
              "clear", "free", "tried"}
\* HALT holds HANDLE-LOCK.
Walking == {"wake", "read", "cancel"}

\* halted: HALTED. hpc: HALT's step; cursor: the run of OPEN-RUNS it is at;
\* hreg: the handle RUN-HALTED read. resumed: RESUME was asked.
\* list: OPEN-RUNS, newest first. rstate: each run's record. handle, asker:
\* each run's fields. hstate: each handle's life; xfer: its transfer.
\* pc: each task's step; cur: the handle its attempt works on; got: what its
\* last transfer came to; tries: the attempts its request has left; hint: a
\* wake posted to it and not yet taken; st: its request's REQUEST state.
\* History: caught, the task's request was under way when HALT set the latch,
\* or began after, with no RESUME since; fresh, the task's request was asked
\* after RESUME and has not ended.
VARIABLES halted, hpc, cursor, hreg, resumed,
          list, rstate, handle, asker,
          hstate, xfer,
          pc, cur, got, tries, hint, st,
          caught, fresh
vars == <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
          asker, hstate, xfer, pc, cur, got, tries, hint, st,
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
    /\ asker = [t \in Tasks |-> None]
    /\ hstate = [h \in Handles |-> "none"]
    /\ xfer = [h \in Handles |-> "idle"]
    /\ pc = [t \in Tasks |-> "open"]
    /\ cur = [t \in Tasks |-> None]
    /\ got = [t \in Tasks |-> "none"]
    /\ tries = [t \in Tasks |-> 0]
    /\ hint = [t \in Tasks |-> FALSE]
    /\ st = [t \in Tasks |-> "none"]
    /\ caught = [t \in Tasks |-> FALSE]
    /\ fresh = [t \in Tasks |-> FALSE]

\* A step under HANDLE-LOCK: HALT does not hold it. The task's own steps under
\* it are one step each, so HALT never waits on them here.
Free == hpc \notin Walking

\* CURL:CANCEL: a transfer in flight is cancelled; none, or one already
\* ended, is left as it is (E-STATE, spared, or nothing to mark).
Cancelled(x) == IF x = "running" THEN "cancelled" ELSE x

\* How RUN-CLOSE closes the run: unlinked, then freed.
AfterClose == IF UnlinkFirst THEN "unlink" ELSE "release"

\* ---- A task and its run

\* RUN-OPEN: the record made, its handle empty, then LINKED under the lock.
Open(t) ==
    /\ pc[t] = "open"
    /\ Free
    /\ rstate' = [rstate EXCEPT ![t] = "linked"]
    /\ list' = <<t>> \o list
    /\ pc' = [pc EXCEPT ![t] = "ask"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, handle, asker,
                   hstate, xfer, cur, got, tries, hint, st, caught, fresh>>

\* ASK: the task published as the run's asker, then the machine at pacing.
Ask(t) ==
    /\ pc[t] = "ask"
    /\ asker' = [asker EXCEPT ![t] = t]
    /\ tries' = [tries EXCEPT ![t] = Tries]
    /\ caught' = [caught EXCEPT ![t] = @ \/ halted]
    /\ fresh' = [fresh EXCEPT ![t] = resumed]
    /\ st' = [st EXCEPT ![t] = "pacing"]
    /\ pc' = [pc EXCEPT ![t] = "pace"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   hstate, xfer, cur, got, hint>>

\* The next state of the line for input i in state s. StopMoves FALSE keeps
\* pacing's stop line in its state.
To(s, i) ==
    IF ~StopMoves /\ s = "pacing" /\ i = "stop" THEN "pacing"
    ELSE (CHOOSE l \in T!Lines : l[1] = s /\ l[2] = i)[3]

\* The machine moves by its line for input i: SPEND-TRY and NEXT-TRY on a
\* pick line; a FINAL state ends the request, attempting starts an attempt on
\* the run's next handle, and pacing or pausing starts a wait.
Move(t, i) ==
    LET n == To(st[t], i)
        left == IF n \in Picks THEN tries[t] - 1 ELSE tries[t]
        to == IF n \notin Picks THEN n
              ELSE IF left > 0 THEN "pausing" ELSE "unavailable"
    IN /\ tries' = [tries EXCEPT ![t] = left]
       /\ st' = [st EXCEPT ![t] = to]
       /\ pc' = [pc EXCEPT ![t] = CASE to \in Finals -> "unask"
                                    [] to = "attempting" -> "store"
                                    [] OTHER -> "pace"]
       /\ cur' = [cur EXCEPT ![t] = IF to = "attempting"
                                    THEN <<t, Tries - left + 1>> ELSE None]
       /\ caught' = [caught EXCEPT ![t] = @ /\ to \notin Finals]
       /\ fresh' = [fresh EXCEPT ![t] = @ /\ to \notin Finals]

\* PACED or ONWARD: HALTED-BEFORE? finds the latch set and answers stop, or
\* finds it clear (or unread, mutant) with the wait over and answers go.
Waited(t) ==
    /\ pc[t] = "pace"
    /\ \/ PaceCheck /\ halted /\ Move(t, "stop")
       \/ (~PaceCheck \/ ~halted) /\ Move(t, "go")
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   asker, hstate, xfer, got, hint>>

\* The latch clear (or unread): the pace not over, TASK:WAIT-MS parks.
PacePark(t) ==
    /\ pc[t] = "pace"
    /\ ~PaceCheck \/ ~halted
    /\ pc' = [pc EXCEPT ![t] = "park"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   asker, hstate, xfer, cur, got, tries, hint, st,
                   caught, fresh>>

\* A hint ends the park and is taken; the latch is read again.
Unpark(t) ==
    /\ pc[t] = "park"
    /\ hint[t]
    /\ hint' = [hint EXCEPT ![t] = FALSE]
    /\ pc' = [pc EXCEPT ![t] = "pace"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   asker, hstate, xfer, cur, got, tries, st,
                   caught, fresh>>

\* The pace's end ends the park. Not fair: a pace or pause may outlast any
\* wait for HALT to take effect.
Timeout(t) ==
    /\ pc[t] = "park"
    /\ pc' = [pc EXCEPT ![t] = "pace"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   asker, hstate, xfer, cur, got, tries, hint, st,
                   caught, fresh>>

\* ATTEMPT: OPEN-HANDLE, stored by GET-HANDLE ! without the lock.
Store(t) ==
    /\ pc[t] = "store"
    /\ hstate' = [hstate EXCEPT ![cur[t]] = "live"]
    /\ handle' = [handle EXCEPT ![t] = cur[t]]
    /\ pc' = [pc EXCEPT ![t] = "start"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate,
                   asker, xfer, cur, got, tries, hint, st, caught, fresh>>

\* START-TRANSFER or CURL:STREAM-START: the transfer in flight, a connection.
Start(t) ==
    /\ pc[t] = "start"
    /\ xfer' = [xfer EXCEPT ![cur[t]] = "running"]
    /\ pc' = [pc EXCEPT ![t] = "check"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   asker, hstate, cur, got, tries, hint, st,
                   caught, fresh>>

\* HELD-BODY's and STREAMED's `HALTED? if h CURL:CANCEL then`.
Check(t) ==
    /\ pc[t] = "check"
    /\ xfer' = IF StartCheck /\ halted
               THEN [xfer EXCEPT ![cur[t]] = Cancelled(@)]
               ELSE xfer
    /\ pc' = [pc EXCEPT ![t] = "await"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   asker, hstate, cur, got, tries, hint, st,
                   caught, fresh>>

\* CURL:AWAIT, or RECEIVE's last chunk, collects the transfer's end.
Await(t) ==
    /\ pc[t] = "await"
    /\ xfer[cur[t]] \notin {"idle", "running"}
    /\ got' = [got EXCEPT ![t] = xfer[cur[t]]]
    /\ xfer' = [xfer EXCEPT ![cur[t]] = "idle"]
    /\ pc' = [pc EXCEPT ![t] = "clear"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   asker, hstate, cur, tries, hint, st,
                   caught, fresh>>

\* CLOSE-HANDLE: the run's handle cleared under the lock.
Clear(t) ==
    /\ pc[t] = "clear"
    /\ ClearLocked => Free
    /\ handle' = [handle EXCEPT ![t] = None]
    /\ pc' = [pc EXCEPT ![t] = "free"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate,
                   asker, hstate, xfer, cur, got, tries, hint, st,
                   caught, fresh>>

\* CLOSE-HANDLE: CURL:CLEANUP, after the lock is released.
FreeHandle(t) ==
    /\ pc[t] = "free"
    /\ hstate' = [hstate EXCEPT ![cur[t]] = "freed"]
    /\ pc' = [pc EXCEPT ![t] = "tried"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   asker, xfer, cur, got, tries, hint, st,
                   caught, fresh>>

\* ATTEMPTED: no answer with the latch set is the stop; else a cancelled
\* transfer is this side's (CURLE_ABORTED_BY_CALLBACK, which LOCAL? counts),
\* and a failed one this side's, lost or rejected; an answer is answered or
\* "not now".
TryEnds(t) ==
    IF got[t] = "answered" THEN {"answered"}
    ELSE IF got[t] = "notnow" THEN {"not-now"}
    ELSE IF TriedCheck /\ halted THEN {"stop"}
    ELSE IF got[t] = "cancelled" THEN {"local"}
    ELSE {"lost", "rejected", "local"}

Tried(t) ==
    /\ pc[t] = "tried"
    /\ \E i \in TryEnds(t) : Move(t, i)
    /\ got' = [got EXCEPT ![t] = "none"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   asker, hstate, xfer, hint>>

\* ASK's finally: the asker cleared with atomic!; then RUN-CLOSE.
Unask(t) ==
    /\ pc[t] = "unask"
    /\ asker' = [asker EXCEPT ![t] = None]
    /\ pc' = [pc EXCEPT ![t] = AfterClose]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   hstate, xfer, cur, got, tries, hint, st,
                   caught, fresh>>

\* UNLINKED: the run off OPEN-RUNS under the lock.
Unlink(t) ==
    /\ pc[t] = "unlink"
    /\ Free
    /\ list' = SelectSeq(list, LAMBDA x : x # t)
    /\ rstate' = IF UnlinkFirst THEN [rstate EXCEPT ![t] = "unlinked"]
                 ELSE rstate
    /\ pc' = [pc EXCEPT ![t] = IF UnlinkFirst THEN "release" ELSE "done"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, handle, asker,
                   hstate, xfer, cur, got, tries, hint, st,
                   caught, fresh>>

\* RUNS-RELEASE: the record freed, without the lock.
Release(t) ==
    /\ pc[t] = "release"
    /\ rstate' = [rstate EXCEPT ![t] = "freed"]
    /\ pc' = [pc EXCEPT ![t] = IF UnlinkFirst THEN "done" ELSE "unlink"]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, handle,
                   asker, hstate, xfer, cur, got, tries, hint, st,
                   caught, fresh>>

\* Every step of the task but Timeout.
Step(t) ==
    \/ Open(t) \/ Ask(t)
    \/ Waited(t) \/ PacePark(t) \/ Unpark(t)
    \/ Store(t) \/ Start(t) \/ Check(t) \/ Await(t)
    \/ Clear(t) \/ FreeHandle(t) \/ Tried(t) \/ Unask(t)
    \/ Unlink(t) \/ Release(t)

\* ---- The CURL loop

\* A transfer in flight ends on its own. Not fair: a silent site holds it.
Finish(h) ==
    /\ xfer[h] = "running"
    /\ \E o \in Outcomes : xfer' = [xfer EXCEPT ![h] = o]
    /\ UNCHANGED <<halted, hpc, cursor, hreg, resumed, list, rstate, handle,
                   asker, hstate, pc, cur, got, tries, hint, st,
                   caught, fresh>>

\* ---- HALT and RESUME, from any task

\* HALT: `true HALTED atomic!`. Not fair: HALT may never be asked.
HaltSet ==
    /\ hpc = "idle"
    /\ halted' = TRUE
    /\ hpc' = "lock"
    /\ caught' = [t \in Tasks |-> caught[t] \/ pc[t] \in ReqPhases]
    /\ UNCHANGED <<cursor, hreg, resumed, list, rstate, handle, asker,
                   hstate, xfer, pc, cur, got, tries, hint, st, fresh>>

\* HALT: HANDLE-LOCK TASK:GET, then, while the latch is still set, EACH-HALTED
\* from the head of OPEN-RUNS.
HaltLock ==
    /\ hpc = "lock"
    /\ hpc' = IF halted THEN "wake" ELSE "done"
    /\ cursor' = IF halted THEN 1 ELSE 0
    /\ UNCHANGED <<halted, hreg, resumed, list, rstate, handle, asker,
                   hstate, xfer, pc, cur, got, tries, hint, st,
                   caught, fresh>>

\* RUN-HALTED: the asker read with atomic@ and woken, null included.
HaltWake ==
    LET a == asker[list[cursor]] IN
    /\ hpc = "wake"
    /\ cursor <= Len(list)
    /\ hint' = IF Wake THEN [x \in Tasks |-> hint[x] \/ x = a] ELSE hint
    /\ hpc' = "read"
    /\ UNCHANGED <<halted, cursor, hreg, resumed, list, rstate, handle,
                   asker, hstate, xfer, pc, cur, got, tries, st,
                   caught, fresh>>

\* RUN-HALTED: `r RUN-HANDLE @`.
HaltRead ==
    /\ hpc = "read"
    /\ hreg' = handle[list[cursor]]
    /\ hpc' = "cancel"
    /\ UNCHANGED <<halted, cursor, resumed, list, rstate, handle,
                   asker, hstate, xfer, pc, cur, got, tries, hint, st,
                   caught, fresh>>

\* RUN-HALTED: CURL:CANCEL, E-STATE spared; EACH-HALTED reads `next`.
HaltCancel ==
    /\ hpc = "cancel"
    /\ xfer' = IF hreg # None THEN [xfer EXCEPT ![hreg] = Cancelled(@)]
               ELSE xfer
    /\ hreg' = None
    /\ cursor' = cursor + 1
    /\ hpc' = "wake"
    /\ UNCHANGED <<halted, resumed, list, rstate, handle, asker,
                   hstate, pc, cur, got, tries, hint, st, caught, fresh>>

\* HALT's finally: HANDLE-LOCK TASK:RELEASE at the list's end.
HaltRelease ==
    /\ hpc = "wake"
    /\ cursor > Len(list)
    /\ hpc' = "done"
    /\ cursor' = 0
    /\ UNCHANGED <<halted, hreg, resumed, list, rstate, handle, asker,
                   hstate, xfer, pc, cur, got, tries, hint, st,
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
    /\ UNCHANGED <<hpc, cursor, hreg, list, rstate, handle, asker,
                   hstate, xfer, pc, cur, got, tries, hint, st, fresh>>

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
    /\ asker \in [Tasks -> Tasks \cup {None}]
    /\ hstate \in [Handles -> {"none", "live", "freed"}]
    /\ xfer \in [Handles -> XStates]
    /\ pc \in [Tasks -> PCs]
    /\ cur \in [Tasks -> Handles \cup {None}]
    /\ got \in [Tasks -> Outcomes \cup {"cancelled", "none"}]
    /\ tries \in [Tasks -> 0..Tries]
    /\ hint \in [Tasks -> BOOLEAN]
    /\ st \in [Tasks -> {"none"} \cup MStates \cup Finals]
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
              => \/ st'[t] = "stopped"
                 \/ st'[t] = "answered" /\ got[t] = "answered"
                 \/ st'[t] = "unavailable" /\ got[t] = "notnow"]_vars

\* HALT cancels no transfer of a request asked after RESUME.
ResumeSpares == [][(hpc = "cancel" /\ hpc' = "wake" /\ hreg # None /\ fresh[hreg[1]])
                    => xfer'[hreg] = xfer[hreg]]_vars

=============================================================================
