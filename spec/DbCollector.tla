----------------------------- MODULE DbCollector -----------------------------
\* DB's collector task (src/lib/db.f GC-WORK), which START-GC or
\* START-GC-WITH runs for one DB:database, with the writers that signal it
\* (GC-SIGNAL, at the end of each WRITE), the tasks that ask it for a
\* collection (REQUEST-GC, which GC-SIGNAL calls) and the task that stops it
\* (STOP-GC). START-GC-ON publishes the task (DATABASE-GC-TASK) before it
\* activates it, so a writer may signal it before its first pass: the store
\* lands, and the wake posts nothing to a task that does not run yet. Each
\* pass of its loop is maintaining, then collecting, then waiting; stopping
\* ends it:
\*
\*  - The head reads STOP-GC's flag and ends the task once it is set.
\*  - Maintaining runs the maintenance callback, in scheduled mode only, on
\*    a new UTC day or while its last answer said more work is left.
\*  - Collecting runs GC-ATTEMPT on the first pass, after a stale attempt,
\*    or when GC-DUE? takes the request flag; GC-DUE? runs on every pass and
\*    takes the flag in one atomic-cas, 1 to 0.
\*  - Waiting is skipped while the flag is set; otherwise it parks: for
\*    10 ms after a stale attempt or while maintenance has more, or until
\*    the ordinary idle poll or the earlier UTC day in scheduled mode.
\*    With a retirement pending it may wait until its earlier deadline.
\*    The model projects the ordinary request/wake path: the poll's
\*    additional retirement input and deadline are not modeled here.
\*
\* GC-SIGNAL stores 1 into the flag (atomic!), then TASK:WAKEs the
\* collector: two steps, between which anything may run. STOP-GC stores its
\* flag, then TASK:HALT (the CAS that marks the task, then the hint of its
\* park), then TASK:WAKE.
\*
\* The park holds at most one hint (TaskPark.tla; task.f's PARK-HINT,
\* TASK-STOP and TASK-WAKE): a WAKE sets the hint of a task that runs, and
\* changes nothing while it is set or for a task that does not run yet or
\* has ended; a WAIT takes the hint whoever set it, blocking while there is
\* none. Its take and its clear are one step here: a WAKE between them
\* changes nothing, as it would just before the take, and its state change
\* is read after the clear either way. A WAKE's CAS and its post are one
\* step too: while the post is in flight a WAIT blocks and another WAKE
\* changes nothing, as after it, and the waker goes on to post (TaskPark's
\* Spec). So a hint set before the collector parks is kept, and two WAKEs
\* before a WAIT leave one hint; a hint may be a stray (GRANT's wake that
\* AWAIT left, a skipped wait's); and a TASK:WAIT elsewhere in the task,
\* AWAIT's in the callback's or the collection's write, may take the hint,
\* GC-SIGNAL's included. AWAIT calls 0 TASK:HALT-UNWIND before every wait,
\* so a halted collector's write takes at most the one hint that ends the
\* wait the halt found it in, then unwinds: Unwind stands for both, since
\* no hint is read after it. A halt ends the pass at the first TASK:PAUSE
\* or TASK:HALT-UNWIND the callback or a write reaches, and MAINTAIN's
\* catch never resumes it.
\*
\* Left out: the store, the turn (DbTurn.tla) and what a collection does;
\* the coalesced retirement flag, its deadline and advisory peer marker;
\* GC-SIGNAL's throttle (GC-NEXT), which decides only whether a write
\* signals; which day it is, so a scheduled pass may maintain on any pass;
\* an activation that fails, after which no pass runs; a second run of the
\* task.
EXTENDS Naturals

\* Signals: the REQUEST-GCs sent, GC-SIGNAL's or a caller's own. Strays: the
\* stray WAKEs sent.
\* Skip and ReadStop are TRUE in the code, ByWake FALSE; each other value is
\* a control (see DbCollector-*.cfg).
CONSTANTS Signals, Strays, Skip, ByWake, ReadStop

\* cpc: the collector's place: "new" is published but not yet activated;
\* "head" reads the stop flag; "maint" runs the
\* callback; "take" is GC-DUE?; "attempt" runs GC-ATTEMPT; "check" tests the
\* flag before waiting; "park" waits; "ended" after GC-WORK returns.
\* scheduled: START-GC-WITH's mode, fixed for the run. retry: the last
\* attempt was stale (TRUE on the first pass). more: the callback's last
\* answer. woke: the last park took a hint (read only by the ByWake control).
\* unset, posting: signals not yet sent, and sent with their wake not yet
\* posted. spc: STOP-GC's place: "idle" before it, "flagged" after its
\* store, "marked" after TASK:HALT's CAS, "halted" after its hint, "done"
\* after its TASK:WAKE. halted: the CAS found the task running.
\* owed: a signal was sent since the last collection began (a ghost).
VARIABLES cpc, scheduled, flag, retry, more, woke, hint, unset, posting,
          strays, spc, halted, owed
vars == <<cpc, scheduled, flag, retry, more, woke, hint, unset, posting,
          strays, spc, halted, owed>>

Places == {"new", "head", "maint", "take", "attempt", "check", "park", "ended"}

stop == spc # "idle"

\* A WAKE sets the hint of a task that runs, and leaves the hint of one that
\* does not run yet or has ended.
Wake(h) == IF cpc \in {"new", "ended"} THEN h ELSE 1

TypeOK ==
    /\ cpc \in Places
    /\ scheduled \in BOOLEAN
    /\ flag \in {0, 1}
    /\ retry \in BOOLEAN
    /\ more \in BOOLEAN
    /\ woke \in BOOLEAN
    /\ hint \in 0..1
    /\ unset \in 0..Signals
    /\ posting \in 0..Signals
    /\ unset + posting <= Signals
    /\ strays \in 0..Strays
    /\ spc \in {"idle", "flagged", "marked", "halted", "done"}
    /\ halted \in BOOLEAN
    /\ owed \in BOOLEAN

Init ==
    /\ cpc = "new"
    /\ scheduled \in BOOLEAN
    /\ flag = 0
    /\ retry = TRUE
    /\ more = FALSE
    /\ woke = FALSE
    /\ hint = 0
    /\ unset = Signals
    /\ posting = 0
    /\ strays = Strays
    /\ spc = "idle"
    /\ halted = FALSE
    /\ owed = FALSE

\* START-GC-ON's TASK:ACTIVATE-WITH, after it published the task: the first
\* pass begins. The activation drains the park before the task runs; a WAKE
\* before it posts nothing (Wake).
Start ==
    /\ cpc = "new"
    /\ cpc' = "head"
    /\ UNCHANGED <<scheduled, flag, retry, more, woke, hint, unset, posting,
                   strays, spc, halted, owed>>

\* The head: the stop flag ends the task (ReadStop FALSE never reads it);
\* else a scheduled pass maintains while the last answer said more, and on
\* a new day, which may be any pass; else it goes to GC-DUE?.
Head ==
    /\ cpc = "head"
    /\ IF stop /\ ReadStop
       THEN cpc' = "ended"
       ELSE IF scheduled
            THEN cpc' \in IF more THEN {"maint"} ELSE {"maint", "take"}
            ELSE cpc' = "take"
    /\ UNCHANGED <<scheduled, flag, retry, more, woke, hint, unset, posting,
                   strays, spc, halted, owed>>

\* MAINTAIN returns the callback's answer, or false when it threw.
MaintEnd ==
    /\ cpc = "maint"
    /\ cpc' = "take"
    /\ more' \in BOOLEAN
    /\ UNCHANGED <<scheduled, flag, retry, woke, hint, unset, posting,
                   strays, spc, halted, owed>>

\* GC-DUE? takes the flag in one atomic-cas; the pass collects on the first
\* pass, after a stale attempt or for a taken request (ByWake TRUE also
\* after a park that took a hint, as the code before the flag did). A
\* collection that begins sees every write signalled before it.
Take ==
    /\ cpc = "take"
    /\ flag' = 0
    /\ woke' = FALSE
    /\ IF retry \/ flag = 1 \/ (ByWake /\ woke)
       THEN cpc' = "attempt" /\ owed' = FALSE
       ELSE cpc' = "check" /\ UNCHANGED owed
    /\ UNCHANGED <<scheduled, retry, more, hint, unset, posting, strays,
                   spc, halted>>

\* GC-ATTEMPT answers whether the attempt was stale.
AttemptEnd ==
    /\ cpc = "attempt"
    /\ cpc' = "check"
    /\ retry' \in BOOLEAN
    /\ UNCHANGED <<scheduled, flag, more, woke, hint, unset, posting,
                   strays, spc, halted, owed>>

\* A set flag skips the wait (Skip FALSE always parks). A pass that did not
\* collect left retry FALSE.
Check ==
    /\ cpc = "check"
    /\ cpc' = IF flag = 1 /\ Skip THEN "head" ELSE "park"
    /\ UNCHANGED <<scheduled, flag, retry, more, woke, hint, unset, posting,
                   strays, spc, halted, owed>>

\* The park takes the hint, whoever set it.
ParkHint ==
    /\ cpc = "park" /\ hint = 1
    /\ hint' = 0
    /\ cpc' = "head"
    /\ woke' = ByWake
    /\ UNCHANGED <<scheduled, flag, retry, more, unset, posting, strays,
                   spc, halted, owed>>

\* The 10 ms WAIT-MS times out, taking no hint.
ParkShort ==
    /\ cpc = "park" /\ (retry \/ more)
    /\ cpc' = "head"
    /\ UNCHANGED <<scheduled, flag, retry, more, woke, hint, unset, posting,
                   strays, spc, halted, owed>>

\* The ordinary idle poll or next UTC day times out; it is not fair,
\* so no property rests on a timeout. This models no additional retired input.
ParkDay ==
    /\ cpc = "park" /\ ~(retry \/ more)
    /\ cpc' = "head"
    /\ UNCHANGED <<scheduled, flag, retry, more, woke, hint, unset, posting,
                   strays, spc, halted, owed>>

\* A halt unwinds the callback or the collection at its first TASK:PAUSE or
\* TASK:HALT-UNWIND, through GC-WORK, and the task ends.
Unwind ==
    /\ cpc \in {"maint", "attempt"} /\ halted
    /\ cpc' = "ended"
    /\ UNCHANGED <<scheduled, flag, retry, more, woke, hint, unset, posting,
                   strays, spc, halted, owed>>

\* A TASK:WAIT elsewhere in the task, AWAIT's in a write of the callback or
\* the collection, takes the hint. A halted collector's AWAIT takes at most the
\* hint that ends its current wait, then unwinds, which Unwind stands for.
Elsewhere ==
    /\ cpc \in {"maint", "attempt"} /\ ~halted /\ hint = 1
    /\ hint' = 0
    /\ UNCHANGED <<cpc, scheduled, flag, retry, more, woke, unset, posting,
                   strays, spc, halted, owed>>

\* REQUEST-GC's store: 1 into the flag, at any point once the task is
\* published, from any task, the collector's own in the callback too.
Signal ==
    /\ unset > 0
    /\ unset' = unset - 1 /\ posting' = posting + 1
    /\ flag' = 1
    /\ owed' = TRUE
    /\ UNCHANGED <<cpc, scheduled, retry, more, woke, hint, strays, spc,
                   halted>>

\* REQUEST-GC's TASK:WAKE, after its store.
Post ==
    /\ posting > 0
    /\ posting' = posting - 1
    /\ hint' = Wake(hint)
    /\ UNCHANGED <<cpc, scheduled, flag, retry, more, woke, unset, strays,
                   spc, halted, owed>>

\* A stray WAKE: GRANT's that AWAIT left, or another one, to a task that runs.
Stray ==
    /\ strays > 0 /\ cpc \notin {"new", "ended"}
    /\ strays' = strays - 1
    /\ hint' = 1
    /\ UNCHANGED <<cpc, scheduled, flag, retry, more, woke, unset, posting,
                   spc, halted, owed>>

\* STOP-GC: its flag; TASK:HALT's CAS, which marks a task that runs; the
\* halt's hint, set only after a CAS that marked; its TASK:WAKE. STOP-GC is
\* called after START-GC-ON returns.
Flag ==
    /\ spc = "idle" /\ cpc # "new" /\ spc' = "flagged"
    /\ UNCHANGED <<cpc, scheduled, flag, retry, more, woke, hint, unset,
                   posting, strays, halted, owed>>

Mark ==
    /\ spc = "flagged" /\ spc' = "marked"
    /\ halted' = (cpc # "ended")
    /\ UNCHANGED <<cpc, scheduled, flag, retry, more, woke, hint, unset,
                   posting, strays, owed>>

HaltPost ==
    /\ spc = "marked" /\ spc' = "halted"
    /\ hint' = IF halted THEN Wake(hint) ELSE hint
    /\ UNCHANGED <<cpc, scheduled, flag, retry, more, woke, unset, posting,
                   strays, halted, owed>>

StopWake ==
    /\ spc = "halted" /\ spc' = "done"
    /\ hint' = Wake(hint)
    /\ UNCHANGED <<cpc, scheduled, flag, retry, more, woke, unset, posting,
                   strays, halted, owed>>

\* The collector's own steps, and STOP-GC's once called: weakly fair in
\* LiveSpec. Signals, strays, waits elsewhere, the day's timeout and the
\* call of STOP-GC are not fair.
CStep == Start \/ Head \/ MaintEnd \/ Take \/ AttemptEnd \/ Check \/ ParkHint
         \/ ParkShort \/ Unwind
SStep == Mark \/ HaltPost \/ StopWake

Next == \/ CStep \/ ParkDay \/ Elsewhere
        \/ Signal \/ Post \/ Stray
        \/ Flag \/ SStep

Spec == Init /\ [][Next]_vars
LiveSpec == Spec /\ WF_vars(CStep) /\ WF_vars(Post) /\ WF_vars(SStep)

\* No two collections for one signal: a collection begins only on the first
\* pass, after a stale attempt, or for a signal sent since the last one
\* began.
Once == [][cpc = "take" /\ cpc' = "attempt" => retry \/ owed]_vars

\* No request is lost: every signal is followed by a collection that begins
\* after it, unless STOP-GC has been called.
Delivered == owed ~> (~owed \/ stop)

\* STOP-GC ends the collector from every state.
Stops == stop ~> cpc = "ended"
=============================================================================
