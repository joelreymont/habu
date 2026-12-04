------------------------------- MODULE PgPipe -------------------------------
\* One WITH-PIPELINE (src/lib/pg.f) as RUN-PIPE runs it and its DRAIN-PIPE
\* table moves it, with its owner task and the server. The owner reserves a
\* result for each of its n statements (PIPE-OPEN, PIPE-RESERVE), enters
\* pipeline mode (PIPE-SEND: PIPE-PHASE piped, PIPE-ARM's send), sends each
\* statement (SEND-ONE) and one Sync, then drains: each action named after a
\* line of the table reads libpq's next answer (NEXT-ANSWER) and runs that
\* line. Leave is the FINAL row's LEAVE-PIPELINE, Hand DELIVER's HAND, and
\* Return the finally's PIPE-END after DELIVER, which retires every result
\* still reserved (RETIRE-RESERVED).
\*
\* The server answers the statements in order once each is sent, each with
\* one result, kept or failed, then the NULL that ends it; after a failure
\* it answers every later statement PGRES_PIPELINE_ABORTED and its NULL, and
\* the Sync PGRES_PIPELINE_SYNC alone. With no failure the Sync's implicit
\* commit may fail, a deferred constraint: its error, a NULL, then the Sync.
\* Exit is a halt, a throw, the deadline or a lost connection at any point
\* of the owner's run, the body's throw included: PIPE-END closes a
\* connection in pipeline mode by FINISH-SLOT; before it, only the arena
\* goes; after LEAVE-PIPELINE, nothing. OutOfStep is a read the code
\* answers by PIPE-LOST: an answer against the table's order, or a NULL
\* with no result kept (STORE). A CANCEL from another task, what the
\* server does after the close and transaction status are left out:
\* rollback is the caller's.
EXTENDS Naturals, Sequences

CONSTANT N

Running == {"opening", "staged", "sending", "draining", "delivering"}
Done == {"returned", "unwound"}
Drains == {"reading", "skipping", "syncing", "failing", "synced"}
Answers == {"ok", "err", "aborted", "ended", "sync"}

\* owner: where the owner's run is: opening in PIPE-OPEN, staged once every
\* result is reserved, sending, draining, delivering after LEAVE-PIPELINE,
\* then returned or unwound. n: the statements, chosen at the start. phase:
\* PIPE-PHASE. conn: the exchange, idle, pending in pipeline mode, or
\* closed. sent, synced: the statements and the Sync sent. served, answer,
\* sync: the server's answers so far, per statement and to the Sync. wire:
\* libpq's answers not read yet, a result being "ok" or "err". drain, head,
\* last, failed: DRAIN-PIPE's state, PIPE-HEAD (statements ended),
\* DRAIN-LAST and PIPE-FAILED (0 for NO-FAILURE, n + 1 for the Sync's). res:
\* each statement's reserved result, none, reserved, holding ok or err, or
\* cleared. seen: what the body was handed, in order, as <<origin,
\* statement, result>>.
VARIABLES owner, n, phase, conn, sent, synced, served, answer, sync, wire,
          drain, head, last, failed, res, seen
vars == <<owner, n, phase, conn, sent, synced, served, answer, sync, wire,
          drain, head, last, failed, res, seen>>

Init ==
    /\ owner = "opening"
    /\ n \in 1..N
    /\ phase = "preparing"
    /\ conn = "idle"
    /\ sent = 0
    /\ synced = FALSE
    /\ served = 0
    /\ answer = [i \in 1..N |-> "none"]
    /\ sync = "none"
    /\ wire = <<>>
    \* RUN-PIPE's NEXT-HEAD with no statement read: a pipeline sends one.
    /\ drain = "reading"
    /\ head = 0
    /\ last = "none"
    /\ failed = 0
    /\ res = [i \in 1..N |-> "none"]
    /\ seen = <<>>

\* The drain-event NEXT-ANSWER makes of an answer.
Ev(a) == IF a \in {"ok", "err"} THEN "kept" ELSE a

Retire(r) == [i \in 1..N |-> IF r[i] = "none" THEN "none" ELSE "cleared"]

Server == <<served, answer, sync>>
Drained == <<drain, head, last, failed>>

\* ---- The owner's run

Reserve ==
    /\ owner = "opening"
    /\ owner' = "staged"
    /\ res' = [i \in 1..N |-> IF i <= n THEN "reserved" ELSE "none"]
    /\ UNCHANGED <<n, phase, conn, sent, synced, wire, seen>>
    /\ UNCHANGED Server /\ UNCHANGED Drained

Enter ==
    /\ owner = "staged"
    /\ owner' = "sending"
    /\ phase' = "piped"
    /\ conn' = "pending"
    /\ UNCHANGED <<n, sent, synced, wire, res, seen>>
    /\ UNCHANGED Server /\ UNCHANGED Drained

SendOne ==
    /\ owner = "sending"
    /\ sent < n
    /\ sent' = sent + 1
    /\ UNCHANGED <<owner, n, phase, conn, synced, wire, res, seen>>
    /\ UNCHANGED Server /\ UNCHANGED Drained

SendSync ==
    /\ owner = "sending"
    /\ sent = n
    /\ synced' = TRUE
    /\ owner' = "draining"
    /\ UNCHANGED <<n, phase, conn, sent, wire, res, seen>>
    /\ UNCHANGED Server /\ UNCHANGED Drained

\* ---- The drain: NEXT-ANSWER takes the wire's head, then the line runs.

Reads(d, e) ==
    /\ owner = "draining"
    /\ wire # <<>>
    /\ drain = d
    /\ Ev(Head(wire)) = e
    /\ wire' = Tail(wire)

Kept == UNCHANGED <<owner, n, phase, conn, sent, synced, res,
                    seen>> /\ UNCHANGED Server

NextHead(h) == IF h < n THEN "reading" ELSE "syncing"

\* reading kept: DRAIN-STEP keeps the result in DRAIN-LAST.
Keep ==
    /\ Reads("reading", "kept")
    /\ last' = Head(wire)
    /\ UNCHANGED <<drain, head, failed>> /\ Kept

Abort ==
    /\ Reads("reading", "aborted")
    /\ drain' = "skipping"
    /\ UNCHANGED <<head, last, failed>> /\ Kept

\* STORE then NEXT-HEAD.
Store ==
    /\ Reads("reading", "ended")
    /\ last # "none"
    /\ res' = [res EXCEPT ![head + 1] = last]
    /\ failed' = IF last = "err" /\ failed = 0 THEN head + 1 ELSE failed
    /\ head' = head + 1
    /\ last' = "none"
    /\ drain' = NextHead(head + 1)
    /\ UNCHANGED <<owner, n, phase, conn, sent, synced, seen>>
    /\ UNCHANGED Server

\* SKIP then NEXT-HEAD.
Skip ==
    /\ Reads("skipping", "ended")
    /\ head' = head + 1
    /\ drain' = NextHead(head + 1)
    /\ UNCHANGED <<last, failed>> /\ Kept

SyncKept ==
    /\ Reads("syncing", "kept")
    /\ drain' = "failing"
    /\ last' = Head(wire)
    /\ UNCHANGED <<head, failed>> /\ Kept

Synced ==
    /\ Reads("syncing", "sync")
    /\ drain' = "synced"
    /\ UNCHANGED <<head, last, failed>> /\ Kept

FailEnd ==
    /\ Reads("failing", "ended")
    /\ UNCHANGED <<drain, head, last, failed>> /\ Kept

\* SYNC-FAILED: the Sync's error takes the last statement's slot.
SyncFailed ==
    /\ Reads("failing", "sync")
    /\ drain' = "synced"
    /\ res' = [res EXCEPT ![n] = last]
    /\ last' = "none"
    /\ failed' = n + 1
    /\ UNCHANGED <<owner, n, phase, conn, sent, synced, head, seen>>
    /\ UNCHANGED Server

InStep ==
    {<<"reading", "kept">>, <<"reading", "aborted">>, <<"skipping", "ended">>,
     <<"syncing", "kept">>, <<"syncing", "sync">>, <<"failing", "ended">>,
     <<"failing", "sync">>}

\* PIPE-END in pipeline mode: FINISH-SLOT closes the connection with no
\* cancel and clears DRAIN-LAST, RETIRE-RESERVED clears every result.
Closes ==
    /\ conn' = "closed"
    /\ wire' = <<>>
    /\ last' = "none"
    /\ res' = Retire(res)
    /\ owner' = "unwound"
    /\ UNCHANGED <<n, phase, sent, synced, seen>> /\ UNCHANGED Server
    /\ UNCHANGED <<drain, head, failed>>

\* A read the code answers by PIPE-LOST.
OutOfStep ==
    /\ owner = "draining"
    /\ wire # <<>>
    /\ LET e == Ev(Head(wire)) IN
          \/ <<drain, e>> \notin InStep \cup {<<"reading", "ended">>}
          \/ <<drain, e>> = <<"reading", "ended">> /\ last = "none"
    /\ Closes

Read ==
    \/ Keep \/ Abort \/ Store \/ Skip \/ SyncKept \/ Synced \/ FailEnd
    \/ SyncFailed \/ OutOfStep

Leave ==
    /\ owner = "draining"
    /\ drain = "synced"
    /\ owner' = "delivering"
    /\ phase' = "synced"
    /\ conn' = "idle"
    /\ UNCHANGED <<n, sent, synced, wire, res, seen>>
    /\ UNCHANGED Server /\ UNCHANGED Drained

\* DELIVER hands every statement's result in order, or the first failure.
Due == IF failed = 0 THEN n ELSE 1
Handed == IF failed = 0 THEN Len(seen) + 1
          ELSE IF failed = n + 1 THEN n ELSE failed
Origin == IF failed = n + 1 THEN "sync" ELSE "statement"

\* HAND and the body: RESULT-SCOPE clears the result as the body ends.
Hand ==
    /\ owner = "delivering"
    /\ Len(seen) < Due
    /\ seen' = Append(seen,
                  <<Origin, IF Origin = "sync" THEN 0 ELSE Handed,
                    res[Handed]>>)
    /\ res' = [res EXCEPT ![Handed] = "cleared"]
    /\ UNCHANGED <<owner, n, phase, conn, sent, synced, wire>>
    /\ UNCHANGED Server /\ UNCHANGED Drained

Return ==
    /\ owner = "delivering"
    /\ Len(seen) = Due
    /\ owner' = "returned"
    /\ res' = Retire(res)
    /\ UNCHANGED <<n, phase, conn, sent, synced, wire, seen>>
    /\ UNCHANGED Server /\ UNCHANGED Drained

\* A halt, throw, deadline or lost connection: PIPE-END by PIPE-PHASE.
Exit ==
    /\ owner \in Running
    /\ IF phase = "piped"
       THEN Closes
       ELSE /\ owner' = "unwound"
            /\ res' = Retire(res)
            /\ UNCHANGED <<n, phase, conn, sent, synced, wire>>
            /\ UNCHANGED <<seen>> /\ UNCHANGED Server
            /\ UNCHANGED Drained

\* ---- The server

Failure == \E j \in 1..served : answer[j] = "err"

Answer ==
    /\ conn # "closed"
    /\ served < sent
    /\ served' = served + 1
    /\ IF Failure
       THEN /\ answer' = [answer EXCEPT ![served + 1] = "aborted"]
            /\ wire' = wire \o <<"aborted", "ended">>
       ELSE \E a \in {"ok", "err"} :
            /\ answer' = [answer EXCEPT ![served + 1] = a]
            /\ wire' = wire \o <<a, "ended">>
    /\ UNCHANGED <<owner, n, phase, conn, sent, synced, sync, res>>
    /\ UNCHANGED <<seen>> /\ UNCHANGED Drained

AnswerSync ==
    /\ conn # "closed"
    /\ synced
    /\ served = n
    /\ sync = "none"
    /\ IF Failure
       THEN /\ sync' = "done"
            /\ wire' = wire \o <<"sync">>
       ELSE \/ /\ sync' = "done"
               /\ wire' = wire \o <<"sync">>
            \/ /\ sync' = "err"
               /\ wire' = wire \o <<"err", "ended", "sync">>
    /\ UNCHANGED <<owner, n, phase, conn, sent, synced, served>>
    /\ UNCHANGED <<answer, res, seen>> /\ UNCHANGED Drained

\* A run that has ended takes no more steps.
Ended == owner \in Done /\ UNCHANGED vars

Owner ==
    Reserve \/ Enter \/ SendOne \/ SendSync \/ Read \/ Leave \/ Hand \/ Return

Next == Owner \/ Exit \/ Answer \/ AnswerSync \/ Ended

Spec ==
    /\ Init /\ [][Next]_vars
    /\ WF_vars(Owner)
    /\ WF_vars(Answer \/ AnswerSync)

TypeOK ==
    /\ owner \in Running \cup Done
    /\ n \in 1..N
    /\ phase \in {"preparing", "piped", "synced"}
    /\ conn \in {"idle", "pending", "closed"}
    /\ sent \in 0..n /\ synced \in BOOLEAN /\ served \in 0..sent
    /\ answer \in [1..N -> {"none", "ok", "err", "aborted"}]
    /\ sync \in {"none", "done", "err"}
    /\ wire \in Seq(Answers)
    /\ drain \in Drains /\ head \in 0..n /\ last \in {"none", "ok", "err"}
    /\ failed \in 0..n + 1
    /\ res \in [1..N -> {"none", "reserved", "ok", "err", "cleared"}]

\* The body is handed results only after the Sync's result.
SeenAfterSync == seen # <<>> => drain = "synced" /\ phase = "synced"

\* What the server's answers have the body see: each statement's result in
\* order, or only the first failure, a statement's or the Sync's.
FirstErr ==
    IF \E i \in 1..n : answer[i] = "err"
    THEN CHOOSE i \in 1..n : answer[i] = "err" /\
             \A j \in 1..i - 1 : answer[j] # "err"
    ELSE 0
Want ==
    IF FirstErr > 0 THEN <<<<"statement", FirstErr, "err">>>>
    ELSE IF sync = "err" THEN <<<<"sync", 0, "err">>>>
    ELSE [i \in 1..n |-> <<"statement", i, "ok">>]

\* The body sees a prefix of what it should, and all of it on a return.
SeenInOrder ==
    /\ Len(seen) <= Len(Want)
    /\ \A k \in 1..Len(seen) : seen[k] = Want[k]
    /\ owner = "returned" => seen = Want

\* After a failure no later statement's result is kept.
NoKeptAfterFailure ==
    [][\A j \in 1..N :
          res[j] = "reserved" /\ res'[j] \in {"ok", "err"} => failed = 0]_vars

\* An exit in pipeline mode closes the connection; one before it or after
\* it leaves the connection idle.
ExitLeaves ==
    CASE phase = "piped" -> conn' = "closed"
      [] phase = "preparing" -> conn' = "idle"
      [] phase = "synced" -> conn' = "idle"
ExitCloses ==
    [][(owner \in Running /\ owner' = "unwound") => ExitLeaves]_vars

\* Every reserved result is cleared at the end, delivered or not, and so is
\* DRAIN-LAST.
ResultsCleared ==
    owner \in Done =>
        /\ \A i \in 1..N : res[i] \in {"none", "cleared"}
        /\ last = "none"

\* Every run ends, synced or closed: out of pipeline mode with the
\* connection idle, or closed.
Ends == <>(owner \in Done)
EndsSyncedOrClosed ==
    owner \in Done =>
        \/ conn = "closed"
        \/ conn = "idle" /\ phase \in {"preparing", "synced"}

\* libpq's answers never go against the drain's order.
NoOutOfStep == [][~OutOfStep]_vars
=============================================================================
