------------------------------- MODULE PgPipe -------------------------------
\* The flights of one session's WITH-PIPELINE or WITH-KEPT-PIPELINE
\* (src/lib/pg.f) as RUN-PIPE runs each and its DRAIN-PIPE table moves it,
\* with the owner task, the session's statements and the server. The owner
\* reserves a result for each of its m statements (PIPE-OPEN, PIPE-RESERVE),
\* enters pipeline mode (PIPE-SEND: PIPE-PHASE piped, PIPE-ARM's send), sends
\* each of its n sends (SEND-ONE) and one Sync, then drains: each action
\* named after a line of the table reads libpq's next answer (NEXT-ANSWER)
\* and runs that line. Leave is the FINAL row's LEAVE-PIPELINE, Hand
\* DELIVER's HAND, and Return the finally's PIPE-END after DELIVER, which
\* retires every result still reserved (RETIRE-RESERVED). Flight starts the
\* next flight on a session at rest.
\*
\* A WITH-PIPELINE statement is one unnamed send. A kept flight sends a
\* statement whose text the session does not hold as a Parse then a
\* Bind+Execute, a held one, or one Parsed earlier in the flight, as a
\* Bind+Execute alone; a flight that Parses examines held entries and sends
\* a Close for each it releases. Every kept flight also sends a Close of each
\* to-close name. These Closes go ahead of every other send. The session
\* holds the client's map, a text's entry unheld, parsing, held or closing
\* under a name, and the to-close set; the server holds its set of names. A
\* held name whose Bind+Execute reads an error leaves the map for the
\* to-close set and is never bound again; a Close that reads COMMAND_OK
\* removes its name from the set, a failed or skipped one keeps it. A name
\* is a text and one of two generations: a Parse takes the generation its
\* text has not in the to-close set, which ParseFresh shows no server
\* statement holds, as the code's session counter gives a name nobody
\* holds. A sweep releases no text its own flight binds and examines two
\* entries for each Parse its flight stages; when each was last used is left
\* out.
\*
\* The server answers the sends in order once each is sent, each with one
\* result, kept or failed, then the NULL that ends it; a Bind+Execute of a
\* name it lacks or has invalidated fails, and a Parse that succeeds holds
\* its name, whatever fails later. After a failure it answers every later
\* send PGRES_PIPELINE_ABORTED and its NULL, and the Sync
\* PGRES_PIPELINE_SYNC alone. With no failure the Sync's implicit commit may
\* fail, a deferred constraint: its error, a NULL, then the Sync. At any
\* step the environment may remove a server statement (DEALLOCATE,
\* DISCARD) or invalidate one (a result type change), so its every later
\* Execute fails. Exit is a halt, a throw, the deadline or a lost connection
\* at any point of the owner's run, the body's throw included: PIPE-END
\* closes a connection in pipeline mode by FINISH-SLOT; before it, only the
\* arena goes; after LEAVE-PIPELINE, nothing. OutOfStep is a read the code
\* answers by PIPE-LOST: an answer against the table's order, or a NULL
\* with no result kept (STORE). Reset is the pool's RESET-SESSION at rest.
\* Errs bounds the failures the server makes up, Exits the exits and
\* Lapses the environment's removals and invalidations, so a behaviour has
\* finitely many and the liveness properties can hold. A CANCEL from
\* another task, what the server does after the close and transaction
\* status are left out: rollback is the caller's.
EXTENDS Naturals, Sequences, FiniteSets

CONSTANTS N, Texts, Errs, Exits, Lapses

Running == {"opening", "staged", "sending", "draining", "delivering"}
Done == {"returned", "unwound"}
Drains == {"reading", "skipping", "syncing", "failing", "synced"}
Answers == {"ok", "err", "aborted", "ended", "sync"}
\* A drop is the Close of a to-close name, a close a sweep's.
Kinds == {"unnamed", "parse", "bind", "close", "drop"}
Entries == {"unheld", "parsing", "held", "closing"}
Names == Texts \X {0, 1}

\* The Closes, then a Parse and a Bind+Execute per statement.
MaxSends == 2 * N + 2 + Cardinality(Names)

\* owner: where the owner's run is: opening in PIPE-OPEN, staged once every
\* result is reserved, sending, draining, delivering after LEAVE-PIPELINE,
\* then returned or unwound. m: the statements, chosen as the flight starts.
\* sends: what PIPE-OPEN stages for them, each a kind, its statement (0 for
\* a Close), its text and its name. prior: the names the session held as
\* the flight started. phase: PIPE-PHASE. conn: the exchange, idle, pending
\* in pipeline mode, or closed. sent, synced: the sends and the Sync sent.
\* served, answer, sync: the server's answers so far, per send and to the
\* Sync. wire: libpq's answers not read yet, a result being "ok" or "err".
\* drain, head, last, failed: DRAIN-PIPE's state, PIPE-HEAD (sends ended),
\* DRAIN-LAST and PIPE-FAILED (0 for NO-FAILURE, the failed statement, m + 1
\* for the Sync's or a Close's). res: each statement's reserved result,
\* none, reserved, holding ok or err, or cleared. seen: what the body was
\* handed, in order, as <<origin, statement, result>>. map, toclose: each
\* text's entry and generation in the client's map, and the session's
\* to-close names. srv, stale: the names the server holds and those it has
\* invalidated. lost: the names the environment removed that no Close has
\* reached since. errs, exits, lapses: what the bounds allow, spent.
VARIABLES owner, m, sends, prior, phase, conn, sent, synced, served,
          answer, sync, wire, drain, head, last, failed, res, seen, map,
          toclose, srv, stale, lost, errs, exits, lapses
vars == <<owner, m, sends, prior, phase, conn, sent, synced, served,
          answer, sync, wire, drain, head, last, failed, res, seen, map,
          toclose, srv, stale, lost, errs, exits, lapses>>

\* PIPE-COUNT: the sends DRAIN-PIPE ends one by one.
n == Len(sends)

Free == [st |-> "unheld", g |-> 0]
Unheld == [t \in Texts |-> Free]

HeldTexts == {t \in Texts : map[t].st = "held"}
\* A Parse's generation: the one not to-close.
NewGen(t) == IF <<t, 0>> \in toclose THEN 1 ELSE 0
Name(t) == <<t, IF map[t].st = "unheld" THEN NewGen(t) ELSE map[t].g>>
HeldNames == {Name(t) : t \in HeldTexts}

\* The sends of statements i to k, texts txt, a kept flight or not; parsed
\* the texts it Parses before statement i.
RECURSIVE Plan(_, _, _, _, _)
Plan(i, k, txt, kept, parsed) ==
    IF i > k THEN <<>>
    ELSE LET t == txt[i]
             bind == [kind |-> "bind", stmt |-> i, text |-> t,
                      name |-> Name(t)]
         IN IF ~kept
            THEN <<[kind |-> "unnamed", stmt |-> i, text |-> t,
                    name |-> <<t, 0>>]>>
                     \o Plan(i + 1, k, txt, kept, parsed)
            ELSE IF t \in HeldTexts \cup parsed
            THEN <<bind>> \o Plan(i + 1, k, txt, kept, parsed)
            ELSE <<[bind EXCEPT !.kind = "parse"], bind>>
                     \o Plan(i + 1, k, txt, kept, parsed \cup {t})

\* The members of s, in some order.
RECURSIVE SeqOf(_)
SeqOf(s) ==
    IF s = {} THEN <<>>
    ELSE LET x == CHOOSE x \in s : TRUE IN <<x>> \o SeqOf(s \ {x})

Bound(txt) == {txt[i] : i \in DOMAIN txt}
Body(txt, kept) == Plan(1, Cardinality(DOMAIN txt), txt, kept, {})

\* The texts a flight's sweep may release: held, not bound by it, and two
\* at most for each text it Parses.
Sweeps(txt, kept) ==
    LET parses == IF kept THEN Bound(txt) \ HeldTexts ELSE {}
    IN {c \in SUBSET (HeldTexts \ Bound(txt)) :
           Cardinality(c) <= 2 * Cardinality(parses)}

\* A flight's sends: a kept flight's drop of each to-close name, then the
\* sweep's Closes, then the statements'.
Staging(txt, kept, c) ==
    SeqOf(IF kept
          THEN {[kind |-> "drop", stmt |-> 0, text |-> x[1], name |-> x] :
                   x \in toclose}
          ELSE {})
        \o SeqOf({[kind |-> "close", stmt |-> 0, text |-> t,
                   name |-> Name(t)] : t \in c})
        \o Body(txt, kept)

Init ==
    /\ map = Unheld
    /\ toclose = {}
    /\ srv = {}
    /\ stale = {}
    /\ lost = {}
    /\ errs = 0
    /\ exits = 0
    /\ lapses = 0
    /\ owner = "opening"
    /\ m \in 1..N
    /\ \E txt \in [1..m -> Texts], kept \in BOOLEAN :
          \E c \in Sweeps(txt, kept) : sends = Staging(txt, kept, c)
    /\ prior = HeldNames
    /\ phase = "preparing"
    /\ conn = "idle"
    /\ sent = 0
    /\ synced = FALSE
    /\ served = 0
    /\ answer = [i \in 1..MaxSends |-> "none"]
    /\ sync = "none"
    /\ wire = <<>>
    \* RUN-PIPE's NEXT-HEAD with no send read: a pipeline sends one.
    /\ drain = "reading"
    /\ head = 0
    /\ last = "none"
    /\ failed = 0
    /\ res = [i \in 1..N |-> "none"]
    /\ seen = <<>>

\* The drain-event NEXT-ANSWER makes of an answer.
Ev(a) == IF a \in {"ok", "err"} THEN "kept" ELSE a

Retire(r) == [i \in 1..N |-> IF r[i] = "none" THEN "none" ELSE "cleared"]

Run == <<m, sends, prior>>
Server == <<served, answer, sync>>
Drained == <<drain, head, last, failed>>
Session == <<map, toclose>>
Remote == <<srv, stale, lost>>
Spent == <<errs, exits, lapses>>

\* ---- The owner's run

\* The next flight on a session at rest, with its texts, kept or not, and
\* its sweep.
Flight ==
    /\ owner \in Done
    /\ conn = "idle"
    /\ \E k \in 1..N :
          \E txt \in [1..k -> Texts], kept \in BOOLEAN :
             \E c \in Sweeps(txt, kept) :
                /\ m' = k
                /\ sends' = Staging(txt, kept, c)
    /\ prior' = HeldNames
    /\ owner' = "opening"
    /\ phase' = "preparing"
    /\ sent' = 0
    /\ synced' = FALSE
    /\ served' = 0
    /\ answer' = [i \in 1..MaxSends |-> "none"]
    /\ sync' = "none"
    /\ wire' = <<>>
    /\ drain' = "reading"
    /\ head' = 0
    /\ last' = "none"
    /\ failed' = 0
    /\ res' = [i \in 1..N |-> "none"]
    /\ seen' = <<>>
    /\ UNCHANGED conn /\ UNCHANGED Session /\ UNCHANGED Remote
    /\ UNCHANGED Spent

\* A flight that binds t: the fairness the liveness properties rest on.
Lone(t) ==
    /\ Flight
    /\ \E k \in 1..Len(sends') : sends'[k].kind = "bind" /\ sends'[k].text = t

Reserve ==
    /\ owner = "opening"
    /\ owner' = "staged"
    /\ res' = [i \in 1..N |-> IF i <= m THEN "reserved" ELSE "none"]
    /\ UNCHANGED <<phase, conn, sent, synced, wire, seen>>
    /\ UNCHANGED Run /\ UNCHANGED Server /\ UNCHANGED Drained
    /\ UNCHANGED Session /\ UNCHANGED Remote /\ UNCHANGED Spent

Staged(kind, t) == \E k \in 1..n : sends[k].kind = kind /\ sends[k].text = t

\* The map's entries move once PIPE-PHASE is piped, so an exit that finds
\* one parsing or closing closes the connection.
Enter ==
    /\ owner = "staged"
    /\ owner' = "sending"
    /\ phase' = "piped"
    /\ conn' = "pending"
    /\ map' = [t \in Texts |->
                  IF Staged("parse", t)
                  THEN [st |-> "parsing", g |-> Name(t)[2]]
                  ELSE IF Staged("close", t)
                  THEN [map[t] EXCEPT !.st = "closing"]
                  ELSE map[t]]
    /\ UNCHANGED <<sent, synced, wire, res, seen, toclose>>
    /\ UNCHANGED Run /\ UNCHANGED Server /\ UNCHANGED Drained
    /\ UNCHANGED Remote /\ UNCHANGED Spent

SendOne ==
    /\ owner = "sending"
    /\ sent < n
    /\ sent' = sent + 1
    /\ UNCHANGED <<owner, phase, conn, synced, wire, res, seen>>
    /\ UNCHANGED Run /\ UNCHANGED Server /\ UNCHANGED Drained
    /\ UNCHANGED Session /\ UNCHANGED Remote /\ UNCHANGED Spent

SendSync ==
    /\ owner = "sending"
    /\ sent = n
    /\ synced' = TRUE
    /\ owner' = "draining"
    /\ UNCHANGED <<phase, conn, sent, wire, res, seen>>
    /\ UNCHANGED Run /\ UNCHANGED Server /\ UNCHANGED Drained
    /\ UNCHANGED Session /\ UNCHANGED Remote /\ UNCHANGED Spent

\* ---- The drain: NEXT-ANSWER takes the wire's head, then the line runs.

Reads(d, e) ==
    /\ owner = "draining"
    /\ wire # <<>>
    /\ drain = d
    /\ Ev(Head(wire)) = e
    /\ wire' = Tail(wire)

Kept == UNCHANGED <<owner, phase, conn, sent, synced, res, seen>>
        /\ UNCHANGED Run /\ UNCHANGED Server /\ UNCHANGED Session
        /\ UNCHANGED Remote /\ UNCHANGED Spent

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

\* STORE then NEXT-HEAD, with SETTLE-ONE's move of the map. Settling the
\* map at each Store equals the code's one SETTLE pass, as nothing between
\* LEAVE-PIPELINE and SETTLE's end can exit: SETTLE-ONE has no pause point,
\* and STALE-HELD's push fits the room STALE-LIST reserved. A statement's
\* result is its Bind+Execute's, or its Parse's failure; a Close's failure
\* is handed as the Sync's (FAILED-ORIGIN); the code hands it from the
\* Close's own entry, which the spec, keeping slots only for statements,
\* holds in the last statement's slot.
\* A Parse that succeeds holds its text, one that fails unholds it; a
\* sweep's Close that succeeds unholds its text, one that fails keeps it
\* held. A Bind+Execute that fails unholds its text and puts its name in
\* the to-close set, which a drop that succeeds takes it from.
Store ==
    /\ Reads("reading", "ended")
    /\ last # "none"
    /\ LET s == sends[head + 1]
           t == s.text
           ok == last = "ok"
       IN /\ res' = CASE s.kind \in {"unnamed", "bind"}
                         \/ (s.kind = "parse" /\ ~ok) ->
                           [res EXCEPT ![s.stmt] = last]
                      [] s.kind \in {"close", "drop"} /\ ~ok ->
                           [res EXCEPT ![m] = last]
                      [] OTHER -> res
          /\ failed' = CASE ~ok /\ failed = 0 /\ s.stmt = 0 -> m + 1
                         [] ~ok /\ failed = 0 -> s.stmt
                         [] OTHER -> failed
          /\ map' = CASE s.kind = "parse" /\ ok ->
                           [map EXCEPT ![t].st = "held"]
                      [] s.kind = "close" /\ ok -> [map EXCEPT ![t] = Free]
                      [] s.kind = "close" -> [map EXCEPT ![t].st = "held"]
                      [] s.kind = "parse" -> [map EXCEPT ![t] = Free]
                      [] s.kind = "bind" /\ ~ok -> [map EXCEPT ![t] = Free]
                      [] OTHER -> map
          /\ toclose' = CASE s.kind = "bind" /\ ~ok -> toclose \cup {s.name}
                          [] s.kind = "drop" /\ ok -> toclose \ {s.name}
                          [] OTHER -> toclose
    /\ head' = head + 1
    /\ last' = "none"
    /\ drain' = NextHead(head + 1)
    /\ UNCHANGED <<owner, phase, conn, sent, synced, seen>>
    /\ UNCHANGED Run /\ UNCHANGED Server /\ UNCHANGED Remote
    /\ UNCHANGED Spent

\* SKIP then NEXT-HEAD: a skipped Parse holds nothing, a skipped Close keeps
\* its text held or its name to-close, a skipped Bind+Execute keeps its
\* name held.
Skip ==
    /\ Reads("skipping", "ended")
    /\ head' = head + 1
    /\ drain' = NextHead(head + 1)
    /\ LET s == sends[head + 1]
       IN map' = CASE s.kind = "parse" -> [map EXCEPT ![s.text] = Free]
                   [] s.kind = "close" -> [map EXCEPT ![s.text].st = "held"]
                   [] OTHER -> map
    /\ UNCHANGED <<last, failed>>
    /\ UNCHANGED <<owner, phase, conn, sent, synced, res, seen, toclose>>
    /\ UNCHANGED Run /\ UNCHANGED Server /\ UNCHANGED Remote
    /\ UNCHANGED Spent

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
    /\ res' = [res EXCEPT ![m] = last]
    /\ last' = "none"
    /\ failed' = m + 1
    /\ UNCHANGED <<owner, phase, conn, sent, synced, head, seen>>
    /\ UNCHANGED Run /\ UNCHANGED Server /\ UNCHANGED Session
    /\ UNCHANGED Remote /\ UNCHANGED Spent

InStep ==
    {<<"reading", "kept">>, <<"reading", "aborted">>, <<"skipping", "ended">>,
     <<"syncing", "kept">>, <<"syncing", "sync">>, <<"failing", "ended">>,
     <<"failing", "sync">>}

\* PIPE-END in pipeline mode: FINISH-SLOT closes the connection with no
\* cancel, which ends the server's session, frees the map and the to-close
\* set (VACATE-CONN) and clears DRAIN-LAST; RETIRE-RESERVED clears every
\* result. The caller says what it spends.
Closes ==
    /\ conn' = "closed"
    /\ wire' = <<>>
    /\ last' = "none"
    /\ res' = Retire(res)
    /\ owner' = "unwound"
    /\ map' = Unheld
    /\ toclose' = {}
    /\ srv' = {}
    /\ stale' = {}
    /\ lost' = {}
    /\ UNCHANGED <<phase, sent, synced, seen>>
    /\ UNCHANGED Run /\ UNCHANGED Server
    /\ UNCHANGED <<drain, head, failed>>

\* A read the code answers by PIPE-LOST.
OutOfStep ==
    /\ owner = "draining"
    /\ wire # <<>>
    /\ LET e == Ev(Head(wire)) IN
          \/ <<drain, e>> \notin InStep \cup {<<"reading", "ended">>}
          \/ <<drain, e>> = <<"reading", "ended">> /\ last = "none"
    /\ Closes
    /\ UNCHANGED Spent

Read ==
    \/ Keep \/ Abort \/ Store \/ Skip \/ SyncKept \/ Synced \/ FailEnd
    \/ SyncFailed \/ OutOfStep

Leave ==
    /\ owner = "draining"
    /\ drain = "synced"
    /\ owner' = "delivering"
    /\ phase' = "synced"
    /\ conn' = "idle"
    /\ UNCHANGED <<sent, synced, wire, res, seen>>
    /\ UNCHANGED Run /\ UNCHANGED Server /\ UNCHANGED Drained
    /\ UNCHANGED Session /\ UNCHANGED Remote /\ UNCHANGED Spent

\* DELIVER hands every statement's result in order, or the first failure.
Due == IF failed = 0 THEN m ELSE 1
Handed == IF failed = 0 THEN Len(seen) + 1
          ELSE IF failed = m + 1 THEN m ELSE failed
Origin == IF failed = m + 1 THEN "sync" ELSE "statement"

\* HAND and the body: RESULT-SCOPE clears the result as the body ends.
Hand ==
    /\ owner = "delivering"
    /\ Len(seen) < Due
    /\ seen' = Append(seen,
                  <<Origin, IF Origin = "sync" THEN 0 ELSE Handed,
                    res[Handed]>>)
    /\ res' = [res EXCEPT ![Handed] = "cleared"]
    /\ UNCHANGED <<owner, phase, conn, sent, synced, wire>>
    /\ UNCHANGED Run /\ UNCHANGED Server /\ UNCHANGED Drained
    /\ UNCHANGED Session /\ UNCHANGED Remote /\ UNCHANGED Spent

Return ==
    /\ owner = "delivering"
    /\ Len(seen) = Due
    /\ owner' = "returned"
    /\ res' = Retire(res)
    /\ UNCHANGED <<phase, conn, sent, synced, wire, seen>>
    /\ UNCHANGED Run /\ UNCHANGED Server /\ UNCHANGED Drained
    /\ UNCHANGED Session /\ UNCHANGED Remote /\ UNCHANGED Spent

\* A halt, throw, deadline or lost connection: PIPE-END by PIPE-PHASE.
Exit ==
    /\ owner \in Running
    /\ exits < Exits
    /\ exits' = exits + 1
    /\ UNCHANGED <<errs, lapses>>
    /\ IF phase = "piped"
       THEN Closes
       ELSE /\ owner' = "unwound"
            /\ res' = Retire(res)
            /\ UNCHANGED <<phase, conn, sent, synced, wire>>
            /\ UNCHANGED <<seen>> /\ UNCHANGED Run /\ UNCHANGED Server
            /\ UNCHANGED Drained /\ UNCHANGED Session /\ UNCHANGED Remote

\* RESET-SESSION on a connection at rest: DISCARD ALL, then PREPARED-FREE,
\* which frees the to-close set too.
Reset ==
    /\ owner \in Done
    /\ conn = "idle"
    /\ map' = Unheld
    /\ toclose' = {}
    /\ srv' = {}
    /\ stale' = {}
    /\ lost' = {}
    /\ UNCHANGED <<owner, phase, conn, sent, synced, wire, res, seen>>
    /\ UNCHANGED Run /\ UNCHANGED Server /\ UNCHANGED Drained
    /\ UNCHANGED Spent

\* ---- The server

Failure == \E j \in 1..served : answer[j] = "err"

\* A Bind+Execute of a name the server lacks or invalidated fails; any
\* other send succeeds or fails while Errs allows.
Dead(x) == x \notin srv \/ x \in stale
Outcomes(s) ==
    IF s.kind = "bind" /\ Dead(s.name) THEN {"err"}
    ELSE IF errs < Errs THEN {"ok", "err"} ELSE {"ok"}

Answer ==
    /\ conn # "closed"
    /\ served < sent
    /\ served' = served + 1
    /\ LET s == sends[served + 1]
       IN IF Failure
          THEN /\ answer' = [answer EXCEPT ![served + 1] = "aborted"]
               /\ wire' = wire \o <<"aborted", "ended">>
               /\ UNCHANGED Remote /\ UNCHANGED errs
          ELSE \E a \in Outcomes(s) :
               LET closed == a = "ok" /\ s.kind \in {"close", "drop"}
               IN /\ answer' = [answer EXCEPT ![served + 1] = a]
                  /\ wire' = wire \o <<a, "ended">>
                  /\ errs' = IF Outcomes(s) = {"err"} \/ a = "ok"
                             THEN errs ELSE errs + 1
                  /\ srv' = CASE s.kind = "parse" /\ a = "ok" ->
                                   srv \cup {s.name}
                              [] closed -> srv \ {s.name}
                              [] OTHER -> srv
                  /\ stale' = IF closed THEN stale \ {s.name} ELSE stale
                  /\ lost' = IF closed THEN lost \ {s.name} ELSE lost
    /\ UNCHANGED <<owner, phase, conn, sent, synced, sync, res, seen>>
    /\ UNCHANGED Run /\ UNCHANGED Drained /\ UNCHANGED Session
    /\ UNCHANGED <<exits, lapses>>

AnswerSync ==
    /\ conn # "closed"
    /\ synced
    /\ served = n
    /\ sync = "none"
    /\ \/ /\ sync' = "done"
          /\ wire' = wire \o <<"sync">>
          /\ UNCHANGED errs
       \/ /\ ~Failure
          /\ errs < Errs
          /\ errs' = errs + 1
          /\ sync' = "err"
          /\ wire' = wire \o <<"err", "ended", "sync">>
    /\ UNCHANGED <<owner, phase, conn, sent, synced, served>>
    /\ UNCHANGED <<answer, res, seen>> /\ UNCHANGED Run
    /\ UNCHANGED Drained /\ UNCHANGED Session /\ UNCHANGED Remote
    /\ UNCHANGED <<exits, lapses>>

\* ---- The environment: DEALLOCATE or DISCARD, or a result type change.

Remove ==
    /\ conn # "closed"
    /\ lapses < Lapses
    /\ \E x \in srv :
          /\ srv' = srv \ {x}
          /\ stale' = stale \ {x}
          /\ lost' = lost \cup {x}
    /\ lapses' = lapses + 1
    /\ UNCHANGED <<owner, phase, conn, sent, synced, wire, res, seen>>
    /\ UNCHANGED Run /\ UNCHANGED Server /\ UNCHANGED Drained
    /\ UNCHANGED Session /\ UNCHANGED <<errs, exits>>

Invalidate ==
    /\ conn # "closed"
    /\ lapses < Lapses
    /\ \E x \in srv \ stale : stale' = stale \cup {x}
    /\ lapses' = lapses + 1
    /\ UNCHANGED <<owner, phase, conn, sent, synced, wire, res, seen>>
    /\ UNCHANGED Run /\ UNCHANGED Server /\ UNCHANGED Drained
    /\ UNCHANGED Session /\ UNCHANGED <<srv, lost, errs, exits>>

\* A session whose connection closed takes no more steps.
Ended == owner \in Done /\ UNCHANGED vars

Owner ==
    Reserve \/ Enter \/ SendOne \/ SendSync \/ Read \/ Leave \/ Hand \/ Return

Next ==
    \/ Owner \/ Exit \/ Reset \/ Flight \/ Answer \/ AnswerSync
    \/ Remove \/ Invalidate \/ Ended

Spec ==
    /\ Init /\ [][Next]_vars
    /\ WF_vars(Owner)
    /\ WF_vars(Answer \/ AnswerSync)
    /\ \A t \in Texts : SF_vars(Lone(t))

Send == [kind : Kinds, stmt : 0..N, text : Texts, name : Names]

TypeOK ==
    /\ owner \in Running \cup Done
    /\ m \in 1..N
    /\ sends \in Seq(Send) /\ n \in 1..MaxSends
    /\ prior \subseteq Names
    /\ phase \in {"preparing", "piped", "synced"}
    /\ conn \in {"idle", "pending", "closed"}
    /\ sent \in 0..n /\ synced \in BOOLEAN /\ served \in 0..sent
    /\ answer \in [1..MaxSends -> {"none", "ok", "err", "aborted"}]
    /\ sync \in {"none", "done", "err"}
    /\ wire \in Seq(Answers)
    /\ drain \in Drains /\ head \in 0..n /\ last \in {"none", "ok", "err"}
    /\ failed \in 0..m + 1
    /\ res \in [1..N -> {"none", "reserved", "ok", "err", "cleared"}]
    /\ map \in [Texts -> [st : Entries, g : {0, 1}]]
    /\ \A t \in Texts : map[t].st = "unheld" => map[t] = Free
    /\ toclose \subseteq Names
    /\ srv \subseteq Names /\ stale \subseteq srv /\ lost \subseteq Names
    /\ errs \in 0..Errs /\ exits \in 0..Exits /\ lapses \in 0..Lapses

\* The body is handed results only after the Sync's result.
SeenAfterSync == seen # <<>> => drain = "synced" /\ phase = "synced"

\* What the server's answers have the body see: each statement's result in
\* order, or only the first failure, a statement's, or the Sync's or a
\* Close's as the Sync's.
FirstErr ==
    IF \E k \in 1..n : answer[k] = "err"
    THEN LET k == CHOOSE k \in 1..n : answer[k] = "err" /\
                      \A j \in 1..k - 1 : answer[j] # "err"
         IN IF sends[k].stmt = 0 THEN m + 1 ELSE sends[k].stmt
    ELSE 0
Want ==
    IF FirstErr = m + 1 \/ (FirstErr = 0 /\ sync = "err")
    THEN <<<<"sync", 0, "err">>>>
    ELSE IF FirstErr > 0 THEN <<<<"statement", FirstErr, "err">>>>
    ELSE [i \in 1..m |-> <<"statement", i, "ok">>]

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

\* Every flight ends, synced or closed: out of pipeline mode with the
\* connection idle, or closed.
Ends == owner \in Running ~> owner \in Done
EndsSyncedOrClosed ==
    owner \in Done =>
        \/ conn = "closed"
        \/ conn = "idle" /\ phase \in {"preparing", "synced"}

\* libpq's answers never go against the drain's order.
NoOutOfStep == [][~OutOfStep]_vars

\* At rest, the held names and the to-close names are apart and together
\* the server's set, but for the names the environment removed; no entry
\* is parsing or closing. A closed connection leaves both empty.
HeldAtRest ==
    owner \in Done =>
        IF conn = "closed" THEN map = Unheld /\ toclose = {}
        ELSE /\ \A t \in Texts : map[t].st \in {"unheld", "held"}
             /\ HeldNames \cap toclose = {}
             /\ srv \subseteq HeldNames \cup toclose
             /\ HeldNames \cup toclose \subseteq srv \cup lost

\* A Bind names a name held as the flight started and not Closed in it, or
\* one a Parse earlier in the flight names; so never a to-close one.
BindNamesHeld ==
    \A k \in 1..n :
        sends[k].kind = "bind" =>
            \/ /\ sends[k].name \in prior
               /\ ~\E j \in 1..n :
                      sends[j].kind = "close" /\ sends[j].name = sends[k].name
            \/ \E j \in 1..k - 1 :
                  sends[j].kind = "parse" /\ sends[j].name = sends[k].name

\* A Bind+Execute read failing, a name the server lacks or invalidated
\* included, leaves the map, and its name is to-close while the server
\* holds it.
StruckLeaves ==
    \A k \in 1..head :
        sends[k].kind = "bind" /\ answer[k] = "err" =>
            /\ sends[k].name \notin HeldNames
            /\ (sends[k].name \in toclose \/ sends[k].name \notin srv)

\* A Parse not yet answered names nothing the server holds or the session
\* has to close.
ParseFresh ==
    \A k \in 1..n :
        sends[k].kind = "parse" /\ answer[k] = "none" =>
            sends[k].name \notin srv \cup toclose

\* A Parse that fails or is skipped holds its name on neither side.
FailedParseHoldsNothing ==
    \A k \in 1..n :
        sends[k].kind = "parse" /\ answer[k] \in {"err", "aborted"} =>
            /\ sends[k].name \notin srv
            /\ head >= k => map[sends[k].text].st = "unheld"

\* A text held under a name the server removed or invalidated is bound
\* successfully again, under a new name, by a flight that returns with no
\* failure, unless the connection closes.
DeadHeld(t) == t \in HeldTexts /\ Dead(Name(t))
Used(t) ==
    /\ owner = "returned"
    /\ failed = 0
    /\ \E k \in 1..n : sends[k].kind = "bind" /\ sends[k].text = t
    /\ t \in HeldTexts
    /\ ~Dead(Name(t))
Heals == \A t \in Texts : DeadHeld(t) ~> (Used(t) \/ conn = "closed")

\* Every to-close name is Closed in the end.
Released == \A x \in Names : x \in toclose ~> x \notin toclose
=============================================================================
