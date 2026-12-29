------------------------------ MODULE DbServe ------------------------------
\* DB's served store (src/lib/db.f): one client process attached over one
\* connection to DB:SERVE, which holds the store for it. Every word named
\* here exists in src/lib/db.f: DB:SERVE, DB:ATTACH, the reader task, the
\* served branches of WITH-STABLE-WRITER, OPEN-SNAPSHOT, FETCHED,
\* SYNC-PAGES, PUBLISH-ROOT and UNPIN, and the collector's GC-ON-HANDLE,
\* RETIRE-INACTIVE and RECLAIM-CURRENT. db.f's machines tie the actions to
\* their code: the client's served writer's machine Ask, Halt, Commit,
\* PagesHalt and Release; its request machine (EXCHANGE) Ask's, RPin's,
\* RFetch's and Commit's waits, RHalt and Recv; its session machine Eof and
\* HaltEnd; UNPIN's served branch RUnpin. The server's session machine SPin,
\* SFetch, SUnpin, Violation, SEof, SFail and Stop, its end (SETTLE,
\* RELEASE) FinJoin, FinClose and FinGC; its writer machine STurn, SPages,
\* SCommit, SEnd, Joined, Ended and Paged on the connection's side and
\* WTake, WGrant, WCommit, WPages, WUnwind, WEnd, WGone and WFail on the
\* writer task's; the collector's (spec/DbCollector.tla) CTake, CCut,
\* CRetire and CHalt.
\*
\* Client. Writers: the served WITH-STABLE-WRITER takes the local turn, here
\* a lock (DbTurn.tla proves its FIFO), then sends TURN(id) and waits
\* (asking); the reader task matches GRANTED(id) to its waiter by id and
\* drops an answer with no waiter; the writer then holds, may send COMMIT and
\* wait for COMMITTED (committing) once, and sends END when its body ends
\* (released). Readers: a snapshot sends PIN and takes PINNED's token,
\* FETCHED sends FETCH for that token's pages, UNPIN sends UNPIN on close.
\* Every request's wait serves a halt that is due while it still waits; an
\* answer taken first returns, the halt served after it. A TURN's halt sends
\* END (Halt); a PIN's sends UNPIN, a FETCH's nothing, and the snapshot's
\* close in the unwind UNPIN (RHalt); each is one step, and an answer that
\* comes after it finds no waiter and is dropped. A COMMIT's halt loses the
\* session (HaltEnd): its END would meet the server's writer committing. A
\* halt served before a PAGES frame or before COMMIT is sent ends the body,
\* END following the PAGES sent (PagesHalt, or Release before any). Sends go
\* under a send gate, so each frame is whole and each direction is one
\* ordered channel; a send slice that ends with no room in the socket, the
\* server having freed none for SEND-SLICE-MS, from a halted task or while a
\* halted task waits for the send gate behind it, loses the session
\* (HaltEnd); a frame it cuts ends the stream, the server reading the frames
\* before it, then a part frame and the end of stream.
\* Each request registers its waiter before it sends, so a request and its
\* wait are one step.
\*
\* Server. The connection task reads frames in order. PIN pins the selected
\* token (OPEN-SELECTED-MODE on a scratch handle) and opens the token's
\* descriptor once; UNPIN removes the pin and closes the descriptor when no
\* pin holds its token; FETCH requires a pin on its token. TURN starts the
\* writer task (or hands TURN to the idle one); END to a waiting writer task
\* halts it, joins it and frees it (cancel); END to a holding one is handed
\* over, and the connection waits until the turn is given back or the task
\* has ended, so the next TURN always finds the writer idle; PAGES to a
\* holding one is handed over, and the connection waits until the chunk is
\* written or the task has ended; COMMIT to a holding one is handed over.
\* The writer task runs `session [: ... ;] DB:WRITE`: it waits for the store
\* turn, then re-reads SELECTED and pins the token for its TURN's id (granted);
\* it stores holding and then sends GRANTED, and a commit run stores holding and
\* then sends COMMITTED, so a client's next frame always finds the state its
\* answer promised. The task's take and grant serve no halt; its waits (the
\* turn's, AWAIT-LOCK, the next handed-over frame) serve one. The connection's
\* cancel reads the task's state and then halts it, so it may meet a task that
\* already has the turn, its pin and even GRANTED sent. On END or a halt the
\* task gives the turn back and removes its own pin in a finally; a throw in it
\* keeps its code and wakes the connection (WRITER-FAIL), which then serves no
\* frame but END and ends the session at its next frame or at that wake of
\* its read (AWAIT-READABLE). Any other frame is a protocol violation: the
\* server shuts the socket down. The connection task and the writer task send
\* under one send gate with halts deferred, so each frame is whole and s2c is
\* one ordered channel even when a cancel's halt meets GRANTED's send; only a
\* halt of the connection task cuts a frame (TRANSMIT), and nothing is sent
\* after it, so the client reads a part frame and then the end of stream.
\*
\* The connection ends by a loss, a throw in the writer task, or Zen's stop
\* or a throw in the dispatch; each clears both channels, a writer task's
\* throw only once the finally shuts the socket down. The client's reader
\* task sees the end of stream and wakes every waiter with E-SESSION. A
\* halt's loss of the session (HaltEnd) wakes every waiter as that end does
\* and shuts the socket down both ways: the client reads and sends nothing
\* more, and the server reads the frames sent before it, then the end of
\* stream, or its next answer's write fails (EPIPE), ending the session as a
\* dispatch throw (Stop) or the writer task's (WFail). The server's finally
\* halts and joins the writer task, closes every pin descriptor, runs
\* STOP-GC (whose halt ends a running copy at its next page, the shadow pair
\* discarded and the turn given back) and frees the database; it starts
\* when the read sees the end of stream, at Zen's stop, at a dispatch throw
\* or at a writer task's, and first lists the session as releasing (so the
\* store's next attach waits for this release) and shuts the socket down,
\* whichever way it started.
\*
\* The store turn is shared with DB:SERVE's collector, which cuts over once
\* per collection (RECLAIM-CURRENT: the copy and the new selection under the
\* turn) and then retires the old pair (RETIRE-INACTIVE, at its next attempt,
\* under the turn). A retired pair has its names removed; its data stays
\* while a descriptor holds it, so a FETCH must find its token's descriptor
\* open.
\*
\* Left out: page contents, commits and durability (Db.tla); the turn's FIFO
\* (DbTurn.tla); the collector's loop and its signals (DbCollector.tla);
\* chunking; the handshake; a second session, which the store's flock keeps
\* out until the finally closes it after FinGC, so it meets no copy of the
\* first session's (DbStoreLock.tla).
EXTENDS Naturals, Sequences

\* Writers: the client's writer tasks, each asking once. Readers: its
\* snapshots, each pinning once. Halts: halts of the client's tasks, served
\* in a request's wait or before a commit's frame, or losing the session
\* (a COMMIT's wait, a send slice that ends with no room). Losses:
\* the connection's ends (a loss, a writer-task throw, Zen's stop or a
\* dispatch throw). Collections: the collector's cutovers.
CONSTANTS Writers, Readers, Halts, Losses, Collections

None == "none"
\* A request's id is its asker's name: each asks once, and 64-bit ids never
\* repeat.
Ids == Writers \cup Readers
Tokens == 1..(Collections + 1)

\* Client. wst: a writer's place, "idle", "asking" (TURN sent), "holding"
\* (GRANTED taken), "committing" (COMMIT sent), "done" (END sent, by its end
\* or a halt), "lost" (woken by E-SESSION). lturn: the local turn's holder.
\* committed: the writers that sent COMMIT. rst: a reader's place, "idle",
\* "pinning", "pinned", "fetching", "fetched", "done" (UNPIN sent), "lost".
\* rtok: its PINNED token. halts: halts left. seen: the client lost the
\* session: its reader task saw the end of stream, or a halt lost it.
\* Wire. c2s, s2c: the ordered channels. live: the connection is up.
\* losses: losses left.
\* Server. conn: the connection task, "serve", "cancel" (joining a halted
\* writer task), "ending" (waiting for END's give back), "paging" (waiting
\* for a PAGES chunk's write), and the finally's steps "fin", "close",
\* "stopgc", then "ended". wtask: the writer task, "none", "waiting" (for
\* the store turn), "granted" (turn and pin, GRANTED not yet sent),
\* "holding", "committing" (COMMIT handed over), "paging" (writing a chunk),
\* "ending" (END handed over), "failed" (a throw before the body gave the
\* turn back; its code not yet kept), "idle", "gone" (ended by a halt
\* or a throw, not yet joined). wfor: its TURN's id. whalt: TASK:HALT sent
\* to it. wcode: a throw has ended it, its code kept (WRITER-FAIL).
\* Store. turn: the store turn's holder, "free", "writer", "collector". cst:
\* the collector, "ready", "copy" (holding the turn), "cut" (cut over, old
\* pair not yet retired), "done", "stopped". cleft: collections left. sel:
\* the selected token. pin: each id's pinned token, 0 for none. desc: a
\* token's descriptor is open.
\* Ghosts. misread: a FETCH was served on a closed descriptor. violated: the
\* server met a protocol violation.
VARIABLES wst, lturn, committed, rst, rtok, halts, seen,
          c2s, s2c, live, losses,
          conn, wtask, wfor, whalt, wcode,
          turn, cst, cleft, sel, pin, desc,
          misread, violated
cvars == <<wst, lturn, committed, rst, rtok, halts, seen>>
svars == <<conn, wtask, wfor, whalt, wcode>>
store == <<turn, cst, cleft, sel, pin, desc>>
ghost == <<misread, violated>>
vars == <<cvars, c2s, s2c, live, losses, svars, store, ghost>>

Msg(k, i, t) == [k |-> k, id |-> i, tok |-> t]
Kinds == {"PIN", "FETCH", "UNPIN", "TURN", "PAGES", "COMMIT", "END",
          "PINNED", "FETCHED", "GRANTED", "COMMITTED"}
\* A frame sent on a lost connection, or once the client has lost the
\* session, goes nowhere: PUT-OUT sends only while the session is live, and
\* the client reads nothing after its own end.
Send(ch, m) == IF live /\ ~seen THEN Append(ch, m) ELSE ch
\* The session has ended, on the wire or on the client's side.
Ending == ~live \/ seen
InFlight(m) == \E i \in 1..Len(c2s) : c2s[i] = m

TypeOK ==
    /\ wst \in [Writers -> {"idle", "asking", "holding", "committing", "done",
                            "lost"}]
    /\ lturn \in Writers \cup {None}
    /\ committed \in SUBSET Writers
    /\ rst \in [Readers -> {"idle", "pinning", "pinned", "fetching",
                            "fetched", "done", "lost"}]
    /\ rtok \in [Readers -> {0} \cup Tokens]
    /\ halts \in 0..Halts
    /\ seen \in BOOLEAN
    /\ c2s \in Seq([k : Kinds, id : Ids, tok : {0} \cup Tokens])
    /\ s2c \in Seq([k : Kinds, id : Ids, tok : {0} \cup Tokens])
    /\ live \in BOOLEAN
    /\ losses \in 0..Losses
    /\ conn \in {"serve", "cancel", "ending", "paging", "fin", "close",
                 "stopgc", "ended"}
    /\ wtask \in {"none", "waiting", "granted", "holding", "committing",
                  "paging", "ending", "failed", "idle", "gone"}
    /\ wfor \in Writers \cup {None}
    /\ whalt \in BOOLEAN
    /\ wcode \in BOOLEAN
    /\ turn \in {"free", "writer", "collector"}
    /\ cst \in {"ready", "copy", "cut", "done", "stopped"}
    /\ cleft \in 0..Collections
    /\ sel \in Tokens
    /\ pin \in [Ids -> {0} \cup Tokens]
    /\ desc \in [Tokens -> BOOLEAN]
    /\ misread \in BOOLEAN
    /\ violated \in BOOLEAN

Init ==
    /\ wst = [w \in Writers |-> "idle"]
    /\ lturn = None
    /\ committed = {}
    /\ rst = [r \in Readers |-> "idle"]
    /\ rtok = [r \in Readers |-> 0]
    /\ halts = Halts
    /\ seen = FALSE
    /\ c2s = <<>>
    /\ s2c = <<>>
    /\ live = TRUE
    /\ losses = Losses
    /\ conn = "serve"
    /\ wtask = "none"
    /\ wfor = None
    /\ whalt = FALSE
    /\ wcode = FALSE
    /\ turn = "free"
    /\ cst = IF Collections > 0 THEN "ready" ELSE "done"
    /\ cleft = Collections
    /\ sel = 1
    /\ pin = [i \in Ids |-> 0]
    /\ desc = [t \in Tokens |-> FALSE]
    /\ misread = FALSE
    /\ violated = FALSE

Held(p, t) == \E i \in Ids : p[i] = t
\* Pins the selected token for id i, opening its descriptor once.
Pin(i) == /\ pin' = [pin EXCEPT ![i] = sel]
          /\ desc' = [desc EXCEPT ![sel] = TRUE]
\* Removes id i's pin, closing its token's descriptor once no pin holds it.
Unpin(i) == LET t == pin[i]
                p == [pin EXCEPT ![i] = 0]
            IN /\ pin' = p
               /\ desc' = IF t = 0 THEN desc ELSE [desc EXCEPT ![t] = Held(p, t)]

-----------------------------------------------------------------------------
\* The client.

\* The served WITH-STABLE-WRITER: the local turn, then TURN(id). A writer
\* whose session is lost throws E-SESSION before it asks (left out).
Ask(w) ==
    /\ wst[w] = "idle" /\ lturn = None /\ ~seen
    /\ lturn' = w
    /\ wst' = [wst EXCEPT ![w] = "asking"]
    /\ c2s' = Send(c2s, Msg("TURN", w, 0))
    /\ UNCHANGED <<committed, rst, rtok, halts, seen, s2c, live, losses, svars,
                   store, ghost>>

\* A halt served in the TURN wait: END, and the local turn given back.
Halt(w) ==
    /\ wst[w] = "asking" /\ halts > 0
    /\ halts' = halts - 1
    /\ wst' = [wst EXCEPT ![w] = "done"]
    /\ lturn' = None
    /\ c2s' = Send(c2s, Msg("END", w, 0))
    /\ UNCHANGED <<committed, rst, rtok, seen, s2c, live, losses, svars, store,
                   ghost>>

\* The served SYNC-PAGES and PUBLISH-ROOT from a holding writer, once: PAGES,
\* which wait for no answer, then COMMIT, whose wait for COMMITTED a halt
\* ends only by losing the session (HaltEnd).
Commit(w) ==
    /\ wst[w] = "holding" /\ w \notin committed /\ ~seen
    /\ committed' = committed \cup {w}
    /\ wst' = [wst EXCEPT ![w] = "committing"]
    /\ c2s' = Send(Send(c2s, Msg("PAGES", w, 0)), Msg("COMMIT", w, 0))
    /\ UNCHANGED <<lturn, rst, rtok, halts, seen, s2c, live, losses, svars,
                   store, ghost>>

\* The body ends (or is halted): END, which a lost session's send drops,
\* and the local turn given back.
Release(w) ==
    /\ wst[w] = "holding"
    /\ wst' = [wst EXCEPT ![w] = "done"]
    /\ lturn' = None
    /\ c2s' = Send(c2s, Msg("END", w, 0))
    /\ UNCHANGED <<committed, rst, rtok, halts, seen, s2c, live, losses, svars,
                   store, ghost>>

\* OPEN-SNAPSHOT's PIN.
RPin(r) ==
    /\ rst[r] = "idle" /\ ~seen
    /\ rst' = [rst EXCEPT ![r] = "pinning"]
    /\ c2s' = Send(c2s, Msg("PIN", r, 0))
    /\ UNCHANGED <<wst, lturn, committed, rtok, halts, seen, s2c, live, losses,
                   svars, store, ghost>>

\* FETCHED's FETCH for the snapshot's token, on a page not yet cached.
RFetch(r) ==
    /\ rst[r] = "pinned" /\ ~seen
    /\ rst' = [rst EXCEPT ![r] = "fetching"]
    /\ c2s' = Send(c2s, Msg("FETCH", r, rtok[r]))
    /\ UNCHANGED <<wst, lturn, committed, rtok, halts, seen, s2c, live, losses,
                   svars, store, ghost>>

\* UNPIN on the snapshot's close.
RUnpin(r) ==
    /\ rst[r] = "fetched"
    /\ rst' = [rst EXCEPT ![r] = "done"]
    /\ c2s' = Send(c2s, Msg("UNPIN", r, 0))
    /\ UNCHANGED <<wst, lturn, committed, rtok, halts, seen, s2c, live, losses,
                   svars, store, ghost>>

\* A halt served in a PIN or FETCH wait: UNPIN, by PINNED-INTO's abandon or,
\* the FETCH's abandon sending nothing, by the snapshot's close in the
\* unwind. The server takes the PIN before it on the ordered channel.
RHalt(r) ==
    /\ rst[r] \in {"pinning", "fetching"} /\ halts > 0
    /\ halts' = halts - 1
    /\ rst' = [rst EXCEPT ![r] = "done"]
    /\ c2s' = Send(c2s, Msg("UNPIN", r, 0))
    /\ UNCHANGED <<wst, lturn, committed, rtok, seen, s2c, live, losses, svars,
                   store, ghost>>

\* A halt served before a PAGES frame of SEND-PAGES or at COMMIT-SERVED's
\* start, once a PAGES frame is sent: the body unwinds and SERVED-WRITER's
\* finally sends END after the PAGES sent, which aborts the transaction;
\* the local turn given back. A halt before any PAGES frame is Release.
PagesHalt(w) ==
    /\ wst[w] = "holding" /\ w \notin committed /\ ~seen /\ halts > 0
    /\ halts' = halts - 1
    /\ wst' = [wst EXCEPT ![w] = "done"]
    /\ lturn' = None
    /\ c2s' = Send(Send(c2s, Msg("PAGES", w, 0)), Msg("END", w, 0))
    /\ UNCHANGED <<committed, rst, rtok, seen, s2c, live, losses, svars, store,
                   ghost>>

\* A halt loses the session (LOSE?): one served in a COMMIT's wait, or a
\* send slice that ends with no room in the socket, the server having freed
\* none for SEND-SLICE-MS, from a halted task or ahead of a halted task's
\* frame (PUT-OUT). Every waiter is woken with E-SESSION and the socket shut
\* down both ways, so the client reads no more answers; the frames already
\* sent stay for the server to read.
HaltEnd ==
    /\ halts > 0 /\ ~seen
    /\ halts' = halts - 1
    /\ seen' = TRUE
    /\ wst' = [w \in Writers |->
                 IF wst[w] \in {"asking", "committing"} THEN "lost" ELSE wst[w]]
    /\ lturn' = IF lturn # None /\ wst[lturn] \in {"asking", "committing"}
                THEN None ELSE lturn
    /\ rst' = [r \in Readers |->
                 IF rst[r] \in {"pinning", "fetching"} THEN "lost" ELSE rst[r]]
    /\ s2c' = <<>>
    /\ UNCHANGED <<committed, rtok, c2s, live, losses, svars, store, ghost>>

\* The reader task: the next answer goes to its waiter by id; an answer
\* with no waiter of its id (an abandoned TURN, PIN or FETCH) is dropped.
Recv ==
    /\ s2c # <<>>
    /\ LET m == Head(s2c) IN
       /\ s2c' = Tail(s2c)
       /\ CASE m.k = "PINNED" ->
                 /\ IF rst[m.id] = "pinning"
                    THEN /\ rst' = [rst EXCEPT ![m.id] = "pinned"]
                         /\ rtok' = [rtok EXCEPT ![m.id] = m.tok]
                    ELSE UNCHANGED <<rst, rtok>>
                 /\ UNCHANGED wst
            [] m.k = "FETCHED" ->
                 /\ rst' = IF rst[m.id] = "fetching"
                           THEN [rst EXCEPT ![m.id] = "fetched"] ELSE rst
                 /\ UNCHANGED <<rtok, wst>>
            [] m.k = "GRANTED" ->
                 /\ wst' = IF wst[m.id] = "asking"
                           THEN [wst EXCEPT ![m.id] = "holding"] ELSE wst
                 /\ UNCHANGED <<rst, rtok>>
            [] m.k = "COMMITTED" ->
                 /\ wst' = [wst EXCEPT ![m.id] = "holding"]
                 /\ UNCHANGED <<rst, rtok>>
    /\ UNCHANGED <<lturn, committed, halts, seen, c2s, live, losses, svars,
                   store, ghost>>

\* The reader task sees the end of stream: the session is lost, and every
\* waiter is woken with E-SESSION. A holding writer meets it at its END.
Eof ==
    /\ ~live /\ ~seen
    /\ seen' = TRUE
    /\ wst' = [w \in Writers |->
                 IF wst[w] \in {"asking", "committing"} THEN "lost" ELSE wst[w]]
    /\ lturn' = IF lturn # None /\ wst[lturn] \in {"asking", "committing"}
                THEN None ELSE lturn
    /\ rst' = [r \in Readers |->
                 IF rst[r] \in {"pinning", "fetching"} THEN "lost" ELSE rst[r]]
    /\ UNCHANGED <<committed, rtok, halts, c2s, s2c, live, losses, svars, store,
                   ghost>>

\* The connection is lost (a kill, FIN or RST, a write error): both channels
\* are cleared.
Loss ==
    /\ live /\ losses > 0
    /\ losses' = losses - 1
    /\ live' = FALSE
    /\ c2s' = <<>>
    /\ s2c' = <<>>
    /\ UNCHANGED <<cvars, svars, store, ghost>>

-----------------------------------------------------------------------------
\* The server's connection task.

Front == Head(c2s)
\* A frame read and dispatched; once a writer task's throw is kept, only END
\* (SERVE-FRAME's THREW before any other kind's dispatch).
Reading == conn = "serve" /\ c2s # <<>> /\ (~wcode \/ Front.k = "END")

\* The frames the connection serves; any other is a protocol violation.
Expected(m) ==
    CASE m.k = "PIN" -> TRUE
      [] m.k = "FETCH" -> pin[m.id] = m.tok
      [] m.k = "UNPIN" -> pin[m.id] # 0
      [] m.k = "TURN" -> wtask \in {"none", "idle"}
      [] m.k \in {"PAGES", "COMMIT"} -> wfor = m.id /\ wtask = "holding"
      [] m.k = "END" -> wfor = m.id /\ wtask \in {"waiting", "granted",
                                                 "holding", "failed", "gone"}
      [] OTHER -> FALSE

SPin ==
    /\ Reading /\ Front.k = "PIN"
    /\ c2s' = Tail(c2s)
    /\ Pin(Front.id)
    /\ s2c' = Send(s2c, Msg("PINNED", Front.id, sel))
    /\ UNCHANGED <<cvars, live, losses, svars, turn, cst, cleft, sel, ghost>>

\* FETCH, its pin checked: pread on the token's descriptor.
SFetch ==
    /\ Reading /\ Front.k = "FETCH" /\ Expected(Front)
    /\ c2s' = Tail(c2s)
    /\ misread' = (misread \/ ~desc[Front.tok])
    /\ s2c' = Send(s2c, Msg("FETCHED", Front.id, 0))
    /\ UNCHANGED <<cvars, live, losses, svars, store, violated>>

SUnpin ==
    /\ Reading /\ Front.k = "UNPIN" /\ Expected(Front)
    /\ c2s' = Tail(c2s)
    /\ Unpin(Front.id)
    /\ UNCHANGED <<cvars, s2c, live, losses, svars, turn, cst, cleft, sel,
                   ghost>>

\* TURN starts the writer task, or hands TURN to the idle one.
STurn ==
    /\ Reading /\ Front.k = "TURN" /\ Expected(Front)
    /\ c2s' = Tail(c2s)
    /\ wtask' = "waiting"
    /\ wfor' = Front.id
    /\ UNCHANGED <<cvars, s2c, live, losses, conn, whalt, wcode, store,
                   ghost>>

\* COMMIT handed over to the holding writer task.
SCommit ==
    /\ Reading /\ Front.k = "COMMIT" /\ Expected(Front)
    /\ c2s' = Tail(c2s)
    /\ wtask' = "committing"
    /\ UNCHANGED <<cvars, s2c, live, losses, conn, wfor, whalt, wcode, store,
                   ghost>>

\* PAGES handed over to the holding writer task; the connection waits until
\* the chunk is written or the task has ended.
SPages ==
    /\ Reading /\ Front.k = "PAGES" /\ Expected(Front)
    /\ c2s' = Tail(c2s)
    /\ wtask' = "paging" /\ conn' = "paging"
    /\ UNCHANGED <<cvars, s2c, live, losses, wfor, whalt, wcode, store,
                   ghost>>

\* END: a holding writer task gets it handed over and the connection waits
\* for the give back; a waiting one (granted included: GRANTED not yet
\* sent), or one a throw has ended or is ending (gone, failed), is halted
\* and joined.
SEnd ==
    /\ Reading /\ Front.k = "END" /\ Expected(Front)
    /\ c2s' = Tail(c2s)
    /\ IF wtask = "holding"
       THEN /\ wtask' = "ending" /\ conn' = "ending"
            /\ UNCHANGED whalt
       ELSE /\ whalt' = TRUE /\ conn' = "cancel"
            /\ UNCHANGED wtask
    /\ UNCHANGED <<cvars, s2c, live, losses, wfor, wcode, store, ghost>>

\* A protocol violation: the server shuts the socket down.
Violation ==
    /\ Reading /\ ~Expected(Front)
    /\ violated' = TRUE
    /\ live' = FALSE
    /\ c2s' = <<>>
    /\ s2c' = <<>>
    /\ UNCHANGED <<cvars, losses, svars, store, misread>>

\* TASK:JOIN returns; FREE; the next TURN starts a new writer task.
Joined ==
    /\ conn = "cancel" /\ wtask = "gone"
    /\ conn' = "serve"
    /\ wtask' = "none"
    /\ wfor' = None
    /\ whalt' = FALSE
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, wcode, store, ghost>>

\* END's give back done, or the writer task ended by a throw: the connection
\* reads on.
Ended ==
    /\ conn = "ending" /\ wtask \in {"idle", "gone"}
    /\ conn' = "serve"
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, wtask, wfor, whalt, wcode,
                   store, ghost>>

\* The chunk written, or the writer task ended by a throw: the connection
\* reads on.
Paged ==
    /\ conn = "paging" /\ wtask \in {"holding", "gone"}
    /\ conn' = "serve"
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, wtask, wfor, whalt, wcode,
                   store, ghost>>

\* The read sees the end of stream: the connection's loss, or the client's
\* shutdown after a halt lost the session, once the frames sent before it
\* are read. The finally halts the writer task.
SEof ==
    /\ conn = "serve" /\ (~live \/ (seen /\ c2s = <<>>))
    /\ conn' = "fin"
    /\ whalt' = TRUE
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, wtask, wfor, wcode, store,
                   ghost>>

\* A writer task's throw, kept, is thrown by the connection: at its next
\* frame's start (SERVE-FRAMES), or at WRITER-FAIL's wake of its read
\* (AWAIT-READABLE). The finally lists the
\* session as releasing, then shuts the socket down: the client's only end.
SFail ==
    /\ conn = "serve" /\ wcode
    /\ conn' = "fin" /\ whalt' = TRUE
    /\ live' = FALSE /\ c2s' = <<>> /\ s2c' = <<>>
    /\ UNCHANGED <<cvars, losses, wtask, wfor, wcode, store, ghost>>

\* Zen's stop halts the connection task at any of its waits, a send's between
\* slices included, or a throw ends its dispatch (PIN's E-BUSY or open,
\* FETCH's pread): the finally shuts the socket down first, then runs as at
\* the end of stream. It uses a loss.
Stop ==
    /\ live /\ losses > 0 /\ conn \in {"serve", "cancel", "ending", "paging"}
    /\ losses' = losses - 1
    /\ live' = FALSE /\ c2s' = <<>> /\ s2c' = <<>>
    /\ conn' = "fin" /\ whalt' = TRUE
    /\ UNCHANGED <<cvars, wtask, wfor, wcode, store, ghost>>

\* The finally's join of the writer task (an idle one ends at the halt).
FinJoin ==
    /\ conn = "fin" /\ wtask \in {"none", "idle", "gone"}
    /\ conn' = "close"
    /\ wtask' = "none"
    /\ wfor' = None
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, whalt, wcode, store, ghost>>

\* The finally closes every pin descriptor.
FinClose ==
    /\ conn = "close"
    /\ conn' = "stopgc"
    /\ pin' = [i \in Ids |-> 0]
    /\ desc' = [t \in Tokens |-> FALSE]
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, wtask, wfor, whalt, wcode,
                   turn, cst, cleft, sel, ghost>>

\* STOP-GC joins the collector, whose running copy its halt ends (CHalt),
\* then ends it.
FinGC ==
    /\ conn = "stopgc" /\ cst # "copy"
    /\ conn' = "ended"
    /\ cst' = IF cst = "done" THEN "done" ELSE "stopped"
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, wtask, wfor, whalt, wcode,
                   turn, cleft, sel, pin, desc, ghost>>

-----------------------------------------------------------------------------
\* The server's writer task.

\* WITH-TURN grants the store turn; the body re-reads SELECTED and pins its
\* token for the TURN's id. A queued waiter that is halted leaves the wait
\* (DbTurn passes a raced grant on), but a halt sent before the task arrives
\* does not stop it taking a free turn: ARRIVE serves no halt.
WTake ==
    /\ wtask = "waiting" /\ turn = "free"
    /\ turn' = "writer"
    /\ wtask' = "granted"
    /\ Pin(wfor)
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, conn, wfor, whalt, wcode,
                   cst, cleft, sel, ghost>>

\* The task stores holding, then sends GRANTED; nothing between serves a
\* halt, and an END handed over meanwhile is taken after the send.
WGrant ==
    /\ wtask = "granted"
    /\ wtask' = "holding"
    /\ s2c' = Send(s2c, Msg("GRANTED", wfor, 0))
    /\ UNCHANGED <<cvars, c2s, live, losses, conn, wfor, whalt, wcode, store,
                   ghost>>

\* The commit run: the task stores holding, then sends COMMITTED.
WCommit ==
    /\ wtask = "committing"
    /\ wtask' = "holding"
    /\ s2c' = Send(s2c, Msg("COMMITTED", wfor, 0))
    /\ UNCHANGED <<cvars, c2s, live, losses, conn, wfor, whalt, wcode, store,
                   ghost>>

\* The chunk passes SEALED and is written; the pwrite serves no halt.
WPages ==
    /\ wtask = "paging"
    /\ wtask' = "holding"
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, conn, wfor, whalt, wcode,
                   store, ghost>>

\* A halt unwinds the task: WITH-TURN gives the turn back, and its finally
\* removes the task's own pin.
WUnwind ==
    /\ whalt /\ wtask \in {"waiting", "granted", "holding", "committing"}
    /\ wtask' = "gone"
    /\ turn' = IF wtask = "waiting" THEN turn ELSE "free"
    /\ Unpin(wfor)
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, conn, wfor, whalt, wcode,
                   cst, cleft, sel, ghost>>

\* END: TX-ABORT, the pin removed, WRITE gives the turn back.
WEnd ==
    /\ wtask = "ending"
    /\ wtask' = "idle"
    /\ wfor' = None
    /\ turn' = "free"
    /\ Unpin(wfor)
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, conn, whalt, wcode, cst,
                   cleft, sel, ghost>>

\* A throw in the writer task while it holds the turn; the socket stays up
\* (SFail ends the session). One in its body (a failed COMMIT check, a PAGES
\* write, TX-ABORT's resize at END) keeps its code and wakes the connection
\* (WRITER-FAIL) before it leaves WITH-TURN, then unwinds as a halt does.
\* One in DB:WRITE's steps before the body (AWAIT-LOCK, OPEN) gives the turn
\* back first (failed), and WGone then keeps its code. It uses a loss, the
\* connection's end it brings.
WFail ==
    /\ live /\ losses > 0
    /\ wtask \in {"granted", "holding", "committing", "paging", "ending"}
    /\ losses' = losses - 1
    /\ turn' = "free" /\ Unpin(wfor)
    /\ IF wtask = "granted"
       THEN /\ wtask' = "failed" /\ UNCHANGED wcode
       ELSE /\ wtask' = "gone" /\ wcode' = TRUE
    /\ UNCHANGED <<cvars, c2s, s2c, live, conn, wfor, whalt, cst, cleft, sel,
                   ghost>>

\* The throw from before the body reaches the task's end (WRITER-TASK's
\* catch): its code kept and the connection woken (WRITER-FAIL), the task
\* ended.
WGone ==
    /\ wtask = "failed"
    /\ wtask' = "gone" /\ wcode' = TRUE
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, conn, wfor, whalt, store,
                   ghost>>

-----------------------------------------------------------------------------
\* DB:SERVE's collector.

\* RECLAIM-CURRENT takes the turn for its copy.
CTake ==
    /\ cst = "ready" /\ turn = "free"
    /\ turn' = "collector"
    /\ cst' = "copy"
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, svars, cleft, sel, pin, desc,
                   ghost>>

\* The new pair selected; the turn given back.
CCut ==
    /\ cst = "copy"
    /\ sel' = sel + 1
    /\ turn' = "free"
    /\ cst' = "cut"
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, svars, cleft, pin, desc,
                   ghost>>

\* RETIRE-INACTIVE, under the turn at the next attempt: the old pair's
\* names removed. Its data stays while a descriptor holds it.
CRetire ==
    /\ cst = "cut" /\ turn = "free"
    /\ cleft' = cleft - 1
    /\ cst' = IF cleft > 1 THEN "ready" ELSE "done"
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, svars, turn, sel, pin, desc,
                   ghost>>

\* STOP-GC's halt, served under the turn once WAIT-LOCK's wait is granted,
\* at a page of the pass's verifies or copy, or at COPY-TREE's next step:
\* the unwind discards the shadow pair, so the selection stays, and gives
\* the turn back.
CHalt ==
    /\ conn = "stopgc" /\ cst = "copy"
    /\ cst' = "stopped"
    /\ turn' = "free"
    /\ UNCHANGED <<cvars, c2s, s2c, live, losses, svars, cleft, sel, pin, desc,
                   ghost>>

-----------------------------------------------------------------------------

ReaderTask == Recv \/ Eof
Connection == SPin \/ SFetch \/ SUnpin \/ STurn \/ SCommit \/ SPages
              \/ SEnd \/ Violation \/ Joined \/ Ended \/ Paged \/ SEof
              \/ SFail \/ FinJoin \/ FinClose \/ FinGC
WriterTask == WTake \/ WGrant \/ WCommit \/ WPages \/ WUnwind \/ WEnd
              \/ WGone
Collector == CCut \/ CRetire \/ CHalt

Next == \/ \E w \in Writers : Ask(w) \/ Halt(w) \/ Commit(w) \/ Release(w)
                               \/ PagesHalt(w)
        \/ \E r \in Readers : RPin(r) \/ RFetch(r) \/ RUnpin(r) \/ RHalt(r)
        \/ HaltEnd \/ ReaderTask \/ Loss \/ Stop \/ WFail
        \/ Connection \/ WriterTask \/ CTake \/ Collector

Spec == Init /\ [][Next]_vars

\* Weak fairness on the server's tasks, the client's reader task and each
\* holding writer's end; asking, committing, pinning, fetching, unpinning,
\* halts, losses, Zen's stop, a writer-task throw and the start of a
\* collection are not fair. No action times out: a client that stays
\* connected but stalls holds the turn and its pins for ever, and the weak
\* fairness on its end assumes the stall away.
LiveSpec == Spec /\ WF_vars(Connection) /\ WF_vars(WriterTask)
            /\ WF_vars(Collector) /\ WF_vars(ReaderTask)
            /\ \A w \in Writers : WF_vars(Release(w))

\* Every FETCH served names a token with an open descriptor, so no read
\* meets a freed pair.
NoReadOfFreed == ~misread

\* One store turn holder: the writer task holds it from WTake to its give
\* back, the collector during its copy; and a client writer has the local
\* turn exactly while it asks, holds or commits.
OneHolder ==
    /\ (wtask \in {"granted", "holding", "committing", "paging", "ending"})
       = (turn = "writer")
    /\ (cst = "copy") = (turn = "collector")
    /\ \A w \in Writers :
           (wst[w] \in {"asking", "holding", "committing"}) = (lturn = w)

\* A client writer holding or committing its id: the writer task holds the
\* store turn for that id, or a throw has ended the task (its code kept, so
\* the connection serves no frame but END before it ends the session), or the
\* session has ended.
GrantMatches ==
    \A w \in Writers :
        wst[w] \in {"holding", "committing"} =>
            (turn = "writer" /\ wfor = w) \/ wcode \/ Ending

\* The writer task holds the store turn only for a client writer asking,
\* holding or committing, or whose END is in flight or being served, or for
\* an ended session the finally has yet to release.
NoTurnForNobody ==
    turn = "writer" =>
        \/ wst[wfor] \in {"asking", "holding", "committing"}
        \/ InFlight(Msg("END", wfor, 0))
        \/ whalt
        \/ wtask = "ending"
        \/ Ending

\* A writer id's pin lives only while the writer task holds the store turn
\* for it: END, a halt and a throw alike remove it, before the task ends.
OwnPin ==
    \A w \in Writers :
        pin[w] # 0 =>
            wfor = w /\ wtask \in {"granted", "holding", "committing", "paging",
                                 "ending"}

\* A reader's pin lives only while its snapshot pins, fetches or holds it,
\* or while its UNPIN is in flight, or until an ended session's finally
\* closes it: a halt in a PIN or FETCH wait leaves no pin behind.
NoStrayPin ==
    \A r \in Readers :
        pin[r] # 0 =>
            \/ rst[r] \in {"pinning", "pinned", "fetching", "fetched"}
            \/ InFlight(Msg("UNPIN", r, 0))
            \/ Ending

\* A client that keeps the protocol never meets a violation: each answer
\* finds the state it promises stored, and the TURN after an END finds the
\* writer task idle.
NoViolation == ~violated

\* Any end of the session, the connection's or the client's after a halt,
\* leads to the finally's end, with no store turn, pin or descriptor.
Released ==
    Ending ~> /\ conn = "ended"
             /\ turn = "free"
             /\ \A i \in Ids : pin[i] = 0
             /\ \A t \in Tokens : ~desc[t]

\* Every TURN, PIN and FETCH is answered, abandoned by a halt, or lost;
\* every COMMIT is answered or lost.
Served ==
    /\ \A w \in Writers :
           /\ wst[w] = "asking" ~> wst[w] \in {"holding", "done", "lost"}
           /\ wst[w] = "committing" ~> wst[w] \in {"holding", "lost"}
    /\ \A r \in Readers :
           /\ rst[r] = "pinning" ~> rst[r] \in {"pinned", "done", "lost"}
           /\ rst[r] = "fetching" ~> rst[r] \in {"fetched", "done", "lost"}
=============================================================================
