----------------------------- MODULE DbStoreLock -----------------------------
\* DB:SERVE's sessions against one store's flock, across the sessions of one
\* server process, and DB:DETACH's close of an attached client's session
\* (src/lib/db.f). Every word named here exists in src/lib/db.f.
\*
\* Server. A session greets with one op on one store: attach, create, drop
\* or copy, a copy locking its target as a create does (COPY-PINNED; its
\* source, pinned without a lock, is left out). STORE-LOCKED takes the
\* store's flock: a create makes the directory where absent
\* (MAKE-STORE-DIR, Mkdir); the directory at the path is opened, and when
\* absent made again for a create and refused missing otherwise
\* (OPEN-STORE, Open); its flock is tried under LISTED (TRY-LOCK, Try):
\* taken; held by a session of this process in its finally, listed in
\* RELEASING, which RELEASED-BY? matches by path, so the session is listed
\* in WAITING and waits (AWAIT-RELEASE, Wake, Halt); otherwise refused
\* busy. A directory a drop removed meanwhile, its link count 0, has its
\* flock released and is closed (CLOSE-LOCK), unlisted, and the path opened
\* again (STORE-LOCKED's retry, Links). Holding the flock, the op runs
\* (SERVE-ATTACH, SERVE-CREATE, SERVE-DROP, COPY-PINNED; Work): an attach
\* is refused missing with no root, else welcomed and served with its
\* database and collector until the client's end (End) or a throw in its
\* writer task, which WRITER-FAIL keeps and wakes the connection for, whose
\* read throws it, the socket still up (WriterFail); a create is
\* refused exists with a root, else makes one; a drop removes the root and
\* the directory. A REFUSE, or a create's or drop's WELCOME, ends the
\* session. The finally (SETTLE, RELEASE) lists the session in RELEASING
\* when it holds its flock (RELEASING+, List), shuts the socket down
\* (Shut), stops the writer task, closes the pairs and stops the collector
\* (FREE-DB's STOP-GC, Gc), and last releases its flock and closes the
\* directory (CLOSE-LOCK), and under the same hold of LISTED takes the
\* session out of RELEASING and frees, wakes and unlists every waiter
\* (UNLOCK, Unlock).
\*
\* Client. Lead is one client's session; Later is the same client's next
\* session, which greets once the client has seen Lead's end through the
\* server's end of stream: DETACH's return for an attach welcomed
\* (AWAIT-READER), a REFUSED, or a create's or drop's WELCOME, and then
\* AWAIT-END. Lead's client, attached, has one writer task, one snapshot
\* and DETACH. The writer takes the local writer turn and reads
\* DATABASE-SERVED under it (WITH-STABLE-WRITER): served, it uses the
\* record until its end; detached, E-STATE. The snapshot reads
\* DATABASE-SERVED unguarded to choose (OPEN-SNAPSHOT, OChoose), then
\* under db's gate is E-STATE when detached or unserved, else, the gate
\* still held, counts its handle on the record (HELD-SERVED's HANDLE+,
\* OHold and OCount), E-SESSION unless the session is live (it is C-CLOSED
\* once DETACH has decided); it closes its handle later (HANDLE-, OClose).
\* DETACH takes the turn only when free (WITH-FREE-TURN, DTry), decides
\* under db's gate: E-STATE with a handle open or opening, else the session
\* closed and db detached (CLOSING, DDecide); shuts the sending side down
\* (DShut), awaits the reader task's end (AWAIT-READER, DClose), then frees
\* the record (CLOSED-SERVED) and gives the turn back. The reader task ends
\* at the server's end of stream (READER, REnd). Other sessions' clients end
\* an attached session by shutting their sending side down (CEnd).
\*
\* Left out: a copy's source; a symbolic link at the path whose target is
\* absent, which MAKE-STORE-DIR finds and OPEN-STORE does not, so a create
\* is refused missing there; a DETACH halted before it or in its wait, a
\* halted AWAIT-END, a loss of the connection and the DETACH of a session a
\* halt lost (DbServe.tla's HaltEnd): after each the client's call returns
\* without the server's end after RELEASING+, promising no follow-up; Zen's
\* stop of a serving session, which ends it as End does, and the record's
\* lost state, which only a stop, a writer task's failure, a loss or a
\* halt's loss of the session reaches; another process's flock, which
\* refuses busy as a holder outside its finally does; other stores, whose
\* waiters an unlock also wakes and which try and wait again; the collector's copy, which Gc
\* halts at its next page and then waits for (DbServe.tla's CHalt and
\* FinGC); the frames a served session carries (DbServe.tla); the writer
\* turn's FIFO (DbTurn.tla).
EXTENDS Naturals, FiniteSets

\* Lead, Later: one client's session and its next. Others: other clients'
\* sessions. Halts: halts of a waiting session (Zen's stop).
CONSTANTS Lead, Later, Others, Halts

Sessions == {Lead, Later} \cup Others
None == "none"
Ops == {"attach", "create", "drop"}
\* Directories made at the path: the first, and one per drop at most.
Dirs == 0..(Cardinality(Sessions) + 1)
\* The finally's steps from RELEASING+ to UNLOCK.
Fin == {"fin", "shut", "gc"}

\* Server. op: the session's op, a copy as "create". pc: "idle" (not
\* greeted), "mkdir", "open", "try", "waiting", "links", "held" (flock
\* taken, link count checked), "serving" (an attach welcomed), "ending"
\* (answered or halted, the finally not yet begun), "fin" (RELEASING+
\* done), "shut" (socket shut down), "gc" (collector stopped), "done". fd:
\* the directory it opened, 0 for none. has: it holds that directory's
\* flock (CLIENT-HELD). ans: its answer. releasing, waitq: RELEASING and
\* WAITING. freed: CLIENT-FREED. shut: its socket is shut down. db: its
\* database and collector run in the store's directory.
\* Directory. made: directories made at the path; at: the one at the path,
\* 0 for none; root: it holds a root.
\* Client. cshut: the client has shut its sending side down. lturn: the
\* local writer turn's holder. wr: the writer, "idle", "served" (using the
\* record), "done", "estate". opn: the snapshot, "idle", "chose" (served
\* path chosen), "counting" (db's gate held, HANDLE+ to come), "open",
\* "closed", "estate". gate: db's gate's holder. dst: DETACH, "idle",
\* "turn", "decided", "awaiting", "closed", "estate". rec: Lead's served
\* record, "none" (not attached), "live", "closed" (C-CLOSED), "freed".
\* handles: its handles counted. detached: DATABASE-DETACHED. readEnd: the
\* reader task's loop has ended.
\* Ghosts. busyBy: the flock's holder that refused a session busy.
\* wrongBusy: a session was refused busy by a holder in its finally.
\* misuse: HANDLE+ ran on a freed record.
VARIABLES op, pc, fd, has, ans, releasing, waitq, freed, shut, db, halts,
          made, at, root,
          cshut, lturn, wr, opn, gate, dst, rec, handles,
          detached, readEnd,
          busyBy, wrongBusy, misuse
server == <<op, pc, fd, has, ans, releasing, waitq, freed, shut, db, halts>>
dir == <<made, at, root>>
client == <<cshut, lturn, wr, opn, gate, dst, rec, handles,
            detached, readEnd>>
ghost == <<busyBy, wrongBusy, misuse>>
vars == <<server, dir, client, ghost>>

TypeOK ==
    /\ op \in [Sessions -> Ops \cup {None}]
    /\ pc \in [Sessions -> {"idle", "mkdir", "open", "try", "waiting",
                            "links", "held", "serving", "ending", "fin",
                            "shut", "gc", "done"}]
    /\ fd \in [Sessions -> Dirs]
    /\ has \in [Sessions -> BOOLEAN]
    /\ ans \in [Sessions -> {None, "welcome", "missing", "busy", "exists"}]
    /\ releasing \in SUBSET Sessions
    /\ waitq \in SUBSET Sessions
    /\ freed \in [Sessions -> BOOLEAN]
    /\ shut \in [Sessions -> BOOLEAN]
    /\ db \in [Sessions -> BOOLEAN]
    /\ halts \in 0..Halts
    /\ made \in Dirs /\ at \in Dirs /\ root \in BOOLEAN
    /\ cshut \in [Sessions -> BOOLEAN]
    /\ lturn \in {None, "writer", "detach"}
    /\ wr \in {"idle", "served", "done", "estate"}
    /\ opn \in {"idle", "chose", "counting", "open", "closed", "estate"}
    /\ gate \in {None, "snapshot"}
    /\ dst \in {"idle", "turn", "decided", "awaiting", "closed", "estate"}
    /\ rec \in {"none", "live", "closed", "freed"}
    /\ handles \in 0..1
    /\ detached \in BOOLEAN /\ readEnd \in BOOLEAN
    /\ busyBy \in [Sessions -> Sessions \cup {None}]
    /\ wrongBusy \in BOOLEAN /\ misuse \in BOOLEAN

Init ==
    /\ op = [s \in Sessions |-> None]
    /\ pc = [s \in Sessions |-> "idle"]
    /\ fd = [s \in Sessions |-> 0]
    /\ has = [s \in Sessions |-> FALSE]
    /\ ans = [s \in Sessions |-> None]
    /\ releasing = {} /\ waitq = {}
    /\ freed = [s \in Sessions |-> FALSE]
    /\ shut = [s \in Sessions |-> FALSE]
    /\ db = [s \in Sessions |-> FALSE]
    /\ halts = Halts
    /\ made = 1 /\ at = 1 /\ root = TRUE
    /\ cshut = [s \in Sessions |-> FALSE]
    /\ lturn = None /\ wr = "idle" /\ opn = "idle" /\ gate = None
    /\ dst = "idle" /\ rec = "none" /\ handles = 0
    /\ detached = FALSE /\ readEnd = FALSE
    /\ busyBy = [s \in Sessions |-> None]
    /\ wrongBusy = FALSE /\ misuse = FALSE

\* The sessions holding directory g's flock.
Holder(g) == {t \in Sessions : fd[t] = g /\ has[t]}
\* A session acts in the store's directory: from its flock's check to its
\* op's end, and while its database and collector run.
Acting(s) == pc[s] = "held" \/ db[s]
Go(s, p) == pc' = [pc EXCEPT ![s] = p]
Answer(s, a) == ans' = [ans EXCEPT ![s] = a]

-----------------------------------------------------------------------------
\* The server's session (STORE-LOCKED, the ops, RELEASE).

\* Lead's client has seen Lead's end through the server's end of stream.
Seen == IF op[Lead] = "attach" /\ ans[Lead] = "welcome" THEN dst = "closed"
        ELSE ans[Lead] # None /\ shut[Lead]

\* HELLO read: GREET's dispatch to the op.
Greet(s, o) ==
    /\ pc[s] = "idle" /\ (s = Later => Seen)
    /\ op' = [op EXCEPT ![s] = o]
    /\ Go(s, IF o = "create" THEN "mkdir" ELSE "open")
    /\ UNCHANGED <<fd, has, ans, releasing, waitq, freed, shut, db, halts, dir,
                   client, ghost>>

\* MAKE-STORE-DIR: the directory made where absent, EEXIST passed.
Mkdir(s) ==
    /\ pc[s] = "mkdir"
    /\ IF at = 0 THEN made' = made + 1 /\ at' = made + 1 /\ root' = FALSE
                 ELSE UNCHANGED dir
    /\ Go(s, "open")
    /\ UNCHANGED <<op, fd, has, ans, releasing, waitq, freed, shut, db, halts,
                   client, ghost>>

\* OPEN-STORE: the directory at the path opened; ENOENT makes it again for
\* a create (STORE-LOCKED's loop) and refuses an attach or a drop missing.
Open(s) ==
    /\ pc[s] = "open"
    /\ IF at # 0 THEN Go(s, "try") /\ fd' = [fd EXCEPT ![s] = at]
                      /\ UNCHANGED ans
       ELSE IF op[s] = "create" THEN Go(s, "mkdir") /\ UNCHANGED <<fd, ans>>
       ELSE Go(s, "ending") /\ Answer(s, "missing") /\ UNCHANGED fd
    /\ UNCHANGED <<op, has, releasing, waitq, freed, shut, db, halts, dir,
                   client, ghost>>

\* TRY-LOCK under LISTED: the flock taken; or, a session in RELEASING at
\* the path (RELEASED-BY?), listed in WAITING; or refused busy.
Try(s) ==
    /\ pc[s] = "try"
    /\ IF Holder(fd[s]) = {}
       THEN /\ has' = [has EXCEPT ![s] = TRUE] /\ Go(s, "links")
            /\ UNCHANGED <<ans, waitq, freed, busyBy, wrongBusy>>
       ELSE IF releasing # {}
       THEN /\ waitq' = waitq \cup {s} /\ freed' = [freed EXCEPT ![s] = FALSE]
            /\ Go(s, "waiting")
            /\ UNCHANGED <<has, ans, busyBy, wrongBusy>>
       ELSE LET h == CHOOSE t \in Holder(fd[s]) : TRUE
            IN /\ Go(s, "ending") /\ Answer(s, "busy")
               /\ busyBy' = [busyBy EXCEPT ![s] = h]
               /\ wrongBusy' = (wrongBusy \/ pc[h] \in Fin)
               /\ UNCHANGED <<has, waitq, freed>>
    /\ UNCHANGED <<op, fd, releasing, shut, db, halts, dir, client, misuse>>

\* AWAIT-RELEASE: freed by an unlock, LOCK-STORE tries again.
Wake(s) ==
    /\ pc[s] = "waiting" /\ freed[s]
    /\ Go(s, "try")
    /\ UNCHANGED <<op, fd, has, ans, releasing, waitq, freed, shut, db, halts,
                   dir, client, ghost>>

\* A halt in AWAIT-RELEASE: its finally takes the session out of WAITING
\* when no unlock has, and the session ends.
Halt(s) ==
    /\ pc[s] = "waiting" /\ halts > 0
    /\ halts' = halts - 1
    /\ waitq' = IF freed[s] THEN waitq ELSE waitq \ {s}
    /\ Go(s, "ending")
    /\ UNCHANGED <<op, fd, has, ans, releasing, freed, shut, db, dir, client,
                   ghost>>

\* STORE-LOCKED's FD-LINKS: a directory a drop removed, link count 0, its
\* flock released and closed (CLOSE-LOCK), unlisted, and the path made (a
\* create) and opened again.
Links(s) ==
    /\ pc[s] = "links"
    /\ IF fd[s] # at
       THEN /\ fd' = [fd EXCEPT ![s] = 0] /\ has' = [has EXCEPT ![s] = FALSE]
            /\ Go(s, IF op[s] = "create" THEN "mkdir" ELSE "open")
       ELSE Go(s, "held") /\ UNCHANGED <<fd, has>>
    /\ UNCHANGED <<op, ans, releasing, waitq, freed, shut, db, halts, dir,
                   client, ghost>>

\* The op under the flock: SERVE-ATTACH, SERVE-CREATE (COPY-PINNED), or
\* SERVE-DROP. An attach's WELCOME read is ATTACH's return.
Work(s) ==
    /\ pc[s] = "held"
    /\ CASE op[s] = "attach" ->
              IF root
              THEN /\ Go(s, "serving") /\ Answer(s, "welcome")
                   /\ db' = [db EXCEPT ![s] = TRUE]
                   /\ rec' = IF s = Lead THEN "live" ELSE rec
                   /\ UNCHANGED dir
              ELSE /\ Go(s, "ending") /\ Answer(s, "missing")
                   /\ UNCHANGED <<db, rec, dir>>
         [] op[s] = "create" ->
              /\ Go(s, "ending")
              /\ IF root THEN Answer(s, "exists") /\ UNCHANGED root
                         ELSE Answer(s, "welcome") /\ root' = TRUE
              /\ UNCHANGED <<db, rec, made, at>>
         [] op[s] = "drop" ->
              /\ Go(s, "ending") /\ Answer(s, "welcome")
              /\ root' = FALSE /\ at' = 0
              /\ UNCHANGED <<db, rec, made>>
    /\ UNCHANGED <<op, fd, has, releasing, waitq, freed, shut, halts, cshut,
                   lturn, wr, opn, gate, dst, handles, detached,
                   readEnd, ghost>>

\* A served session ends at its client's end of stream.
End(s) ==
    /\ pc[s] = "serving" /\ cshut[s]
    /\ Go(s, "ending")
    /\ UNCHANGED <<op, fd, has, ans, releasing, waitq, freed, shut, db, halts,
                   dir, client, ghost>>

\* A throw in a served session's writer task: WRITER-FAIL keeps its code and
\* wakes the connection, whose read throws it (AWAIT-READABLE), or its frame
\* loop at the next frame; the session ends with its socket up, so its
\* client sees the end only at RELEASE's shutdown after RELEASING+ (Shut).
WriterFail(s) ==
    /\ pc[s] = "serving"
    /\ Go(s, "ending")
    /\ UNCHANGED <<op, fd, has, ans, releasing, waitq, freed, shut, db, halts,
                   dir, client, ghost>>

\* RELEASE's RELEASING+: the session listed when it holds its flock.
List(s) ==
    /\ pc[s] = "ending"
    /\ releasing' = IF has[s] THEN releasing \cup {s} ELSE releasing
    /\ Go(s, "fin")
    /\ UNCHANGED <<op, fd, has, ans, waitq, freed, shut, db, halts, dir,
                   client, ghost>>

\* RELEASE's shutdown of the socket: the client sees the end of stream.
Shut(s) ==
    /\ pc[s] = "fin"
    /\ shut' = [shut EXCEPT ![s] = TRUE]
    /\ Go(s, "shut")
    /\ UNCHANGED <<op, fd, has, ans, releasing, waitq, freed, db, halts, dir,
                   client, ghost>>

\* RELEASE's STOP-WRITER, CLOSE-PAIRS and FREE-DB, whose STOP-GC ends the
\* collector's work in the directory.
Gc(s) ==
    /\ pc[s] = "shut"
    /\ db' = [db EXCEPT ![s] = FALSE]
    /\ Go(s, "gc")
    /\ UNCHANGED <<op, fd, has, ans, releasing, waitq, freed, shut, halts, dir,
                   client, ghost>>

\* UNLOCK, under one hold of LISTED: its flock released and the directory
\* closed (CLOSE-LOCK); a holder taken out of RELEASING and every waiter
\* freed and unlisted.
Unlock(s) ==
    /\ pc[s] = "gc"
    /\ fd' = [fd EXCEPT ![s] = 0] /\ has' = [has EXCEPT ![s] = FALSE]
    /\ IF has[s]
       THEN /\ releasing' = releasing \ {s}
            /\ freed' = [t \in Sessions |-> freed[t] \/ t \in waitq]
            /\ waitq' = {}
       ELSE UNCHANGED <<releasing, freed, waitq>>
    /\ Go(s, "done")
    /\ UNCHANGED <<op, ans, shut, db, halts, dir, client, ghost>>

Server(s) == Mkdir(s) \/ Open(s) \/ Try(s) \/ Wake(s) \/ Links(s) \/ Work(s)
             \/ End(s) \/ List(s) \/ Shut(s) \/ Gc(s) \/ Unlock(s)

-----------------------------------------------------------------------------
\* The clients.

\* Another client ends its attached session: its sending side shut down.
CEnd(s) ==
    /\ s # Lead /\ pc[s] = "serving" /\ ~cshut[s]
    /\ cshut' = [cshut EXCEPT ![s] = TRUE]
    /\ UNCHANGED <<server, dir, lturn, wr, opn, gate, dst, rec,
                   handles, detached, readEnd, ghost>>

Attached == rec # "none"
cOnly == <<server, dir, cshut, ghost>>

\* READER: the loop ends at the server's end of stream. After DETACH's
\* decision the record stays closed; after a writer task's failure the
\* record's lost state is left out, so it stays live.
REnd ==
    /\ rec \in {"live", "closed"} /\ ~readEnd /\ shut[Lead]
    /\ readEnd' = TRUE
    /\ UNCHANGED <<cOnly, lturn, wr, opn, gate, dst, rec, handles, detached>>

\* WITH-STABLE-WRITER: the local turn, DATABASE-SERVED read under it:
\* served, the record used (SERVED-WRITER); else STORED's E-STATE.
WTake ==
    /\ wr = "idle" /\ Attached /\ lturn = None
    /\ IF rec # "freed" THEN wr' = "served" /\ lturn' = "writer"
                        ELSE wr' = "estate" /\ UNCHANGED lturn
    /\ UNCHANGED <<cOnly, opn, gate, dst, rec, handles, detached,
                   readEnd>>

\* The writer's body ends, END sent, the turn given back.
WEnd ==
    /\ wr = "served"
    /\ wr' = "done" /\ lturn' = None
    /\ UNCHANGED <<cOnly, opn, gate, dst, rec, handles, detached,
                   readEnd>>

\* OPEN-SNAPSHOT's unguarded read of DATABASE-SERVED: served, or STORED's
\* E-STATE.
OChoose ==
    /\ opn = "idle" /\ Attached
    /\ opn' = IF rec # "freed" THEN "chose" ELSE "estate"
    /\ UNCHANGED <<cOnly, lturn, wr, gate, dst, rec, handles,
                   detached, readEnd>>

\* HELD-SERVED under db's gate: E-STATE when detached or unserved, else the
\* gate kept for HANDLE+.
OHold ==
    /\ opn = "chose" /\ gate = None
    /\ IF detached \/ rec = "freed"
       THEN opn' = "estate" /\ UNCHANGED gate
       ELSE opn' = "counting" /\ gate' = "snapshot"
    /\ UNCHANGED <<cOnly, lturn, wr, dst, rec, handles, detached, readEnd>>

\* HANDLE+ on the record, under its own gate: counted while live, else
\* E-SESSION; then db's gate let go.
OCount ==
    /\ opn = "counting"
    /\ misuse' = (misuse \/ rec = "freed")
    /\ IF rec = "live" THEN opn' = "open" /\ handles' = handles + 1
                       ELSE opn' = "estate" /\ UNCHANGED handles
    /\ gate' = None
    /\ UNCHANGED <<server, dir, cshut, busyBy, wrongBusy, lturn,
                   wr, dst, rec, detached, readEnd>>

\* The snapshot's close: HANDLE-.
OClose ==
    /\ opn = "open"
    /\ opn' = "closed" /\ handles' = handles - 1
    /\ UNCHANGED <<cOnly, lturn, wr, gate, dst, rec, detached,
                   readEnd>>

\* DETACH's WITH-FREE-TURN: the turn taken when free, else E-STATE; a
\* caller may call DETACH again.
DTry ==
    /\ dst \in {"idle", "estate"} /\ rec \notin {"none", "freed"}
    /\ IF lturn = None THEN lturn' = "detach" /\ dst' = "turn"
                       ELSE dst' = "estate" /\ UNCHANGED lturn
    /\ UNCHANGED <<cOnly, wr, opn, gate, rec, handles, detached,
                   readEnd>>

\* CLOSE-SERVED's decision under db's gate (CLOSING): E-STATE with a handle
\* counted, the turn given back; else the session closed and db detached.
DDecide ==
    /\ dst = "turn" /\ gate = None
    /\ IF handles # 0
       THEN dst' = "estate" /\ lturn' = None /\ UNCHANGED <<rec, detached>>
       ELSE dst' = "decided" /\ rec' = "closed" /\ detached' = TRUE
            /\ UNCHANGED lturn
    /\ UNCHANGED <<cOnly, wr, opn, gate, handles, readEnd>>

\* CLOSE-SERVED's shutdown of the sending side.
DShut ==
    /\ dst = "decided"
    /\ dst' = "awaiting" /\ cshut' = [cshut EXCEPT ![Lead] = TRUE]
    /\ UNCHANGED <<server, dir, ghost, lturn, wr, opn, gate, rec,
                   handles, detached, readEnd>>

\* AWAIT-READER's end, then CLOSED-SERVED: the record freed, DETACH returns
\* and gives the turn back.
DClose ==
    /\ dst = "awaiting" /\ readEnd
    /\ dst' = "closed" /\ rec' = "freed" /\ lturn' = None
    /\ UNCHANGED <<cOnly, wr, opn, gate, handles, detached,
                   readEnd>>

Client == REnd \/ DDecide \/ DShut \/ DClose \/ OCount

Next == \/ \E s \in Sessions : \/ \E o \in Ops : Greet(s, o)
                               \/ Server(s) \/ Halt(s) \/ WriterFail(s)
                               \/ CEnd(s)
        \/ WTake \/ WEnd \/ OChoose \/ OHold \/ OClose \/ DTry
        \/ Client

Spec == Init /\ [][Next]_vars

\* Weak fairness of each session's server steps, of the reader task and of
\* DETACH's and HANDLE+'s steps once begun. Greetings, a client's end, a
\* halt, a writer task's failure, the writer, the snapshot's open and close
\* and DETACH's call are not fair: a client that never ends its session
\* holds its flock for ever, by design, and others are refused busy
\* meanwhile.
LiveSpec == Spec /\ (\A s \in Sessions : WF_vars(Server(s))) /\ WF_vars(Client)

\* At most one session acts in the store's directory, and a session acts only
\* holding the flock of the directory at the path: no two sessions hold one
\* store, and none acts in a removed directory.
OneHolder ==
    /\ \A s, t \in Sessions : s # t => ~(Acting(s) /\ Acting(t))
    /\ \A s \in Sessions : Acting(s) => has[s] /\ fd[s] = at /\ at # 0

\* A releasing session's waiters proceed only after its unlock: a session is
\* refused busy only by a holder outside its finally; WAITING lists only
\* waiting sessions; and a waiting session not yet freed is listed while a
\* release is listed, which will free it.
BusyRight == ~wrongBusy
NoLostWake ==
    /\ \A s \in waitq : pc[s] = "waiting"
    /\ \A s \in Sessions :
           pc[s] = "waiting" /\ ~freed[s] => s \in waitq /\ releasing # {}

\* A client's next session after it has seen the end of its last, by
\* DETACH (after a writer task's failure too) or the end of stream after a
\* WELCOME or a REFUSED, is never refused busy by that last session.
NoSelfBusy == busyBy[Later] # Lead

\* DETACH never frees the record under a writer, a counted handle or a
\* HANDLE+.
NoFreedUse ==
    /\ ~misuse
    /\ wr = "served" => rec # "freed"
    /\ opn = "open" => rec # "freed"

\* Every lock attempt ends: taken, or refused, or halted, a create Open
\* sends back to Mkdir included.
Answered ==
    \A s \in Sessions :
        pc[s] \in {"mkdir", "open", "try", "waiting", "links", "held"} ~>
            pc[s] \notin {"mkdir", "open", "try", "waiting", "links", "held"}

\* Every ended session finishes its finally holding no directory, out of
\* both lists.
Released ==
    \A s \in Sessions :
        pc[s] = "ending" ~>
            /\ pc[s] = "done" /\ fd[s] = 0 /\ ~has[s]
            /\ s \notin releasing /\ s \notin waitq

\* A DETACH that has decided to close returns.
Detached == dst \in {"decided", "awaiting"} ~> dst = "closed"
=============================================================================
