------------------------------- MODULE PgPool -------------------------------
\* PG's pool (src/lib/pg-pool.f): borrowers, each running BORROW-MACHINE once
\* per WITH-CONNECTION or WITH-CONNECTION-OF, the connections the pool made, its queue and the
\* server's room. Each action named after a line of the table is that line's
\* sense and action, done under the pool's facility as the code does:
\* TakeIdle ASKED's `idle`, DropEnded a TAKE-IDLE whose ENDED? found the
\* connection ended, AskNone `none`, AskBehind `behind` with JOIN-TAIL;
\* Connected `connected` with PASS-ON, Full `full` with JOIN-FULL, which keeps
\* the room known full (`known`), and its SERVE-IDLE,
\* Freed `freed`, Crowded `crowded` with WAIT-ROOM, Failed `failed` with FAIL
\* and HEIR-ENDS; SetUp SET-UP's
\* `ready`; Handed, Vacated (INHERIT), HeadDue (`due` with PASS-ON) and
\* QuitQueue the waiting lines;
\* ResetReady and ResetFailed RESET's `ready` and `failed` (DISCARD), which
\* reset a marked connection or find it cannot be; ReturnClean GIVE-BACK,
\* ReturnDirty GIVE-DIRTY, which hands it to the head waiter marked or drops
\* it, ReturnBroken DROP-HELD, for a connection pg.f closed. Expire is the
\* pool's reaper (REAPER's SHED) dropping an idle connection once the pool's
\* idle bound has passed since its give-back. Due is ROOM-MAX-MS passing
\* since the last `full`, so the room is no longer known full, which ends
\* the head waiter's wait on that deadline (WAITED). A dropped
\* connection is half-closed and closing, its session the server's until
\* ServerEnds, and its own drain task reads it from the drop: DrainEnds is
\* that task closing it at end of file and letting its room go (LOSE).
\* HaltResetting is a halt in a reset, which BORROW-FINISH ends by returning
\* the connection marked; SetupFailed a halt or throw in a setup, which it
\* ends as a halt in a reset, giving the connection back as a dirty return,
\* or a broken one when pg.f closed it. StartConnect and Refused are the
\* connect quotation CONNECTED? runs: the server takes the connection while
\* it has room, else rejects it 53300, which REFUSED reads under the
\* facility. Halt is WAITED's `halted` input, chosen while the borrower was
\* given nothing; QuitQueue then reads what it was given under the facility.
\* HaltConnecting is a halt or throw out of the connect quotation, or a halt
\* in WAIT-ROOM's wait, which ends the borrow outside the table (BORROW-END's
\* HEIR-ENDS); the model leaves WAIT-ROOM's time out: Crowded readies the
\* next connect at once. A halt or throw in
\* a holder's body reaches ReturnClean or ReturnDirty through
\* WITH-CONNECTION-OF's finally, so it is no action of its own. POOL-CLOSE runs
\* once no borrow runs, so it is no action. A clean return the idle list
\* cannot grow to hold, or a drop whose drain cannot start, closes the
\* connection at once and lets its room go, the borrow ending with the
\* allocation's fault, or the reaper going on when it dropped the
\* connection; the model leaves allocation failures out.
\*
\* The server ends connections the pool does not know have ended: a dead
\* connection takes no room, and the pool finds it ended only when ENDED?,
\* RETURNED or a closing connection's end of file reads it; none need find
\* it at once. Other clients take and leave room. The pool's live count
\* (POOL-REC-LIVE) is Live's size here, and dialing is POOL-REC-DIALING: the
\* pool has one connect in flight at a time. known is ROOM-FULL?: a `full`
\* refusal whose ROOM-MAX-MS has not passed, no session's count having ended
\* since; while it holds, a borrower with none idle queues rather than connect,
\* so no connect starts.
\*
\* Each borrower is of one party, a set of Parties: the queue is a line of
\* the parties that have waiters, each with its own line of waiters.
EXTENDS Naturals, Sequences, FiniteSets

CONSTANTS Borrowers, Parties, NConns, Limit, NoOne

\* Parties partitions Borrowers: each borrower's party.
PartyOf(b) == CHOOSE y \in Parties : b \in y

Conns == 1..NConns

\* bst: each borrower's machine state, or "out" outside a borrow. given: what
\* a return or a vacancy gave a waiter. heir: holds the pool's one connect.
\* rej: its connect was rejected 53300 and REFUSED has not yet read it.
\* halting: WAITED answered `halted` and QuitQueue has not run. conn: the
\* connection it holds or is opening, 0 for none. cst: each connection's
\* state, holder its borrower while lent, dead whether the
\* server ended it, busy whether it is not IDLE? (a statement in flight, an
\* open or failed transaction), dirty whether it is marked for a reset.
\* line: the parties that have waiters, head first, and waits: each party's
\* waiters, first first. others: room other clients hold.
\* freedSince: a session's count ended (POOL-REC-FREED moved) since the
\* borrower's connect began (BORROW-SEEN). dialing: a connect of the pool is
\* in flight. known: the room is known full. History: passed[b][y] counts
\* the grants
\* to party y that passed waiter b since it joined or its party's last turn;
\* vacWit: the waiters queued when a borrower was told to connect, whose
\* counts its connect, or its hand once ahead, moves; ahead: the borrower
\* waits at its party's head after `full`; Crowding: a borrower was crowded
\* and has not since connected, failed, halted or gone `full`.
VARIABLES bst, given, heir, rej, halting, conn, cst, holder, dead, busy,
          dirty, line, waits, others, freedSince, dialing, known,
          passed, vacWit, ahead, Crowding
vars == <<bst, given, heir, rej, halting, conn, cst, holder, dead, busy,
          dirty, line, waits, others, freedSince, dialing, known,
          passed, vacWit, ahead, Crowding>>

BStates == {"out", "asking", "connecting", "setting-up", "waiting",
            "resetting", "holding", "ended"}
Gifts == {"nothing", "handed", "vacated"}
CStates == {"absent", "connecting", "idle", "lent", "closing", "closed"}

Idle == {c \in Conns : cst[c] = "idle"}
\* The pool's sessions, which take the server's room until they end.
Sessions == {c \in Conns : cst[c] \in {"idle", "lent", "closing"}}
\* The connections the pool counts live: each until its session ends.
Live == Sessions
Used == Cardinality({c \in Sessions : ~dead[c]}) + others
InLine(b, w) == \E i \in 1..Len(w[PartyOf(b)]) : w[PartyOf(b)][i] = b
Queued(b) == InLine(b, waits)
\* The head waiter: the head party's first.
HeadWaiter == Head(waits[Head(line)])
LineWithout(y) == SelectSeq(line, LAMBDA x : x # y)
\* QUIT-QUEUE's UNLINK: the waiter leaves its party's line, and a party it
\* leaves empty leaves the queue's.
Without(b) ==
    /\ waits' = [waits EXCEPT ![PartyOf(b)] = SelectSeq(@, LAMBDA x : x # b)]
    /\ line' = IF Len(waits[PartyOf(b)]) = 1
               THEN LineWithout(PartyOf(b)) ELSE line
\* DEQUEUE: the head waiter leaves; its party goes to the line's end if it
\* still has waiters, else leaves the line.
DequeueLine == IF Tail(waits[Head(line)]) = <<>> THEN Tail(line)
               ELSE Append(Tail(line), Head(line))
Dequeue ==
    /\ line' = DequeueLine
    /\ waits' = [waits EXCEPT ![Head(line)] = Tail(@)]
\* VACATE: the pool's one connect goes to the head waiter, if any, which
\* connects itself; with nobody waiting no connect is in flight. PASS-ON,
\* HEIR-ENDS and QUIT-QUEUE pass it on so.
Vacate ==
    /\ IF line = <<>> THEN UNCHANGED <<line, waits, given>>
       ELSE /\ Dequeue
            /\ given' = [given EXCEPT ![HeadWaiter] = "vacated"]
    /\ dialing' = (line # <<>>)

\* LOSE: the pool lost a live connection: the head waiter connects itself,
\* unless a connect is in flight, which then tries the room again on 53300
\* (`freed`).
Lose ==
    IF dialing THEN UNCHANGED <<line, waits, given, dialing>> ELSE Vacate

\* UNCOUNT: a session's count ends, which each connecting borrower sees, and
\* the room is no longer known full.
Freeing ==
    /\ freedSince' =
          [x \in Borrowers |-> freedSince[x] \/ bst[x] = "connecting"]
    /\ known' = FALSE

Zero == [y \in Parties |-> 0]

Init ==
    /\ bst = [b \in Borrowers |-> "out"]
    /\ given = [b \in Borrowers |-> "nothing"]
    /\ heir = [b \in Borrowers |-> FALSE]
    /\ rej = [b \in Borrowers |-> FALSE]
    /\ halting = [b \in Borrowers |-> FALSE]
    /\ conn = [b \in Borrowers |-> 0]
    /\ cst = [c \in Conns |-> "absent"]
    /\ holder = [c \in Conns |-> NoOne]
    /\ dead = [c \in Conns |-> FALSE]
    /\ busy = [c \in Conns |-> FALSE]
    /\ dirty = [c \in Conns |-> FALSE]
    /\ line = <<>>
    /\ waits = [y \in Parties |-> <<>>]
    /\ others = 0
    /\ freedSince = [b \in Borrowers |-> FALSE]
    /\ dialing = FALSE
    /\ known = FALSE
    /\ passed = [b \in Borrowers |-> Zero]
    /\ vacWit = [b \in Borrowers |-> {}]
    /\ ahead = [b \in Borrowers |-> FALSE]
    /\ Crowding = FALSE

\* A WITH-CONNECTION or WITH-CONNECTION-OF starts a borrow.
Ask(b) ==
    /\ bst[b] \in {"out", "ended"}
    /\ bst' = [bst EXCEPT ![b] = "asking"]
    /\ given' = [given EXCEPT ![b] = "nothing"]
    /\ heir' = [heir EXCEPT ![b] = FALSE]
    /\ UNCHANGED <<rej, halting, conn, cst, holder, dead, busy, dirty, line,
                   waits, others, freedSince, dialing, known>>

\* ENDED? need not find a dead connection, so a dead one may be lent.
TakeIdle(b, c) ==
    /\ bst[b] = "asking" /\ cst[c] = "idle"
    /\ bst' = [bst EXCEPT ![b] = "holding"]
    /\ conn' = [conn EXCEPT ![b] = c]
    /\ cst' = [cst EXCEPT ![c] = "lent"]
    /\ holder' = [holder EXCEPT ![c] = b]
    /\ UNCHANGED <<given, heir, rej, halting, dead, busy, dirty, line, waits,
                   others, freedSince, dialing, known>>

DropEnded(b, c) ==
    /\ bst[b] = "asking" /\ cst[c] = "idle" /\ dead[c]
    /\ cst' = [cst EXCEPT ![c] = "closed"]
    /\ dead' = [dead EXCEPT ![c] = FALSE]
    /\ Lose
    /\ Freeing
    /\ UNCHANGED <<bst, heir, rej, halting, conn, holder, busy, dirty,
                   others>>

\* The borrower takes the pool's one connect.
AskNone(b) ==
    /\ bst[b] = "asking" /\ Idle = {} /\ line = <<>> /\ ~dialing /\ ~known
    /\ bst' = [bst EXCEPT ![b] = "connecting"]
    /\ heir' = [heir EXCEPT ![b] = TRUE]
    /\ dialing' = TRUE
    /\ UNCHANGED <<given, rej, halting, conn, cst, holder, dead, busy,
                   dirty, line, waits, others, freedSince, known>>

\* Behind the queue, a connect in flight or a room known full.
AskBehind(b) ==
    /\ bst[b] = "asking" /\ Idle = {} /\ (line # <<>> \/ dialing \/ known)
    /\ bst' = [bst EXCEPT ![b] = "waiting"]
    /\ given' = [given EXCEPT ![b] = "nothing"]
    /\ waits' = [waits EXCEPT ![PartyOf(b)] = Append(@, b)]
    /\ line' = IF waits[PartyOf(b)] = <<>>
               THEN Append(line, PartyOf(b)) ELSE line
    /\ UNCHANGED <<heir, rej, halting, conn, cst, holder, dead, busy, dirty,
                   others, freedSince, dialing, known>>

Asking(b) ==
    \/ \E c \in Conns : TakeIdle(b, c) \/ DropEnded(b, c)
    \/ AskNone(b) \/ AskBehind(b)

\* SHELVE: a dropped connection leaves its borrower for its drain task.
Shelve(b, c) ==
    /\ holder' = [holder EXCEPT ![c] = NoOne]
    /\ conn' = [conn EXCEPT ![b] = 0]

\* The model's ids bound how many connections it explores: a connecting
\* borrower that finds no free id waits until one closes, a wait the code,
\* which counts no ids, never makes.
StartConnect(b, c) ==
    /\ bst[b] = "connecting" /\ conn[b] = 0 /\ ~rej[b]
    /\ cst[c] \in {"absent", "closed"}
    /\ cst' = [cst EXCEPT ![c] = "connecting"]
    /\ conn' = [conn EXCEPT ![b] = c]
    /\ dead' = [dead EXCEPT ![c] = FALSE]
    /\ busy' = [busy EXCEPT ![c] = FALSE]
    /\ dirty' = [dirty EXCEPT ![c] = FALSE]
    /\ freedSince' = [freedSince EXCEPT ![b] = FALSE]
    /\ UNCHANGED <<bst, given, heir, rej, halting, holder, line, waits, others,
                   dialing, known>>

Opening(b) == conn[b] # 0 /\ cst[conn[b]] = "connecting"

Connected(b) ==
    /\ bst[b] = "connecting" /\ Opening(b) /\ Used < Limit
    /\ bst' = [bst EXCEPT ![b] = "setting-up"]
    /\ heir' = [heir EXCEPT ![b] = FALSE]
    /\ cst' = [cst EXCEPT ![conn[b]] = "lent"]
    /\ holder' = [holder EXCEPT ![conn[b]] = b]
    /\ Vacate
    /\ UNCHANGED <<rej, halting, conn, dead, busy, dirty,
                   others, freedSince, known>>

Refused(b) ==
    /\ bst[b] = "connecting" /\ Opening(b) /\ Used >= Limit
    /\ cst' = [cst EXCEPT ![conn[b]] = "absent"]
    /\ conn' = [conn EXCEPT ![b] = 0]
    /\ rej' = [rej EXCEPT ![b] = TRUE]
    /\ UNCHANGED <<bst, given, heir, halting, holder, dead, busy, dirty, line,
                   waits, others, freedSince, dialing, known>>

\* JOIN-FULL joins its party's line at its head, and its party the line at
\* its head, then SERVE-IDLE gives idle connections to head waiters. A
\* connection is idle only while nobody waits, so b is then the one waiter:
\* it takes an idle connection, or the one it tries ended, which vacates it.
\* No connect is then in flight, but the one a vacancy tells b to make.
\* JOIN-FULL keeps the refusal, the room known full, unless the idle
\* connection SERVE-IDLE tries ended, which ends a session's count.
Full(b) ==
    /\ bst[b] = "connecting" /\ rej[b] /\ Live # {} /\ ~freedSince[b]
    /\ bst' = [bst EXCEPT ![b] = "waiting"]
    /\ heir' = [heir EXCEPT ![b] = FALSE]
    /\ rej' = [rej EXCEPT ![b] = FALSE]
    /\ \/ /\ Idle = {}
          /\ waits' = [waits EXCEPT ![PartyOf(b)] = <<b>> \o @]
          /\ line' = <<PartyOf(b)>> \o LineWithout(PartyOf(b))
          /\ given' = [given EXCEPT ![b] = "nothing"]
          /\ dialing' = FALSE
          /\ known' = TRUE
          /\ UNCHANGED <<conn, cst, holder, dead, freedSince>>
       \/ \E c \in Idle :
             /\ UNCHANGED <<line, waits>>
             /\ \/ /\ given' = [given EXCEPT ![b] = "handed"]
                   /\ conn' = [conn EXCEPT ![b] = c]
                   /\ cst' = [cst EXCEPT ![c] = "lent"]
                   /\ holder' = [holder EXCEPT ![c] = b]
                   /\ dialing' = FALSE
                   /\ known' = TRUE
                   /\ UNCHANGED <<dead, freedSince>>
                \/ /\ dead[c]
                   /\ given' = [given EXCEPT ![b] = "vacated"]
                   /\ cst' = [cst EXCEPT ![c] = "closed"]
                   /\ dead' = [dead EXCEPT ![c] = FALSE]
                   /\ dialing' = TRUE
                   /\ Freeing
                   /\ UNCHANGED <<conn, holder>>
    /\ UNCHANGED <<halting, busy, dirty, others>>

\* A rejection read where a session's count ended since the connect began:
\* the borrower connects again.
Freed(b) ==
    /\ bst[b] = "connecting" /\ rej[b] /\ freedSince[b]
    /\ rej' = [rej EXCEPT ![b] = FALSE]
    /\ UNCHANGED <<bst, given, heir, halting, conn, cst, holder, dead, busy,
                   dirty, line, waits, others, freedSince, dialing, known>>

\* A rejection read while the pool has no live connection and no session's
\* count ended since the connect began: other clients hold the room. The
\* borrower keeps the pool's one connect, so later borrowers queue behind it,
\* and connects again.
Crowded(b) ==
    /\ bst[b] = "connecting" /\ rej[b] /\ Live = {} /\ ~freedSince[b]
    /\ rej' = [rej EXCEPT ![b] = FALSE]
    /\ UNCHANGED <<bst, given, heir, halting, conn, cst, holder, dead, busy,
                   dirty, line, waits, others, freedSince, dialing, known>>

\* Any other failed connect. The borrower passes the pool's one connect to
\* the next head.
Failed(b) ==
    /\ bst[b] = "connecting" /\ Opening(b)
    /\ bst' = [bst EXCEPT ![b] = "ended"]
    /\ heir' = [heir EXCEPT ![b] = FALSE]
    /\ conn' = [conn EXCEPT ![b] = 0]
    /\ cst' = [cst EXCEPT ![conn[b]] = "absent"]
    /\ IF heir[b] THEN Vacate ELSE UNCHANGED <<line, waits, given, dialing>>
    /\ UNCHANGED <<rej, halting, holder, dead, busy, dirty, others,
                   freedSince, known>>

Connecting(b) ==
    \/ \E c \in Conns : StartConnect(b, c)
    \/ Connected(b) \/ Refused(b) \/ Full(b) \/ Freed(b) \/ Crowded(b)
    \/ Failed(b)

\* A halt or throw out of the connect quotation, before REFUSED reads it, or
\* a halt in WAIT-ROOM's wait, its connect not yet begun.
HaltConnecting(b) ==
    /\ bst[b] = "connecting" /\ ~rej[b]
    /\ bst' = [bst EXCEPT ![b] = "out"]
    /\ heir' = [heir EXCEPT ![b] = FALSE]
    /\ conn' = [conn EXCEPT ![b] = 0]
    /\ cst' = IF Opening(b) THEN [cst EXCEPT ![conn[b]] = "absent"] ELSE cst
    /\ IF heir[b] THEN Vacate ELSE UNCHANGED <<line, waits, given, dialing>>
    /\ UNCHANGED <<rej, halting, holder, dead, busy, dirty, others,
                   freedSince, known>>

Handed(b) ==
    /\ bst[b] = "waiting" /\ ~halting[b] /\ given[b] = "handed"
    /\ bst' = [bst EXCEPT ![b] = "resetting"]
    /\ UNCHANGED <<given, heir, rej, halting, conn, cst, holder, dead, busy,
                   dirty, line, waits, others, freedSince,
                   dialing, known>>

Vacated(b) ==
    /\ bst[b] = "waiting" /\ ~halting[b] /\ given[b] = "vacated"
    /\ bst' = [bst EXCEPT ![b] = "connecting"]
    /\ heir' = [heir EXCEPT ![b] = TRUE]
    /\ given' = [given EXCEPT ![b] = "nothing"]
    /\ UNCHANGED <<rej, halting, conn, cst, holder, dead, busy, dirty, line,
                   waits, others, freedSince, dialing, known>>

Halt(b) ==
    /\ bst[b] = "waiting" /\ ~halting[b] /\ given[b] = "nothing"
    /\ halting' = [halting EXCEPT ![b] = TRUE]
    /\ UNCHANGED <<bst, given, heir, rej, conn, cst, holder, dead, busy,
                   dirty, line, waits, others, freedSince,
                   dialing, known>>

\* HAND-ON of connection c from borrower b to the head waiter, marked when d.
Hand(b, c, d) ==
    /\ dirty' = [dirty EXCEPT ![c] = d]
    /\ holder' = [holder EXCEPT ![c] = HeadWaiter]
    /\ conn' = [conn EXCEPT ![b] = 0, ![HeadWaiter] = c]
    /\ Dequeue
    /\ given' = [given EXCEPT ![HeadWaiter] = "handed"]
    /\ UNCHANGED <<cst, dead, freedSince, dialing, known>>

\* GIVE-BACK of a clean connection c: to the head waiter, else idle, given
\* back now.
GiveBack(b, c) ==
    /\ busy' = [busy EXCEPT ![c] = FALSE]
    /\ IF line # <<>>
       THEN Hand(b, c, FALSE)
       ELSE /\ cst' = [cst EXCEPT ![c] = "idle"]
            /\ holder' = [holder EXCEPT ![c] = NoOne]
            /\ conn' = [conn EXCEPT ![b] = 0]
            /\ UNCHANGED <<dirty, dead, line, waits, given, freedSince,
                           dialing, known>>

\* DROP-HELD: pg.f closed the connection, which frees its room, and the pool
\* loses it.
DropHeld(b, c) ==
    /\ cst' = [cst EXCEPT ![c] = "closed"]
    /\ holder' = [holder EXCEPT ![c] = NoOne]
    /\ conn' = [conn EXCEPT ![b] = 0]
    /\ busy' = [busy EXCEPT ![c] = FALSE]
    /\ dead' = [dead EXCEPT ![c] = FALSE]
    /\ dirty' = [dirty EXCEPT ![c] = FALSE]
    /\ Lose
    /\ Freeing

\* The connection is half-closed, its session the server's until it ends,
\* and closing, its drain task started.
Drop(b, c) ==
    /\ cst' = [cst EXCEPT ![c] = "closing"]
    /\ busy' = [busy EXCEPT ![c] = FALSE]
    /\ dirty' = [dirty EXCEPT ![c] = FALSE]
    /\ Shelve(b, c)
    /\ UNCHANGED <<dead, line, waits, given, freedSince, dialing, known>>

\* GIVE-DIRTY of connection c: to the head waiter marked, its busy left to
\* the reset, which RETURNED alone reads; with nobody waiting it is dropped.
GiveDirty(b, c) ==
    IF line # <<>>
    THEN /\ busy' = [busy EXCEPT ![c] = FALSE]
         /\ Hand(b, c, TRUE)
    ELSE Drop(b, c)

\* RETURNED's three inputs for connection c: clean, dirty (marked or not
\* IDLE?), or broken, pg.f having closed one the server ended.
Return(b, c) ==
    \/ ~busy[c] /\ ~dirty[c] /\ GiveBack(b, c)
    \/ (busy[c] \/ dirty[c]) /\ GiveDirty(b, c)
    \/ dead[c] /\ DropHeld(b, c)

\* QUIT-QUEUE: leave the queue, pass a vacancy on, or return a connection a
\* hand gave meanwhile.
QuitQueue(b) ==
    /\ bst[b] = "waiting" /\ halting[b]
    /\ bst' = [bst EXCEPT ![b] = "ended"]
    /\ halting' = [halting EXCEPT ![b] = FALSE]
    /\ CASE given[b] = "nothing" ->
              /\ Without(b)
              /\ UNCHANGED <<given, conn, cst, holder, dead, busy, dirty,
                              freedSince, dialing, known>>
         [] given[b] = "vacated" ->
              /\ Vacate
              /\ UNCHANGED <<conn, cst, holder, dead, busy, dirty,
                              freedSince, known>>
         [] given[b] = "handed" -> Return(b, conn[b])
    /\ UNCHANGED <<heir, rej, others>>

\* WAITED's `due` with PASS-ON: while no connect is in flight the head
\* waiter alone waits on the room's deadline; once the room is no longer
\* known full it is told to connect (VACATE). The model takes the head as
\* awake to that deadline, which WAKE-HEAD gives a new head; no step models it.
HeadDue(b) ==
    /\ bst[b] = "waiting" /\ ~halting[b] /\ given[b] = "nothing"
    /\ line # <<>> /\ HeadWaiter = b /\ ~known /\ ~dialing
    /\ Vacate
    /\ UNCHANGED <<bst, heir, rej, halting, conn, cst, holder, dead, busy,
                   dirty, others, freedSince, known>>

Woken(b) == Handed(b) \/ Vacated(b) \/ HeadDue(b) \/ QuitQueue(b)

\* RESET: an unmarked connection is lent as it is; a marked one the server
\* still holds is reset and set up again, and any marked one may fail its
\* reset or setup: DISCARD drops it, or loses it when pg.f closed it, and
\* the borrower asks again, behind any connect in flight.
ResetReady(b) ==
    /\ bst[b] = "resetting"
    /\ ~dirty[conn[b]] \/ ~dead[conn[b]]
    /\ bst' = [bst EXCEPT ![b] = "holding"]
    /\ dirty' = [dirty EXCEPT ![conn[b]] = FALSE]
    /\ UNCHANGED <<given, heir, rej, halting, conn, cst, holder, dead, busy,
                   line, waits, others, freedSince, dialing, known>>

ResetFailed(b) ==
    /\ bst[b] = "resetting" /\ dirty[conn[b]]
    /\ bst' = [bst EXCEPT ![b] = "asking"]
    /\ \/ Drop(b, conn[b])
       \/ dead[conn[b]] /\ DropHeld(b, conn[b])
    /\ UNCHANGED <<heir, rej, halting, others>>

Resetting(b) == ResetReady(b) \/ ResetFailed(b)

\* A halt in a reset: the connection goes back marked, unless pg.f closed it.
HaltResetting(b) ==
    /\ bst[b] = "resetting"
    /\ bst' = [bst EXCEPT ![b] = "out"]
    /\ \/ GiveDirty(b, conn[b])
       \/ dead[conn[b]] /\ DropHeld(b, conn[b])
    /\ UNCHANGED <<heir, rej, halting, others>>

SetUp(b) ==
    /\ bst[b] = "setting-up"
    /\ bst' = [bst EXCEPT ![b] = "holding"]
    /\ UNCHANGED <<given, heir, rej, halting, conn, cst, holder, dead, busy,
                   dirty, line, waits, others, freedSince,
                   dialing, known>>

\* A halt or throw in the setup: BORROW-FINISH gives the connection back
\* marked, as a dirty return, unless pg.f closed it.
SetupFailed(b) ==
    /\ bst[b] = "setting-up"
    /\ bst' = [bst EXCEPT ![b] = "out"]
    /\ \/ GiveDirty(b, conn[b])
       \/ dead[conn[b]] /\ DropHeld(b, conn[b])
    /\ UNCHANGED <<heir, rej, halting, others>>

\* The body's statements: one leaves the connection busy, a cancel ends it
\* idle or in a failed transaction.
Use(b) ==
    /\ bst[b] = "holding"
    /\ busy' = [busy EXCEPT ![conn[b]] = TRUE]
    /\ UNCHANGED <<bst, given, heir, rej, halting, conn, cst, holder, dead,
                   dirty, line, waits, others, freedSince,
                   dialing, known>>

Cancel(b) ==
    /\ bst[b] = "holding" /\ busy[conn[b]]
    /\ busy' \in {busy, [busy EXCEPT ![conn[b]] = FALSE]}
    /\ UNCHANGED <<bst, given, heir, rej, halting, conn, cst, holder, dead,
                   dirty, line, waits, others, freedSince,
                   dialing, known>>

\* RETURNED reads LIVE? and IDLE?; IDLE? need not find a dead connection,
\* and LIVE? finds one only once pg.f has closed it.
ReturnClean(b) ==
    /\ bst[b] = "holding" /\ ~busy[conn[b]] /\ ~dirty[conn[b]]
    /\ bst' = [bst EXCEPT ![b] = "ended"]
    /\ GiveBack(b, conn[b])
    /\ UNCHANGED <<heir, rej, halting, others>>

ReturnDirty(b) ==
    /\ bst[b] = "holding" /\ (busy[conn[b]] \/ dirty[conn[b]])
    /\ bst' = [bst EXCEPT ![b] = "ended"]
    /\ GiveDirty(b, conn[b])
    /\ UNCHANGED <<heir, rej, halting, others>>

ReturnBroken(b) ==
    /\ bst[b] = "holding" /\ dead[conn[b]]
    /\ bst' = [bst EXCEPT ![b] = "ended"]
    /\ DropHeld(b, conn[b])
    /\ UNCHANGED <<heir, rej, halting, others>>

Returning(b) == ReturnClean(b) \/ ReturnDirty(b) \/ ReturnBroken(b)

\* The server restarts: every connection it holds ends.
ServerRestart ==
    /\ \E c \in Sessions : ~dead[c]
    /\ dead' = [c \in Conns |-> dead[c] \/ c \in Sessions]
    /\ others' = 0
    /\ UNCHANGED <<bst, given, heir, rej, halting, conn, cst, holder, busy,
                   dirty, line, waits, freedSince, dialing, known>>

\* The server reads the half-closed socket's end of file, or, in a
\* statement, finds its client gone within client_connection_check_interval,
\* and ends the session. Its drain task reads what it sends, so no send
\* blocks the session, and its fairness is that of a session whose output
\* is read.
ServerEnds(c) ==
    /\ cst[c] = "closing" /\ ~dead[c]
    /\ dead' = [dead EXCEPT ![c] = TRUE]
    /\ UNCHANGED <<bst, given, heir, rej, halting, conn, cst, holder, busy,
                   dirty, line, waits, others, freedSince,
                   dialing, known>>

\* The drain task reads end of file once the server has ended the session,
\* closes the connection and lets its room go: the pool loses it.
DrainEnds(c) ==
    /\ cst[c] = "closing" /\ dead[c]
    /\ cst' = [cst EXCEPT ![c] = "closed"]
    /\ dead' = [dead EXCEPT ![c] = FALSE]
    /\ Lose
    /\ Freeing
    /\ UNCHANGED <<bst, heir, rej, halting, conn, holder, busy, dirty,
                   others>>

\* The idle bound, nonzero in the model, passes since c's give-back, and the
\* reaper half-closes it and starts its drain task, as a dirty return is
\* dropped. The reaper closes only a connection still idle from its
\* give-back, under the pool's lock; one lent or lost by then is not in the
\* idle list.
Expire(c) ==
    /\ cst[c] = "idle"
    /\ cst' = [cst EXCEPT ![c] = "closing"]
    /\ UNCHANGED <<bst, given, heir, rej, halting, conn, holder, dead, busy,
                   dirty, line, waits, others, freedSince, dialing, known>>

OthersTake ==
    /\ Used < Limit
    /\ others' = others + 1
    /\ UNCHANGED <<bst, given, heir, rej, halting, conn, cst, holder, dead,
                   busy, dirty, line, waits, freedSince,
                   dialing, known>>

OthersLeave ==
    /\ others > 0
    /\ others' = others - 1
    /\ UNCHANGED <<bst, given, heir, rej, halting, conn, cst, holder, dead,
                   busy, dirty, line, waits, freedSince,
                   dialing, known>>

\* Time needs no fairness: a waiter is served by a return or a loss whether
\* or not ROOM-MAX-MS passes; once it has, HeadDue serves the head.
Due ==
    /\ known
    /\ known' = FALSE
    /\ UNCHANGED <<bst, given, heir, rej, halting, conn, cst, holder, dead,
                   busy, dirty, line, waits, others, freedSince, dialing>>

Step ==
    \/ \E b \in Borrowers :
          \/ Ask(b) \/ Asking(b) \/ Connecting(b) \/ HaltConnecting(b)
          \/ SetUp(b) \/ SetupFailed(b)
          \/ Woken(b) \/ Halt(b) \/ Resetting(b) \/ HaltResetting(b)
          \/ Use(b) \/ Cancel(b) \/ Returning(b)
    \/ \E c \in Conns : ServerEnds(c) \/ DrainEnds(c) \/ Expire(c)
    \/ ServerRestart \/ OthersTake \/ OthersLeave \/ Due

\* A grant gives a borrower of the queue a connection: a hand, or the connect
\* of one told to connect. A party's turn is a grant to it or its word to
\* connect, and its waiters count afresh at it. A connect, and a hand to a
\* borrower ahead, count for the waiters queued when it was told and not
\* served since, none when it was never told; any other hand counts for
\* every waiter queued. A told borrower that ends `full` was granted nothing.
Hands == {w \in Borrowers : given[w] # "handed" /\ given'[w] = "handed"}
Made == {w \in Borrowers : bst[w] = "connecting" /\ bst'[w] = "setting-up"}
Told == {w \in Borrowers : given[w] # "vacated" /\ given'[w] = "vacated"}
Witnesses(w) == IF w \in Hands /\ ~ahead[w] THEN {x \in Borrowers : Queued(x)}
                ELSE vacWit[w]
Saw(b, y) == {w \in Hands \cup Made : b \in Witnesses(w) /\ PartyOf(w) = y}
Renewed(b) ==
    \/ Saw(b, PartyOf(b)) # {}
    \/ \E w \in Told : ~ahead[w] /\ PartyOf(w) = PartyOf(b)
Ahead(w) ==
    \/ bst[w] = "connecting" /\ bst'[w] = "waiting" /\ given'[w] = "nothing"
    \/ ahead[w] /\ bst'[w] \in {"waiting", "connecting"}
TellsNext(w) ==
    \/ bst'[w] = "connecting"
    \/ bst'[w] = "waiting" /\ given'[w] = "vacated"
    \/ Ahead(w)
\* A Crowded step: a rejection read with no session's count ended since the
\* connect began, the borrower still connecting (Full leaves it waiting).
CrowdedStep == \E b \in Borrowers :
    rej[b] /\ ~rej'[b] /\ bst'[b] = "connecting" /\ ~freedSince[b]
\* The one connecting borrower (OneConnect) connects, fails, halts or goes
\* `full`.
LeftConnecting == \E b \in Borrowers :
    bst[b] = "connecting" /\ bst'[b] # "connecting"

History ==
    /\ passed' = [b \in Borrowers |->
          IF ~InLine(b, waits') \/ Renewed(b) THEN Zero
          ELSE [y \in Parties |-> passed[b][y] + Cardinality(Saw(b, y))]]
    /\ vacWit' = [w \in Borrowers |->
          IF w \in Told /\ ~ahead[w] THEN {x \in Borrowers : InLine(x, waits')}
          ELSE IF TellsNext(w)
          THEN {x \in vacWit[w] : InLine(x, waits') /\ ~Renewed(x)}
          ELSE {}]
    /\ ahead' = [w \in Borrowers |-> Ahead(w)]
    /\ Crowding' = (CrowdedStep \/ (Crowding /\ ~LeftConnecting))

Next == Step /\ History

\* Fair returns, fair connect outcomes, a borrow's own steps run, the server
\* ends each closing connection's session and its drain task then ends.
Fair ==
    /\ \A b \in Borrowers :
        /\ WF_vars(Asking(b) /\ History)
        /\ WF_vars(Connecting(b) /\ History)
        /\ WF_vars(SetUp(b) /\ History)
        /\ WF_vars(Woken(b) /\ History)
        /\ WF_vars(Resetting(b) /\ History)
        /\ WF_vars(Returning(b) /\ History)
    /\ \A c \in Conns : WF_vars(ServerEnds(c) /\ History)
                          /\ WF_vars(DrainEnds(c) /\ History)

Spec == Init /\ [][Next]_vars /\ Fair

TypeOK ==
    /\ bst \in [Borrowers -> BStates]
    /\ given \in [Borrowers -> Gifts]
    /\ heir \in [Borrowers -> BOOLEAN]
    /\ rej \in [Borrowers -> BOOLEAN]
    /\ halting \in [Borrowers -> BOOLEAN]
    /\ conn \in [Borrowers -> Conns \cup {0}]
    /\ cst \in [Conns -> CStates]
    /\ holder \in [Conns -> Borrowers \cup {NoOne}]
    /\ dead \in [Conns -> BOOLEAN]
    /\ busy \in [Conns -> BOOLEAN]
    /\ dirty \in [Conns -> BOOLEAN]
    /\ line \in Seq(Parties)
    /\ waits \in [Parties -> Seq(Borrowers)]
    /\ passed \in [Borrowers -> [Parties -> Nat]]
    /\ vacWit \in [Borrowers -> SUBSET Borrowers]
    /\ ahead \in [Borrowers -> BOOLEAN]
    /\ Crowding \in BOOLEAN
    /\ others \in 0..Limit
    /\ freedSince \in [Borrowers -> BOOLEAN]
    /\ dialing \in BOOLEAN
    /\ known \in BOOLEAN

\* A lent connection has exactly one holder: a borrower setting it up,
\* resetting or holding it, or a waiter a hand gave it to that has not yet
\* woken. No borrower holds a closing one.
OneHolder ==
    /\ \A c \in Conns : cst[c] = "lent" => holder[c] # NoOne
    /\ \A c \in Conns : holder[c] # NoOne => cst[c] = "lent"
    /\ \A c \in Conns : cst[c] = "lent" =>
          /\ conn[holder[c]] = c
          /\ \/ bst[holder[c]] \in {"setting-up", "resetting", "holding"}
             \/ bst[holder[c]] = "waiting" /\ given[holder[c]] = "handed"
    /\ \A b \in Borrowers :
          bst[b] \in {"setting-up", "resetting", "holding"} =>
              conn[b] # 0 /\ cst[conn[b]] = "lent" /\ holder[conn[b]] = b

\* An ended borrower holds nothing, and every connection the pool made is
\* idle, lent to its holder, closing or being opened by a connecting
\* borrower.
NoLeak ==
    /\ \A b \in Borrowers :
          bst[b] \in {"out", "asking", "ended"} => conn[b] = 0
    /\ \A b \in Borrowers :
          bst[b] = "waiting" /\ given[b] # "handed" => conn[b] = 0
    /\ \A b \in Borrowers :
          bst[b] = "connecting" /\ conn[b] # 0 => cst[conn[b]] = "connecting"
    /\ \A c \in Conns : cst[c] = "connecting" =>
          \E b \in Borrowers : bst[b] = "connecting" /\ conn[b] = c
    /\ \A c \in Conns : cst[c] \in {"idle", "closing"} =>
          \A b \in Borrowers : conn[b] # c
    /\ \A b1, b2 \in Borrowers :
          b1 # b2 /\ conn[b1] # 0 => conn[b1] # conn[b2]

\* The queue holds each borrower waiting with nothing given, once, in its
\* party's line, and the line each party that has waiters, once.
QueueShape ==
    /\ \A y \in Parties : \A i, j \in 1..Len(waits[y]) :
          i # j => waits[y][i] # waits[y][j]
    /\ \A i, j \in 1..Len(line) : i # j => line[i] # line[j]
    /\ \A y \in Parties :
          (waits[y] # <<>>) <=> \E i \in 1..Len(line) : line[i] = y
    /\ \A b \in Borrowers :
          Queued(b) <=> (bst[b] = "waiting" /\ given[b] = "nothing")

\* Between two turns of its party, a waiter is passed by at most one grant
\* per other party.
InTurn ==
    \A b \in Borrowers : \A y \in Parties :
        y # PartyOf(b) => passed[b][y] <= 1

\* A connection is idle only while nobody waits.
IdleOrQueue == line # <<>> => Idle = {}

\* The borrowers that hold the pool's one connect: connecting, or told to.
Dialers == {b \in Borrowers :
               \/ bst[b] = "connecting"
               \/ bst[b] = "waiting" /\ given[b] = "vacated"}

\* At most one connect is in flight, held by a borrower whose end passes it
\* on, and dialing says whether one is.
OneConnect ==
    /\ Cardinality(Dialers) <= 1
    /\ dialing <=> Dialers # {}
    /\ \A b \in Dialers : bst[b] = "connecting" => heir[b]

\* While the room is known full no connect starts: no borrower connects or
\* is told to, so StartConnect is never enabled.
KnownWaits == known => Dialers = {}

\* A queue always waits on something: a lent connection, whose return serves
\* or vacates its head, a closing one, whose drain's end vacates it, or a
\* borrower told to connect.
NoStrandedWaiter ==
    line # <<>> =>
        \/ \E c \in Conns : cst[c] \in {"lent", "closing"}
        \/ \E b \in Borrowers :
              \/ bst[b] = "connecting" /\ heir[b]
              \/ bst[b] = "waiting" /\ given[b] = "vacated"

\* A holder's connection is reset; a marked one is lent, never idle, and a
\* resetter's or a marked connection is never busy, so RETURNED reads the mark.
HolderReset ==
    /\ \A b \in Borrowers : bst[b] = "holding" => ~dirty[conn[b]]
    /\ \A b \in Borrowers : bst[b] = "resetting" => ~busy[conn[b]]
    /\ \A c \in Conns : dirty[c] => cst[c] = "lent" /\ ~busy[c]

\* PgPool.cfg's state constraint: no other client takes the server's room,
\* and the server ends only the sessions the pool dropped.
QuietServer == others = 0 /\ \A c \in Conns : dead[c] => cst[c] = "closing"

\* A return or a lost connection serves only the head party's first waiter.
QueueOrder ==
    [][\A b \in Borrowers :
          (bst[b] = "waiting" /\ given[b] = "nothing"
           /\ given'[b] \in {"handed", "vacated"})
          => line # <<>> /\ HeadWaiter = b]_vars

\* The pool stops counting a session only once the server has ended it, so
\* no borrower connects in a room an old session still takes.
KeepsRoom ==
    [][\A c \in Conns :
          (cst[c] \in {"idle", "lent", "closing"} /\ ~dead[c])
          => cst'[c] \in {"idle", "lent", "closing"}]_vars

\* A borrow never fails on 53300: a refused borrower waits in the queue or
\* connects again.
RefusedWaits ==
    [][\A b \in Borrowers :
          (bst[b] = "connecting" /\ rej[b])
          => bst'[b] \in {"connecting", "waiting"}]_vars

\* A connect that ends connected while borrowers wait tells the head to
\* connect, so the pool grows while they wait.
ConnectPassed ==
    [][\A b \in Borrowers :
          (bst[b] = "connecting" /\ bst'[b] = "setting-up"
           /\ line # <<>>)
          => given'[HeadWaiter] = "vacated"]_vars

\* A connect rejected 53300 after a session's count ended connects again: the
\* room that session left is never left unused while borrowers wait.
FreedRetried ==
    [][\A b \in Borrowers :
          (bst[b] = "connecting" /\ rej[b] /\ freedSince[b])
          => bst'[b] = "connecting"]_vars

\* A borrower whose connect ends `full` asked before every waiter, so it waits
\* at the head of its party's line, and its party at the line's head.
RefusedFirst ==
    [][\A b \in Borrowers :
          (bst[b] = "connecting" /\ bst'[b] = "waiting"
           /\ given'[b] = "nothing")
          => line' # <<>> /\ HeadWaiter' = b]_vars

\* Every waiter leaves waiting once crowding ends: it holds a connection, or
\* ends by a halt, a close or a fault. The pool cannot see other clients'
\* sessions, so it promises service only once crowding ends; that crowding
\* ends is deployment's guarantee (on prod1 every service's role has a
\* CONNECTION LIMIT within the server's max_connections), and otherwise the
\* caller's deadline ends the wait (CONNECT-START src/lib/pg.f:29-30).
Served == (<>[]~Crowding) =>
    \A b \in Borrowers : bst[b] = "waiting" ~> bst[b] # "waiting"

\* Every dropped connection is closed at last: its drain task reads it to
\* end of file.
DrainsEnd == \A c \in Conns : cst[c] = "closing" ~> cst[c] # "closing"
=============================================================================
