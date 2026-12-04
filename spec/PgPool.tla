------------------------------- MODULE PgPool -------------------------------
\* PG's pool (src/lib/pg-pool.f): borrowers, each running BORROW-MACHINE
\* once per WITH-CONNECTION, the connections the pool made, its queue and the
\* server's room. Each action named after a line of the table is that line's
\* sense and action, done under the pool's facility as the code does: TakeIdle
\* ASKED's `idle` (TAKE-IDLE, which skips ENDED? for a marked connection),
\* DropEnded a TAKE-IDLE whose ENDED? found the
\* connection ended, AskNone `none`, AskBehind `behind` with JOIN-TAIL,
\* AskClosed `closed` with REFUSE; Connected `connected` with SET-UP, Full
\* `full` with JOIN-FULL and its SERVE-IDLE, Failed `failed` with FAIL and
\* HEIR-ENDS; Handed, Vacated (INHERIT), WaitClosed and QuitQueue the waiting
\* lines; ResetReady and ResetFailed RESET's `ready` and `failed` (DISCARD,
\* INHERIT), which reset a marked connection or find it cannot be; ReturnClean
\* PUT-BACK, ReturnDirty GIVE-DIRTY, which gives it back marked, ReturnBroken
\* DROP-HELD, for a connection pg.f closed. HaltResetting is a halt in a reset,
\* which BORROW-FINISH ends by returning the connection marked. StartConnect
\* and Refused are the connect quotation CONNECTED? runs: the server takes the
\* connection while it has room, else rejects it 53300, which REFUSED reads
\* under the facility. Halt is WAITED's `halted` input, chosen while the
\* borrower was given nothing; QuitQueue then reads what it was given under
\* the facility. HaltConnecting is a halt or throw out of the connect
\* quotation, which ends the borrow outside the table (BORROW-END's
\* HEIR-ENDS). A halt or throw in a holder's body reaches ReturnClean or
\* ReturnDirty through WITH-CONNECTION's finally, so it is no action of its
\* own. A setup that throws is a Connected followed at once by ReturnBroken.
\*
\* The server ends connections the pool does not know have ended: a dead
\* connection takes no room, and the pool finds it ended only when ENDED? or
\* RETURNED reads it; neither need find it at once. Other clients take and
\* leave room. The pool's live count (POOL-ROW-LIVE) is Live's size here.
EXTENDS Naturals, Sequences, FiniteSets

CONSTANTS Borrowers, NConns, Limit, NoOne

Conns == 1..NConns

\* bst: each borrower's machine state, or "out" outside a borrow. given: what
\* a return, a vacancy or a close gave a waiter. heir: told to connect by a
\* vacancy. rej: its connect was rejected 53300 and REFUSED has not yet read
\* it. halting: WAITED answered `halted` and QuitQueue has not run. conn: the
\* connection it holds or is opening, 0 for none. cst: each connection's
\* state, holder its borrower while lent, dead whether the server ended it,
\* busy whether it is not IDLE? (a statement in flight, an open or failed
\* transaction), dirty whether it is marked for a reset. queue: the pool's
\* waiters, head first. open: the pool is open. others: room other clients
\* hold.
VARIABLES bst, given, heir, rej, halting, conn, cst, holder, dead, busy,
          dirty, queue, open, others
vars == <<bst, given, heir, rej, halting, conn, cst, holder, dead, busy,
          dirty, queue, open, others>>

BStates == {"out", "asking", "connecting", "waiting", "resetting", "holding",
            "ended"}
Gifts == {"nothing", "handed", "vacated", "closed"}
CStates == {"absent", "connecting", "idle", "lent", "closed"}

Idle == {c \in Conns : cst[c] = "idle"}
Live == {c \in Conns : cst[c] \in {"idle", "lent"}}
Used == Cardinality({c \in Live : ~dead[c]}) + others
Queued(b) == \E i \in 1..Len(queue) : queue[i] = b
Without(b) == SelectSeq(queue, LAMBDA x : x # b)

\* LOSE: the pool lost a live connection; the head waiter, if any, connects
\* itself. HEIR-ENDS and QUIT-QUEUE pass a vacancy on the same way.
VacateQueue == IF queue = <<>> THEN queue ELSE Tail(queue)
VacateGiven == IF queue = <<>> THEN given
               ELSE [given EXCEPT ![Head(queue)] = "vacated"]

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
    /\ queue = <<>>
    /\ open = TRUE
    /\ others = 0

\* A WITH-CONNECTION starts a borrow.
Ask(b) ==
    /\ bst[b] \in {"out", "ended"}
    /\ bst' = [bst EXCEPT ![b] = "asking"]
    /\ given' = [given EXCEPT ![b] = "nothing"]
    /\ heir' = [heir EXCEPT ![b] = FALSE]
    /\ UNCHANGED <<rej, halting, conn, cst, holder, dead, busy, dirty, queue,
                   open, others>>

\* ENDED? need not find a dead connection, so a dead one may be lent; a
\* marked one is lent unread, for its reset.
TakeIdle(b, c) ==
    /\ bst[b] = "asking" /\ open /\ cst[c] = "idle"
    /\ bst' = [bst EXCEPT ![b] = "resetting"]
    /\ conn' = [conn EXCEPT ![b] = c]
    /\ cst' = [cst EXCEPT ![c] = "lent"]
    /\ holder' = [holder EXCEPT ![c] = b]
    /\ UNCHANGED <<given, heir, rej, halting, dead, busy, dirty, queue, open,
                   others>>

DropEnded(b, c) ==
    /\ bst[b] = "asking" /\ open /\ cst[c] = "idle" /\ dead[c] /\ ~dirty[c]
    /\ cst' = [cst EXCEPT ![c] = "closed"]
    /\ dead' = [dead EXCEPT ![c] = FALSE]
    /\ queue' = VacateQueue
    /\ given' = VacateGiven
    /\ UNCHANGED <<bst, heir, rej, halting, conn, holder, busy, dirty, open,
                   others>>

AskNone(b) ==
    /\ bst[b] = "asking" /\ open /\ Idle = {} /\ queue = <<>>
    /\ bst' = [bst EXCEPT ![b] = "connecting"]
    /\ UNCHANGED <<given, heir, rej, halting, conn, cst, holder, dead, busy,
                   dirty, queue, open, others>>

AskBehind(b) ==
    /\ bst[b] = "asking" /\ open /\ Idle = {} /\ queue # <<>>
    /\ bst' = [bst EXCEPT ![b] = "waiting"]
    /\ given' = [given EXCEPT ![b] = "nothing"]
    /\ queue' = Append(queue, b)
    /\ UNCHANGED <<heir, rej, halting, conn, cst, holder, dead, busy, dirty,
                   open, others>>

AskClosed(b) ==
    /\ bst[b] = "asking" /\ ~open
    /\ bst' = [bst EXCEPT ![b] = "ended"]
    /\ UNCHANGED <<given, heir, rej, halting, conn, cst, holder, dead, busy,
                   dirty, queue, open, others>>

Asking(b) ==
    \/ \E c \in Conns : TakeIdle(b, c) \/ DropEnded(b, c)
    \/ AskNone(b) \/ AskBehind(b) \/ AskClosed(b)

StartConnect(b, c) ==
    /\ bst[b] = "connecting" /\ conn[b] = 0 /\ ~rej[b]
    /\ cst[c] \in {"absent", "closed"}
    /\ cst' = [cst EXCEPT ![c] = "connecting"]
    /\ conn' = [conn EXCEPT ![b] = c]
    /\ dead' = [dead EXCEPT ![c] = FALSE]
    /\ busy' = [busy EXCEPT ![c] = FALSE]
    /\ dirty' = [dirty EXCEPT ![c] = FALSE]
    /\ UNCHANGED <<bst, given, heir, rej, halting, holder, queue, open, others>>

Opening(b) == conn[b] # 0 /\ cst[conn[b]] = "connecting"

Connected(b) ==
    /\ bst[b] = "connecting" /\ Opening(b) /\ Used < Limit
    /\ bst' = [bst EXCEPT ![b] = "holding"]
    /\ heir' = [heir EXCEPT ![b] = FALSE]
    /\ cst' = [cst EXCEPT ![conn[b]] = "lent"]
    /\ holder' = [holder EXCEPT ![conn[b]] = b]
    /\ UNCHANGED <<given, rej, halting, conn, dead, busy, dirty, queue, open,
                   others>>

Refused(b) ==
    /\ bst[b] = "connecting" /\ Opening(b) /\ Used >= Limit
    /\ cst' = [cst EXCEPT ![conn[b]] = "absent"]
    /\ conn' = [conn EXCEPT ![b] = 0]
    /\ rej' = [rej EXCEPT ![b] = TRUE]
    /\ UNCHANGED <<bst, given, heir, halting, holder, dead, busy, dirty, queue,
                   open, others>>

\* JOIN-FULL joins the queue, at its head when told to connect, then
\* SERVE-IDLE gives idle connections to head waiters. A connection is idle
\* only while nobody waits, so b is then the one waiter: it takes an idle
\* connection, or the one it tries ended, which vacates it.
Full(b) ==
    /\ bst[b] = "connecting" /\ rej[b] /\ open /\ Live # {}
    /\ bst' = [bst EXCEPT ![b] = "waiting"]
    /\ heir' = [heir EXCEPT ![b] = FALSE]
    /\ rej' = [rej EXCEPT ![b] = FALSE]
    /\ \/ /\ Idle = {}
          /\ queue' = IF heir[b] THEN <<b>> \o queue ELSE Append(queue, b)
          /\ given' = [given EXCEPT ![b] = "nothing"]
          /\ UNCHANGED <<conn, cst, holder, dead>>
       \/ \E c \in Idle :
             /\ queue' = queue
             /\ \/ /\ given' = [given EXCEPT ![b] = "handed"]
                   /\ conn' = [conn EXCEPT ![b] = c]
                   /\ cst' = [cst EXCEPT ![c] = "lent"]
                   /\ holder' = [holder EXCEPT ![c] = b]
                   /\ UNCHANGED dead
                \/ /\ dead[c] /\ ~dirty[c]
                   /\ given' = [given EXCEPT ![b] = "vacated"]
                   /\ cst' = [cst EXCEPT ![c] = "closed"]
                   /\ dead' = [dead EXCEPT ![c] = FALSE]
                   /\ UNCHANGED <<conn, holder>>
    /\ UNCHANGED <<halting, busy, dirty, open, others>>

\* A rejection read while the pool has no live connection, or is closed, and
\* any other failed connect. A borrower told to connect tells the next head.
Failed(b) ==
    /\ bst[b] = "connecting"
    /\ \/ rej[b] /\ ~(open /\ Live # {})
       \/ Opening(b)
    /\ bst' = [bst EXCEPT ![b] = "ended"]
    /\ heir' = [heir EXCEPT ![b] = FALSE]
    /\ rej' = [rej EXCEPT ![b] = FALSE]
    /\ conn' = [conn EXCEPT ![b] = 0]
    /\ cst' = IF Opening(b) THEN [cst EXCEPT ![conn[b]] = "absent"] ELSE cst
    /\ queue' = IF heir[b] THEN VacateQueue ELSE queue
    /\ given' = IF heir[b] THEN VacateGiven ELSE given
    /\ UNCHANGED <<halting, holder, dead, busy, dirty, open, others>>

Connecting(b) ==
    \/ \E c \in Conns : StartConnect(b, c)
    \/ Connected(b) \/ Refused(b) \/ Full(b) \/ Failed(b)

\* A halt or throw out of the connect quotation, before REFUSED reads it.
HaltConnecting(b) ==
    /\ bst[b] = "connecting" /\ ~rej[b]
    /\ bst' = [bst EXCEPT ![b] = "out"]
    /\ heir' = [heir EXCEPT ![b] = FALSE]
    /\ conn' = [conn EXCEPT ![b] = 0]
    /\ cst' = IF Opening(b) THEN [cst EXCEPT ![conn[b]] = "absent"] ELSE cst
    /\ queue' = IF heir[b] THEN VacateQueue ELSE queue
    /\ given' = IF heir[b] THEN VacateGiven ELSE given
    /\ UNCHANGED <<rej, halting, holder, dead, busy, dirty, open, others>>

Handed(b) ==
    /\ bst[b] = "waiting" /\ ~halting[b] /\ given[b] = "handed"
    /\ bst' = [bst EXCEPT ![b] = "resetting"]
    /\ UNCHANGED <<given, heir, rej, halting, conn, cst, holder, dead, busy,
                   dirty, queue, open, others>>

Vacated(b) ==
    /\ bst[b] = "waiting" /\ ~halting[b] /\ given[b] = "vacated"
    /\ bst' = [bst EXCEPT ![b] = "connecting"]
    /\ heir' = [heir EXCEPT ![b] = TRUE]
    /\ given' = [given EXCEPT ![b] = "nothing"]
    /\ UNCHANGED <<rej, halting, conn, cst, holder, dead, busy, dirty, queue,
                   open, others>>

WaitClosed(b) ==
    /\ bst[b] = "waiting" /\ ~halting[b] /\ given[b] = "closed"
    /\ bst' = [bst EXCEPT ![b] = "ended"]
    /\ UNCHANGED <<given, heir, rej, halting, conn, cst, holder, dead, busy,
                   dirty, queue, open, others>>

Halt(b) ==
    /\ bst[b] = "waiting" /\ ~halting[b] /\ given[b] = "nothing"
    /\ halting' = [halting EXCEPT ![b] = TRUE]
    /\ UNCHANGED <<bst, given, heir, rej, conn, cst, holder, dead, busy,
                   dirty, queue, open, others>>

\* GIVE-BACK of connection c from borrower b, under the facility, marked when
\* d: closed in a closed pool, else to the head waiter, else idle. A clean
\* one is IDLE?; a marked one keeps what it holds for its reset.
GiveBack(b, c, d) ==
    /\ busy' = IF d THEN busy ELSE [busy EXCEPT ![c] = FALSE]
    /\ dead' = dead
    /\ IF ~open
       THEN /\ cst' = [cst EXCEPT ![c] = "closed"]
            /\ dirty' = [dirty EXCEPT ![c] = FALSE]
            /\ holder' = [holder EXCEPT ![c] = NoOne]
            /\ conn' = [conn EXCEPT ![b] = 0]
            /\ queue' = VacateQueue
            /\ given' = VacateGiven
       ELSE IF queue # <<>>
       THEN /\ cst' = cst
            /\ dirty' = [dirty EXCEPT ![c] = d]
            /\ holder' = [holder EXCEPT ![c] = Head(queue)]
            /\ conn' = [conn EXCEPT ![b] = 0, ![Head(queue)] = c]
            /\ queue' = Tail(queue)
            /\ given' = [given EXCEPT ![Head(queue)] = "handed"]
       ELSE /\ cst' = [cst EXCEPT ![c] = "idle"]
            /\ dirty' = [dirty EXCEPT ![c] = d]
            /\ holder' = [holder EXCEPT ![c] = NoOne]
            /\ conn' = [conn EXCEPT ![b] = 0]
            /\ UNCHANGED <<queue, given>>

\* DROP-HELD: pg.f closed it, which frees its room, and the head waiter
\* connects itself.
DropHeld(b, c) ==
    /\ cst' = [cst EXCEPT ![c] = "closed"]
    /\ holder' = [holder EXCEPT ![c] = NoOne]
    /\ conn' = [conn EXCEPT ![b] = 0]
    /\ busy' = [busy EXCEPT ![c] = FALSE]
    /\ dead' = [dead EXCEPT ![c] = FALSE]
    /\ dirty' = [dirty EXCEPT ![c] = FALSE]
    /\ queue' = VacateQueue
    /\ given' = VacateGiven

\* RETURNED's three inputs for connection c: clean, dirty (marked or not
\* IDLE?), or broken, pg.f having closed one the server ended.
Return(b, c) ==
    \/ ~busy[c] /\ ~dirty[c] /\ GiveBack(b, c, FALSE)
    \/ (busy[c] \/ dirty[c]) /\ GiveBack(b, c, TRUE)
    \/ dead[c] /\ DropHeld(b, c)

\* QUIT-QUEUE: leave the queue, pass a vacancy on, or return a connection a
\* hand gave meanwhile; a close gave nothing to undo.
QuitQueue(b) ==
    /\ bst[b] = "waiting" /\ halting[b]
    /\ bst' = [bst EXCEPT ![b] = "ended"]
    /\ halting' = [halting EXCEPT ![b] = FALSE]
    /\ CASE given[b] = "nothing" ->
              /\ queue' = Without(b)
              /\ UNCHANGED <<given, conn, cst, holder, dead, busy, dirty>>
         [] given[b] = "vacated" ->
              /\ queue' = VacateQueue
              /\ given' = VacateGiven
              /\ UNCHANGED <<conn, cst, holder, dead, busy, dirty>>
         [] given[b] = "handed" -> Return(b, conn[b])
         [] given[b] = "closed" ->
              UNCHANGED <<given, conn, cst, holder, dead, busy, dirty, queue>>
    /\ UNCHANGED <<heir, rej, open, others>>

Woken(b) == Handed(b) \/ Vacated(b) \/ WaitClosed(b) \/ QuitQueue(b)

\* RESET: an unmarked connection is lent as it is; a marked one the server
\* still holds is reset and set up again, and any marked one may fail its
\* reset or setup, which closes it, its room this borrower's to connect with.
ResetReady(b) ==
    /\ bst[b] = "resetting"
    /\ ~dirty[conn[b]] \/ ~dead[conn[b]]
    /\ bst' = [bst EXCEPT ![b] = "holding"]
    /\ busy' = IF dirty[conn[b]] THEN [busy EXCEPT ![conn[b]] = FALSE]
               ELSE busy
    /\ dirty' = [dirty EXCEPT ![conn[b]] = FALSE]
    /\ UNCHANGED <<given, heir, rej, halting, conn, cst, holder, dead, queue,
                   open, others>>

ResetFailed(b) ==
    /\ bst[b] = "resetting" /\ dirty[conn[b]]
    /\ bst' = [bst EXCEPT ![b] = "connecting"]
    /\ heir' = [heir EXCEPT ![b] = TRUE]
    /\ cst' = [cst EXCEPT ![conn[b]] = "closed"]
    /\ holder' = [holder EXCEPT ![conn[b]] = NoOne]
    /\ conn' = [conn EXCEPT ![b] = 0]
    /\ busy' = [busy EXCEPT ![conn[b]] = FALSE]
    /\ dead' = [dead EXCEPT ![conn[b]] = FALSE]
    /\ dirty' = [dirty EXCEPT ![conn[b]] = FALSE]
    /\ UNCHANGED <<given, rej, halting, queue, open, others>>

Resetting(b) == ResetReady(b) \/ ResetFailed(b)

\* A halt in a reset: the connection goes back marked, unless pg.f closed it.
HaltResetting(b) ==
    /\ bst[b] = "resetting"
    /\ bst' = [bst EXCEPT ![b] = "out"]
    /\ \/ GiveBack(b, conn[b], TRUE)
       \/ dead[conn[b]] /\ DropHeld(b, conn[b])
    /\ UNCHANGED <<heir, rej, halting, open, others>>

\* The body's statements: one leaves the connection busy, a cancel ends it
\* idle or in a failed transaction.
Use(b) ==
    /\ bst[b] = "holding"
    /\ busy' = [busy EXCEPT ![conn[b]] = TRUE]
    /\ UNCHANGED <<bst, given, heir, rej, halting, conn, cst, holder, dead,
                   dirty, queue, open, others>>

Cancel(b) ==
    /\ bst[b] = "holding" /\ busy[conn[b]]
    /\ busy' \in {busy, [busy EXCEPT ![conn[b]] = FALSE]}
    /\ UNCHANGED <<bst, given, heir, rej, halting, conn, cst, holder, dead,
                   dirty, queue, open, others>>

\* RETURNED reads LIVE? and IDLE?; IDLE? need not find a dead connection,
\* and LIVE? finds one only once pg.f has closed it.
ReturnClean(b) ==
    /\ bst[b] = "holding" /\ ~busy[conn[b]] /\ ~dirty[conn[b]]
    /\ bst' = [bst EXCEPT ![b] = "ended"]
    /\ GiveBack(b, conn[b], FALSE)
    /\ UNCHANGED <<heir, rej, halting, open, others>>

ReturnDirty(b) ==
    /\ bst[b] = "holding" /\ (busy[conn[b]] \/ dirty[conn[b]])
    /\ bst' = [bst EXCEPT ![b] = "ended"]
    /\ GiveBack(b, conn[b], TRUE)
    /\ UNCHANGED <<heir, rej, halting, open, others>>

ReturnBroken(b) ==
    /\ bst[b] = "holding" /\ dead[conn[b]]
    /\ bst' = [bst EXCEPT ![b] = "ended"]
    /\ DropHeld(b, conn[b])
    /\ UNCHANGED <<heir, rej, halting, open, others>>

Returning(b) == ReturnClean(b) \/ ReturnDirty(b) \/ ReturnBroken(b)

\* The server restarts: every connection it holds ends.
ServerRestart ==
    /\ \E c \in Live : ~dead[c]
    /\ dead' = [c \in Conns |-> dead[c] \/ c \in Live]
    /\ others' = 0
    /\ UNCHANGED <<bst, given, heir, rej, halting, conn, cst, holder, busy,
                   dirty, queue, open>>

OthersTake ==
    /\ Used < Limit
    /\ others' = others + 1
    /\ UNCHANGED <<bst, given, heir, rej, halting, conn, cst, holder, dead,
                   busy, dirty, queue, open>>

OthersLeave ==
    /\ others > 0
    /\ others' = others - 1
    /\ UNCHANGED <<bst, given, heir, rej, halting, conn, cst, holder, dead,
                   busy, dirty, queue, open>>

\* POOL-CLOSE: every waiter is given `closed`, every idle connection closed.
Close ==
    /\ open
    /\ open' = FALSE
    /\ given' = [b \in Borrowers |-> IF Queued(b) THEN "closed" ELSE given[b]]
    /\ queue' = <<>>
    /\ cst' = [c \in Conns |-> IF cst[c] = "idle" THEN "closed" ELSE cst[c]]
    /\ dead' = [c \in Conns |-> IF cst[c] = "idle" THEN FALSE ELSE dead[c]]
    /\ dirty' = [c \in Conns |-> IF cst[c] = "idle" THEN FALSE ELSE dirty[c]]
    /\ UNCHANGED <<bst, heir, rej, halting, conn, holder, busy, others>>

Next ==
    \/ \E b \in Borrowers :
          \/ Ask(b) \/ Asking(b) \/ Connecting(b) \/ HaltConnecting(b)
          \/ Woken(b) \/ Halt(b) \/ Resetting(b) \/ HaltResetting(b)
          \/ Use(b) \/ Cancel(b) \/ Returning(b)
    \/ ServerRestart \/ OthersTake \/ OthersLeave \/ Close

\* Fair returns, fair connect outcomes, and a borrow's own steps run.
Fair ==
    \A b \in Borrowers :
        /\ WF_vars(Asking(b))
        /\ WF_vars(Connecting(b))
        /\ WF_vars(Woken(b))
        /\ WF_vars(Resetting(b))
        /\ WF_vars(Returning(b))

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
    /\ queue \in Seq(Borrowers)
    /\ open \in BOOLEAN
    /\ others \in 0..Limit

\* A lent connection has exactly one holder: a borrower resetting or holding
\* it, or a waiter a hand gave it to that has not yet woken.
OneHolder ==
    /\ \A c \in Conns : (cst[c] = "lent") <=> (holder[c] # NoOne)
    /\ \A c \in Conns : cst[c] = "lent" =>
          /\ conn[holder[c]] = c
          /\ \/ bst[holder[c]] \in {"resetting", "holding"}
             \/ bst[holder[c]] = "waiting" /\ given[holder[c]] = "handed"
    /\ \A b \in Borrowers : bst[b] \in {"resetting", "holding"} =>
          conn[b] # 0 /\ cst[conn[b]] = "lent" /\ holder[conn[b]] = b

\* An ended borrower holds nothing, and every live connection is idle, lent
\* to its holder or being opened by a connecting borrower.
NoLeak ==
    /\ \A b \in Borrowers :
          bst[b] \in {"out", "asking", "ended"} => conn[b] = 0
    /\ \A b \in Borrowers :
          bst[b] = "waiting" /\ given[b] # "handed" => conn[b] = 0
    /\ \A b \in Borrowers :
          bst[b] = "connecting" /\ conn[b] # 0 => cst[conn[b]] = "connecting"
    /\ \A c \in Conns : cst[c] = "connecting" =>
          \E b \in Borrowers : bst[b] = "connecting" /\ conn[b] = c
    /\ \A c \in Conns : cst[c] = "idle" => \A b \in Borrowers : conn[b] # c
    /\ \A b1, b2 \in Borrowers :
          b1 # b2 /\ conn[b1] # 0 => conn[b1] # conn[b2]

\* The queue holds each borrower waiting with nothing given, once.
QueueShape ==
    /\ \A i, j \in 1..Len(queue) : i # j => queue[i] # queue[j]
    /\ \A b \in Borrowers :
          Queued(b) <=> (bst[b] = "waiting" /\ given[b] = "nothing")

\* A connection is idle only while nobody waits.
IdleOrQueue == queue # <<>> => Idle = {}

\* A queue always waits on something: a lent connection, whose return serves
\* or vacates its head, or a borrower told to connect.
NoStrandedWaiter ==
    queue # <<>> =>
        \/ \E c \in Conns : cst[c] = "lent"
        \/ \E b \in Borrowers :
              \/ bst[b] = "connecting" /\ heir[b]
              \/ bst[b] = "waiting" /\ given[b] = "vacated"

\* A holder's connection is reset; only a connection absent from the server
\* or never lent is marked outside the pool's lists and its resetters.
HolderReset ==
    /\ \A b \in Borrowers : bst[b] = "holding" => ~dirty[conn[b]]
    /\ \A c \in Conns : dirty[c] => cst[c] \in {"idle", "lent"}

\* Once closed, no connection is idle and nobody waits in the queue.
ClosedGivesNothing == ~open => Idle = {} /\ queue = <<>>

\* The model's bound on connection ids never stops a connect.
IdsSuffice ==
    \A b \in Borrowers :
        bst[b] = "connecting" /\ conn[b] = 0 /\ ~rej[b] =>
            \E c \in Conns : cst[c] \in {"absent", "closed"}

\* A return or a lost connection serves only the queue's head.
QueueOrder ==
    [][\A b \in Borrowers :
          (bst[b] = "waiting" /\ given[b] = "nothing"
           /\ given'[b] \in {"handed", "vacated"})
          => queue # <<>> /\ Head(queue) = b]_vars

\* Once closed, only a borrower already connecting, resetting or handed a
\* connection comes to reset or hold one.
ClosedLendsNothing ==
    [][\A b \in Borrowers :
          (~open /\ bst[b] # bst'[b]
           /\ bst'[b] \in {"resetting", "holding"})
          => \/ bst[b] \in {"connecting", "resetting"}
             \/ given[b] = "handed"]_vars

\* The pool closes a connection the server still holds only in a failed reset,
\* which connects in its place, or once closed: a dirty return keeps its room
\* counted, so no waiter connects while its old session still takes it.
KeepsRoom ==
    [][\A c \in Conns :
          (cst[c] = "lent" /\ ~dead[c] /\ cst'[c] = "closed")
          => \/ ~open
             \/ \E b \in Borrowers :
                   bst[b] = "resetting" /\ bst'[b] = "connecting"]_vars

\* Every waiter leaves waiting: it holds a connection, or ends by a halt, a
\* close or a fault.
Served == \A b \in Borrowers : bst[b] = "waiting" ~> bst[b] # "waiting"
=============================================================================
