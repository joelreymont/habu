---------------------------- MODULE CopyExchange ----------------------------
\* One COPY on a PG connection (src/lib/pg-rows.f) as COPY-EXCHANGE runs it,
\* with TURNS running the body between the machine's runs, the server and
\* the connection's exchange (spec/Pg.tla). Each action named after a line
\* of the table is the step of that line's state answering that line's
\* input, and on reaching a FINAL state that state's action. OPEN-COPY has
\* sent the statement, so a run starts at starting with the exchange
\* pending. A FINAL turn hands the body its turn: Turn is TURNS running it,
\* keeping whether it threw in COPY-CODE, and running the machine again from
\* copying.
\*
\* A step's wait ends, as Pg.tla's do: the model leaves out a wait the
\* server or the OS never ends. A throw out of a step is its input `lost`;
\* it leaves the exchange where the step's words had moved it, closed by a
\* transport failure or a failed wait, or where it was, or idle once the
\* step's WAIT-QUERY answered. The body may close the connection in its
\* turn; every later step then finds it closed, as CONN-SLOT rejects the
\* handle, and only throws. POLL-QUERY ends a copy in it finds still open
\* (END-COPY-IN); the model leaves that out, so CopyInEnded shows that
\* COPY-EXCHANGE ends every copy in itself. The bound, Pieces, is the rows
\* a copy out reads and the pieces a copy in's body hands over.
EXTENDS Naturals

CONSTANT Pieces

Resting == {"starting", "copying", "refusing", "finishing", "settling"}
Final == {"turn", "done", "rejected", "rethrown", "abandoned", "closed"}
Exchanges == {"closed", "idle", "pending", "copying"}
\* The states whose step runs WAIT-QUERY.
Waiting == {"refusing", "finishing", "settling"}

\* at: the machine's state. exch: the connection's exchange. want: the copy
\* asked for, COPY-WANT. code: the body's last turn threw, COPY-CODE. more:
\* a copy in has a piece to send, COPY-MORE. ended: PQputCopyEnd ended the
\* copy in. left: rows the server has left to send, or pieces the body has
\* left to hand over.
VARIABLES at, exch, want, code, more, ended, left
vars == <<at, exch, want, code, more, ended, left>>

Init ==
    /\ at = "starting"
    /\ exch = "pending"
    /\ want \in {"in", "out"}
    /\ code = FALSE
    /\ more = TRUE
    /\ ended = FALSE
    /\ left = Pieces

Go(s, t) == at = s /\ at' = t

\* Where a throw out of s's step may leave the exchange.
Leaves(s) ==
    IF exch = "closed" THEN {"closed"}
    ELSE {exch, "closed"} \cup (IF s \in Waiting THEN {"idle"} ELSE {})

\* A FINAL closed or abandoned runs ABANDON-LIVE, which closes a connection
\* still live.
Abandon(x) == "closed"

\* A lost step reaching t.
Lost(s, t) ==
    /\ Go(s, t)
    /\ \E x \in Leaves(s) : exch' = Abandon(x)
    /\ UNCHANGED <<want, code, more, ended, left>>

\* ---- starting: FIRST-STATUS reads the first result

Wanted ==
    /\ Go("starting", "copying")
    /\ exch = "pending"
    /\ exch' = "copying"
    /\ UNCHANGED <<want, code, more, ended, left>>

StartFailed ==
    /\ Go("starting", "finishing")
    /\ exch = "pending"
    /\ UNCHANGED <<exch, want, code, more, ended, left>>

Other ==
    /\ Go("starting", "refusing")
    /\ exch = "pending"
    /\ UNCHANGED <<exch, want, code, more, ended, left>>

StartLost == Lost("starting", "closed")

\* ---- copying: READ-ROW reads a row, SEND-PIECE sends a piece or the end

Ready ==
    /\ Go("copying", "turn")
    /\ ~code
    /\ exch = "copying"
    /\ IF want = "out"
       THEN left > 0 /\ left' = left - 1
       ELSE more /\ UNCHANGED left
    /\ UNCHANGED <<exch, want, code, more, ended>>

CopyDone ==
    /\ Go("copying", "finishing")
    /\ ~code
    /\ exch = "copying"
    /\ IF want = "out"
       THEN UNCHANGED ended
       ELSE ~more /\ ended' = TRUE
    /\ UNCHANGED <<exch, want, code, more, left>>

Threw ==
    /\ Go("copying", "settling")
    /\ code
    /\ UNCHANGED <<exch, want, code, more, ended, left>>

CopyLost ==
    /\ ~code
    /\ Lost("copying", "closed")

\* ---- refusing: KEEP-REFUSAL waits for the statement's end

Refused ==
    /\ Go("refusing", "rejected")
    /\ exch = "pending"
    /\ exch' = "idle"
    /\ UNCHANGED <<want, code, more, ended, left>>

RefuseLost == Lost("refusing", "closed")

\* ---- finishing: KEEP-OUTCOME waits for the statement's end

Ok ==
    /\ Go("finishing", "done")
    /\ exch \in {"pending", "copying"}
    /\ exch' = "idle"
    /\ UNCHANGED <<want, code, more, ended, left>>

FinishFailed ==
    /\ Go("finishing", "rejected")
    /\ exch \in {"pending", "copying"}
    /\ exch' = "idle"
    /\ UNCHANGED <<want, code, more, ended, left>>

FinishLost == Lost("finishing", "closed")

\* ---- settling: CLEAR-FINAL aborts a copy in, then waits for the end

Cleared ==
    /\ Go("settling", "rethrown")
    /\ exch = "copying"
    /\ exch' = "idle"
    /\ ended' = (ended \/ want = "in")
    /\ UNCHANGED <<want, code, more, left>>

SettleLost == Lost("settling", "abandoned")

\* ---- TURNS: the body's turn, then the machine again from copying

Turn ==
    /\ Go("turn", "copying")
    /\ code' \in BOOLEAN
    /\ exch' \in {exch, "closed"}
    /\ IF want = "in" /\ ~code'
       THEN /\ more' \in (IF left > 0 THEN BOOLEAN ELSE {FALSE})
            /\ left' = (IF more' THEN left - 1 ELSE left)
       ELSE UNCHANGED <<more, left>>
    /\ UNCHANGED <<want, ended>>

\* The copy has ended; nothing moves.
Terminating ==
    /\ at \in Final \ {"turn"}
    /\ UNCHANGED vars

Step ==
    \/ Wanted \/ StartFailed \/ Other \/ StartLost
    \/ Ready \/ CopyDone \/ Threw \/ CopyLost
    \/ Refused \/ RefuseLost
    \/ Ok \/ FinishFailed \/ FinishLost
    \/ Cleared \/ SettleLost
    \/ Turn

Next == Step \/ Terminating

Spec == Init /\ [][Next]_vars /\ WF_vars(Step)

TypeOK ==
    /\ at \in Resting \cup Final
    /\ exch \in Exchanges
    /\ want \in {"in", "out"}
    /\ code \in BOOLEAN
    /\ more \in BOOLEAN
    /\ ended \in BOOLEAN
    /\ left \in 0..Pieces

\* Every run reaches a FINAL state.
Ends == at \in Resting ~> at \in Final

\* At every FINAL state but turn the exchange is idle, or closed.
FinalExchange ==
    /\ at \in {"done", "rejected", "rethrown"} => exch = "idle"
    /\ at \in {"abandoned", "closed"} => exch = "closed"

\* A copy in leaves copying for idle only once PQputCopyEnd has ended it,
\* in the step that leaves or before.
CopyInEnded ==
    [][want = "in" /\ exch = "copying" /\ exch' = "idle" => ended']_vars
=============================================================================
