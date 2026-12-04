--------------------------------- MODULE Pg ---------------------------------
\* One PG connection's exchange (src/lib/pg.f) as its EXCHANGE table moves
\* it, with its owner task and the server. Each action named after a line of
\* the table is a word moving the exchange by that line: Claim
\* CLAIM-CONN-SLOT and OPEN-CONN-SLOT, Open CONNECT-START, Unopened a
\* CONNECT-START that fails before its move (RETIRE-CONN-SLOT on a slot still
\* closed), Send ARM-QUERY, Unsent SEND-FAILED, Dropped the close
\* CONN-LOST makes after it, FirstPoll and Connected POLL-CONNECT, Answered
\* QUERY-DONE, CopyBegins a copy scope's FIRST-STATUS, and Close and WaitLost
\* RETIRE-CONN-SLOT under CLOSE, ABANDON, a found end (ENDED?, NOTIFIED?), a
\* rejected attempt, a transport failure, a failed or expired wait or a halt.
\* No OUT-OF-TURN line runs: IDLE-CHECK and POLL-SLOT test the exchange first;
\* Open follows Claim, which takes a free slot, so closed; Unsent and
\* CopyBegins follow Send.
\*
\* A wait is AWAIT, a run of POLLs or a WITH- scope's wait (WAIT-PROGRESS,
\* or a copy's FIRST-RESULT and the wait after it when the statement starts
\* no copy, or COPY-WAIT for a row or a flush). The server answers each wait,
\* or the link fails, so every wait ends: AWAIT, and a scope's wait on a
\* connection with no bound, have none, so this rests on the server or the OS
\* ending it. A poll that asks for more readiness changes nothing the model
\* holds, so it is left out. Another task's CANCEL only reads the exchange, so
\* it is left out; PgCancel.tla models the cancel object it takes.
EXTENDS Naturals

States == {"closed", "starting", "connecting", "idle", "pending", "copying"}
Waits == {"starting", "connecting", "pending", "copying"}

\* at: the exchange. owner: what the owner task is doing, free between its
\* words, waiting in a wait, sending between ARM-QUERY and libpq's answer to
\* the send, dropping between SEND-FAILED's move and its close, opening
\* between CLAIM-CONN-SLOT and CONNECT-START's move or retire. out: the
\* statements sent that the server has not answered and the connection still
\* holds.
VARIABLES at, owner, out
vars == <<at, owner, out>>

Init ==
    /\ at = "closed"
    /\ owner = "free"
    /\ out = 0

\* ---- The owner's words

Claim ==
    /\ owner = "free"
    /\ at = "closed"
    /\ owner' = "opening"
    /\ UNCHANGED <<at, out>>

Open ==
    /\ owner = "opening"
    /\ at' = "starting"
    /\ owner' = "free"
    /\ UNCHANGED out

Unopened ==
    /\ owner = "opening"
    /\ owner' = "free"
    /\ UNCHANGED <<at, out>>

Send ==
    /\ owner = "free"
    /\ at = "idle"
    /\ at' = "pending"
    /\ owner' = "sending"
    /\ UNCHANGED out

Wait ==
    /\ owner = "free"
    /\ at \in Waits
    /\ owner' = "waiting"
    /\ UNCHANGED <<at, out>>

Close ==
    /\ owner = "free"
    /\ at # "closed"
    /\ at' = "closed"
    /\ out' = 0
    /\ UNCHANGED owner

\* ---- libpq's answer to a send

Sent ==
    /\ owner = "sending"
    /\ owner' = "free"
    /\ out' = out + 1
    /\ UNCHANGED at

Unsent ==
    /\ owner = "sending"
    /\ at = "pending"
    /\ at' = "idle"
    /\ owner' = "dropping"
    /\ UNCHANGED out

Dropped ==
    /\ owner = "dropping"
    /\ at = "idle"
    /\ at' = "closed"
    /\ owner' = "free"
    /\ out' = 0

\* ---- A wait's steps

FirstPoll ==
    /\ owner = "waiting"
    /\ at = "starting"
    /\ at' = "connecting"
    /\ UNCHANGED <<owner, out>>

Connected ==
    /\ owner = "waiting"
    /\ at = "connecting"
    /\ at' = "idle"
    /\ owner' = "free"
    /\ UNCHANGED out

Answered ==
    /\ owner = "waiting"
    /\ at \in {"pending", "copying"}
    /\ at' = "idle"
    /\ owner' = "free"
    /\ out' = out - 1

CopyBegins ==
    /\ owner = "waiting"
    /\ at = "pending"
    /\ at' = "copying"
    /\ owner' = "free"
    /\ UNCHANGED out

\* A copy's row arrived or its piece was flushed.
Rows ==
    /\ owner = "waiting"
    /\ at = "copying"
    /\ owner' = "free"
    /\ UNCHANGED <<at, out>>

WaitLost ==
    /\ owner = "waiting"
    /\ at' = "closed"
    /\ owner' = "free"
    /\ out' = 0

Next ==
    \/ Claim \/ Open \/ Unopened \/ Send \/ Wait \/ Close
    \/ Sent \/ Unsent \/ Dropped
    \/ FirstPoll \/ Connected \/ Answered \/ CopyBegins \/ Rows \/ WaitLost

Spec ==
    /\ Init /\ [][Next]_vars
    /\ WF_vars(Sent \/ Unsent)
    /\ WF_vars(Dropped)
    /\ WF_vars(FirstPoll \/ Connected \/ Answered \/ CopyBegins \/ Rows
               \/ WaitLost)

TypeOK ==
    /\ at \in States
    /\ owner \in {"free", "opening", "waiting", "sending", "dropping"}
    /\ out \in Nat

\* At most one operation is pending.
OnePending == out <= 1

\* A statement is sent only from idle.
SendFromIdle ==
    /\ [][out' > out => owner = "sending" /\ at = "pending"]_vars
    /\ [][at' = "pending" /\ at # "pending" => at = "idle"]_vars

\* Every wait ends idle, copying or closed, and it ends.
WaitEnds ==
    [][owner = "waiting" /\ owner' # "waiting" =>
        at' \in {"idle", "copying", "closed"}]_vars
WaitsEnd == owner = "waiting" ~> owner # "waiting"

\* A closed connection, a lost one included, takes no send.
ClosedNoSend == [][at = "closed" => at' # "pending" /\ out' = 0]_vars
=============================================================================
