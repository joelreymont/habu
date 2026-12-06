----------------------------- MODULE GenioRows -----------------------------
\* GENIO's routing (src/lib/genio-core.f) over the rows of its ROWS table,
\* DEVICES, as tasks open, route, write to and close devices. A device is
\* its row's handle, a row and the generation its open made; the terminal's
\* handle is 0, which no OPEN answers. DEVICE claims a row (ROWS:CLAIM),
\* fills it and opens it (ROWS:OPEN), which makes its generation odd and
\* answers the handle. CLOSE claims the close by ROWS:RETIRE, which compares
\* the handle's generation and makes the generation even in one atomic
\* step, so a stale handle closes nothing, and then waits until the row's
\* users read 0; RETIRE-ROW then clears the closing task's routing cells
\* where they hold the handle and gives the row back by ROWS:RELEASE, which
\* leaves it SPENT when its next generation would pass GenMax. OUTPUT!
\* checks its handle (ROWS:FIND), then stores GENIO's write word in
\* WRITE-CELL and the handle in OUT-CELL. The output funnel calls WRITE-CELL,
\* which runs the routed device's write under ROWS:USE: one atomic step
\* checks that the handle's generation is open and counts the task as a
\* user, the row's write handler runs, and DONE drops the count when it
\* returns; on a miss the bytes go to the terminal and the task's OUT-CELL
\* and WRITE-CELL are cleared.
\*
\* Each step below is one atomic step of an interleaving. Each ROWS call is
\* one step, but ROWS:RETIRE is two, its atomic step and the end of its wait:
\* Rows.tla checks the races inside them (the free stack, chunks, fresh
\* numbers, generations and users). A row's status is ROWS's FREE, HELD,
\* OPEN or SPENT, with HELD split by who holds the row: CLAIMED, the claim
\* between ROWS:CLAIM and ROWS:OPEN, or CLOSING, the RETIRE that won until
\* ROWS:RELEASE; that split is the model's alone. DEVICE's fill is plain
\* stores, which ROWS:OPEN's atomic-add releases, so the fill and the open
\* are one step. A task's OUT-CELL and WRITE-CELL are its own and only its
\* own code reads them, so OUTPUT!'s two stores are one step, and so is
\* RETIRE-ROW's clearing of them with ROWS:RELEASE; nothing observes the
\* closer between the end of RETIRE's wait and ROWS:RELEASE, so they are one
\* step too. OUTPUT! checks its handle and then stores: two steps, a close
\* between them. A device's own operations, input routing, BUSY-CELL,
\* WRITE-CELL, which changes only with OUT-CELL, the terminal's fd 1 and a
\* build's rows are left out.
EXTENDS Naturals, FiniteSets, TLC

\* Tasks: the tasks. NRows: the rows of DEVICES. Gens: the claims of all
\* rows. GenMax: the last generation a row opens in, the code's GEN-MAX.
CONSTANTS Tasks, NRows, Gens, GenMax

Rows == 1..NRows
Terminal == 0
NoHandle == [row |-> Terminal, gen |-> 0, n |-> 0]
Handles == [row : Rows \cup {Terminal}, gen : 0..GenMax, n : 0..Gens]

\* Each task's place: idle in its own code; fill while DEVICE fills the row
\* it claimed; free in RETIRE-ROW; route between OUTPUT!'s FIND and its
\* stores; write while the output funnel calls WRITE-CELL.
Places == {"idle", "fill", "free", "route", "write"}

\* claims: the claims of all rows so far. status, gen: each row's status and
\* generation, odd while OPEN; it never wraps. users: each row's users,
\* the writes ROWS:USE counts. handler: the open whose fill stored the
\* row's write handler, 0 before any. seq: the claims of each row. opens:
\* the opens not yet closed, each a row and the number of its claim.
\* issued: the handles DEVICE returned, each a row, a generation and the
\* claim it came from; any task may hold any of them.
\* pc, tgt, hd: each task's place, the row it fills or retires, and the
\* handle its CLOSE or OUTPUT! checked. out: its OUT-CELL (a handle,
\* NoHandle the terminal).
VARIABLES claims, status, gen, users, handler, seq, opens, issued,
          pc, tgt, hd, out

rows == <<claims, status, gen, users, handler, seq, opens, issued>>
task == <<pc, tgt, hd, out>>
vars == <<rows, task>>

TypeOK ==
    /\ claims \in 0..Gens
    /\ status \in [Rows -> {"FREE", "CLAIMED", "OPEN", "CLOSING", "SPENT"}]
    /\ gen \in [Rows -> 0..(GenMax + 1)]
    /\ users \in [Rows -> 0..Cardinality(Tasks)]
    /\ handler \in [Rows -> 0..Gens]
    /\ seq \in [Rows -> 0..Gens]
    /\ opens \subseteq [row : Rows, n : 1..Gens]
    /\ issued \subseteq [row : Rows, gen : 1..GenMax, n : 1..Gens]
    /\ pc \in [Tasks -> Places]
    /\ tgt \in [Tasks -> Rows \cup {Terminal}]
    /\ hd \in [Tasks -> Handles]
    /\ out \in [Tasks -> Handles]

Init ==
    /\ claims = 0
    /\ status = [r \in Rows |-> "FREE"]
    /\ gen = [r \in Rows |-> 0]
    /\ users = [r \in Rows |-> 0]
    /\ handler = [r \in Rows |-> 0]
    /\ seq = [r \in Rows |-> 0]
    /\ opens = {}
    /\ issued = {}
    /\ pc = [t \in Tasks |-> "idle"]
    /\ tgt = [t \in Tasks |-> Terminal]
    /\ hd = [t \in Tasks |-> NoHandle]
    /\ out = [t \in Tasks |-> NoHandle]

Go(t, p) == pc' = [pc EXCEPT ![t] = p]

OPEN(h) == status[h.row] = "OPEN" /\ gen[h.row] = h.gen

-----------------------------------------------------------------------------
\* DEVICE: ROWS:CLAIM, the fill and ROWS:OPEN.

\* ROWS:CLAIM of a FREE row: CLAIMED, a new open, then the fill.
Claim(t) ==
    /\ pc[t] = "idle" /\ claims < Gens
    /\ \E r \in Rows :
        /\ status[r] = "FREE"
        /\ status' = [status EXCEPT ![r] = "CLAIMED"]
        /\ claims' = claims + 1
        /\ seq' = [seq EXCEPT ![r] = @ + 1]
        /\ opens' = opens \cup {[row |-> r, n |-> seq[r] + 1]}
        /\ tgt' = [tgt EXCEPT ![t] = r]
    /\ Go(t, "fill")
    /\ UNCHANGED <<gen, users, handler, issued, hd, out>>

\* DEVICE stores the operations, and ROWS:OPEN makes the generation odd and
\* answers the handle.
Fill(t) ==
    LET r == tgt[t] IN
    /\ pc[t] = "fill"
    /\ status' = [status EXCEPT ![r] = "OPEN"]
    /\ gen' = [gen EXCEPT ![r] = @ + 1]
    /\ handler' = [handler EXCEPT ![r] = seq[r]]
    /\ issued' = issued \cup {[row |-> r, gen |-> gen[r] + 1, n |-> seq[r]]}
    /\ tgt' = [tgt EXCEPT ![t] = Terminal]
    /\ Go(t, "idle")
    /\ UNCHANGED <<claims, users, seq, opens, hd, out>>

-----------------------------------------------------------------------------
\* CLOSE: ROWS:RETIRE, its wait, then RETIRE-ROW. A handle ROWS:RETIRE
\* answers 0 for is E-GENIO-STATE with nothing changed, so no step models it.

\* ROWS:RETIRE compares the handle's generation and claims the close in one
\* step: the row is CLOSING in the next, even generation, and the task waits.
Close(t, h) ==
    LET r == h.row IN
    /\ pc[t] = "idle" /\ h \in issued /\ OPEN(h)
    /\ status' = [status EXCEPT ![r] = "CLOSING"]
    /\ gen' = [gen EXCEPT ![r] = @ + 1]
    /\ opens' = {o \in opens : o.row # r}
    /\ tgt' = [tgt EXCEPT ![t] = r]
    /\ hd' = [hd EXCEPT ![t] = h]
    /\ Go(t, "free")
    /\ UNCHANGED <<claims, users, handler, seq, issued, out>>

\* Once the row's users read 0, the end of ROWS:RETIRE's wait, RETIRE-ROW:
\* the closing task's cells cleared when OUT-CELL holds the handle, then
\* ROWS:RELEASE: FREE, or SPENT when the next generation would pass GenMax.
Release(t) ==
    LET r == tgt[t] IN
    /\ pc[t] = "free" /\ users[r] = 0
    /\ IF out[t] = hd[t]
       THEN out' = [out EXCEPT ![t] = NoHandle]
       ELSE UNCHANGED out
    /\ status' = [status EXCEPT ![r] =
                     IF gen[r] + 1 > GenMax THEN "SPENT" ELSE "FREE"]
    /\ tgt' = [tgt EXCEPT ![t] = Terminal]
    /\ hd' = [hd EXCEPT ![t] = NoHandle]
    /\ Go(t, "idle")
    /\ UNCHANGED <<claims, gen, users, handler, seq, opens, issued>>

-----------------------------------------------------------------------------
\* OUTPUT! and RESTORE-OUT, and the output funnel.

\* OUTPUT!'s FIND passes the handle.
Route(t, h) ==
    /\ pc[t] = "idle" /\ h \in issued /\ OPEN(h)
    /\ hd' = [hd EXCEPT ![t] = h]
    /\ Go(t, "route")
    /\ UNCHANGED <<rows, tgt, out>>

\* OUTPUT! stores GENIO's write word in WRITE-CELL and the handle in
\* OUT-CELL.
RouteStore(t) ==
    /\ pc[t] = "route"
    /\ out' = [out EXCEPT ![t] = hd[t]]
    /\ hd' = [hd EXCEPT ![t] = NoHandle]
    /\ Go(t, "idle")
    /\ UNCHANGED <<rows, tgt>>

\* OUTPUT! of the terminal, or RESTORE-OUT of a handle OPEN? rejects.
RouteTerminal(t) ==
    /\ pc[t] = "idle"
    /\ out' = [out EXCEPT ![t] = NoHandle]
    /\ UNCHANGED <<rows, pc, tgt, hd>>

\* `type` or `emit` with a device routed: the funnel calls WRITE-CELL, whose
\* ROWS:USE counts the task as a user of the row while the handle's
\* generation is open; else the bytes go to the terminal and the task's
\* cells are cleared.
Write(t) ==
    LET r == out[t].row IN
    /\ pc[t] = "idle" /\ out[t] # NoHandle
    /\ IF OPEN(out[t])
       THEN /\ users' = [users EXCEPT ![r] = @ + 1]
            /\ Go(t, "write")
            /\ UNCHANGED out
       ELSE /\ out' = [out EXCEPT ![t] = NoHandle]
            /\ UNCHANGED <<users, pc>>
    /\ UNCHANGED <<claims, status, gen, handler, seq, opens, issued, tgt, hd>>

\* The row's write handler returns and DONE drops the count.
WriteEnd(t) ==
    LET r == out[t].row IN
    /\ pc[t] = "write"
    /\ users' = [users EXCEPT ![r] = @ - 1]
    /\ Go(t, "idle")
    /\ UNCHANGED <<claims, status, gen, handler, seq, opens, issued,
                   tgt, hd, out>>

Next ==
    \E t \in Tasks :
        \/ Claim(t) \/ Fill(t) \/ Release(t)
        \/ RouteStore(t) \/ RouteTerminal(t) \/ Write(t) \/ WriteEnd(t)
        \/ \E h \in issued : Close(t, h) \/ Route(t, h)

Spec == Init /\ [][Next]_vars

\* The tasks are alike: a state and its tasks swapped are checked once.
TaskPerms == Permutations(Tasks)

-----------------------------------------------------------------------------
\* Properties

\* A CLAIMED or OPEN row belongs to one open, and no other row to any.
OneOpen ==
    \A r \in Rows :
        Cardinality({o \in opens : o.row = r})
            = IF status[r] \in {"CLAIMED", "OPEN"} THEN 1 ELSE 0

\* A handle OPEN? passes names the open that holds its row: the row is OPEN
\* in the handle's generation only while the claim that made it is open.
OpenNamesOpen ==
    \A h \in issued : OPEN(h) => [row |-> h.row, n |-> h.n] \in opens

\* A close holds the row of the open its handle names: a stale handle never
\* closes a later open of its row.
CloseOwn ==
    \A t \in Tasks : pc[t] = "free" => seq[tgt[t]] = hd[t].n

\* While a write runs, the row its handle names is neither released nor
\* claimed again, and its handler is the one the handle's open stored.
\* Another task's RETIRE may make the row CLOSING meanwhile.
WriteLive ==
    \A t \in Tasks :
        LET r == out[t].row IN
        pc[t] = "write" =>
            /\ status[r] \in {"OPEN", "CLOSING"}
            /\ seq[r] = out[t].n
            /\ handler[r] = out[t].n
=============================================================================
