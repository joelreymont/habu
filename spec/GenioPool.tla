----------------------------- MODULE GenioPool -----------------------------
\* GENIO's routing (src/lib/genio-core.f) over the entries of its pool,
\* DEVICES, as tasks open, route, write to and close devices. A device is its
\* entry's handle, an entry and the generation its open made; the terminal's
\* handle is 0, which no OPEN answers. DEVICE claims an entry (POOL:CLAIM),
\* fills it and opens it (POOL:OPEN), which makes its generation odd and
\* answers the handle. CLOSE closes the handle by POOL:RETIRE, which compares
\* the handle's generation, makes the generation even and counts the closer
\* a user of the entry in one atomic step, so a stale handle closes nothing;
\* the closer then runs the device's shutdown operation and leaves, and
\* CLOSE returns without waiting for the other users. OUTPUT! checks its
\* handle (POOL:FIND), then stores GENIO's write word in WRITE-CELL and the
\* handle in OUT-CELL. The output funnel calls WRITE-CELL, which runs the
\* routed device's write under POOL:USE: one atomic step checks that the
\* handle's generation is open and counts the task as a user, the entry's
\* write handler runs, and the write leaves when it returns; on a miss the
\* bytes go to the terminal and the task's OUT-CELL and WRITE-CELL are
\* cleared. A leave drops the count; the leave that reads the closed entry's
\* last user tears it down: it runs the device's close operation, then
\* POOL:RELEASE, which leaves the entry SPENT when its next generation would
\* pass GenMax. A write handler may close any device, its own included.
\*
\* Each step below is one atomic step of an interleaving, and each POOL step
\* is one step: Pool.tla checks the races inside them (the free stack,
\* chunks, fresh numbers, generations and users). An entry is FREE, CLAIMED
\* (POOL's HELD between POOL:CLAIM and POOL:OPEN), OPEN, CLOSING (POOL's
\* CLOSED, and its HELD while the leave that read the last user tears the
\* entry down) or SPENT; that split is the model's alone. DEVICE's fill is
\* plain stores, which POOL:OPEN's atomic-add releases, so the fill and the
\* open are one step. A task's OUT-CELL and WRITE-CELL are its own and only
\* its own code reads them, so OUTPUT!'s two stores are one step. Nothing
\* observes the close operation but its own task, so it and POOL:RELEASE are
\* one step. OUTPUT! checks its handle and then stores: two steps, a close
\* between them. A device's own operations but write, the shutdown's
\* effect, input routing, BUSY-CELL, ACTIVE-CELL, WRITE-CELL, which changes
\* only with OUT-CELL, the terminal's fd 1 and a build's entries are left
\* out.
EXTENDS Naturals, FiniteSets

\* Tasks: the tasks. NEntries: the entries of DEVICES. Gens: the claims of
\* all entries. GenMax: the last generation an entry opens in, the code's
\* GEN-MAX.
CONSTANTS Tasks, NEntries, Gens, GenMax

Entries == 1..NEntries
Terminal == 0
NoHandle == [entry |-> Terminal, gen |-> 0, n |-> 0]
Handles == [entry : Entries \cup {Terminal}, gen : 0..GenMax, n : 0..Gens]

\* Each task's place: idle in its own code; fill while DEVICE fills the entry
\* it claimed; route between OUTPUT!'s FIND and its stores; write while the
\* output funnel calls WRITE-CELL; shut while CLOSE runs the shutdown
\* operation; down while a leave that read the last user tears the entry
\* down.
Places == {"idle", "fill", "route", "write", "shut", "down"}

\* claims: the claims of all entries so far. status, gen: each entry's status
\* and generation, odd while OPEN; it never wraps. users: each entry's users,
\* the writes POOL:USE counts and the close POOL:RETIRE counts. handler: the
\* open whose fill stored the entry's write handler, 0 before any. seq: the
\* claims of each entry. opens: the opens not yet closed, each an entry and
\* the number of its claim. issued: the handles DEVICE returned, each an
\* entry, a generation and the claim it came from; any task may hold any of
\* them. pc, tgt, hd: each task's place, the entry it fills, closes or tears
\* down, and the handle its CLOSE, OUTPUT! or teardown checked. out: its
\* OUT-CELL (a handle, NoHandle the terminal). wr: whether it is inside a
\* write, which goes on under a CLOSE the write handler calls.
VARIABLES claims, status, gen, users, handler, seq, opens, issued,
          pc, tgt, hd, out, wr

entries == <<claims, status, gen, users, handler, seq, opens, issued>>
task == <<pc, tgt, hd, out, wr>>
vars == <<entries, task>>

TypeOK ==
    /\ claims \in 0..Gens
    /\ status \in [Entries -> {"FREE", "CLAIMED", "OPEN", "CLOSING", "SPENT"}]
    /\ gen \in [Entries -> 0..(GenMax + 1)]
    /\ users \in [Entries -> 0..(Cardinality(Tasks) + 1)]
    /\ handler \in [Entries -> 0..Gens]
    /\ seq \in [Entries -> 0..Gens]
    /\ opens \subseteq [entry : Entries, n : 1..Gens]
    /\ issued \subseteq [entry : Entries, gen : 1..GenMax, n : 1..Gens]
    /\ pc \in [Tasks -> Places]
    /\ tgt \in [Tasks -> Entries \cup {Terminal}]
    /\ hd \in [Tasks -> Handles]
    /\ out \in [Tasks -> Handles]
    /\ wr \in [Tasks -> BOOLEAN]

Init ==
    /\ claims = 0
    /\ status = [r \in Entries |-> "FREE"]
    /\ gen = [r \in Entries |-> 0]
    /\ users = [r \in Entries |-> 0]
    /\ handler = [r \in Entries |-> 0]
    /\ seq = [r \in Entries |-> 0]
    /\ opens = {}
    /\ issued = {}
    /\ pc = [t \in Tasks |-> "idle"]
    /\ tgt = [t \in Tasks |-> Terminal]
    /\ hd = [t \in Tasks |-> NoHandle]
    /\ out = [t \in Tasks |-> NoHandle]
    /\ wr = [t \in Tasks |-> FALSE]

Go(t, p) == pc' = [pc EXCEPT ![t] = p]

\* Where a CLOSE or a teardown returns to: the write it ran under, else the
\* task's own code.
Back(t) == Go(t, IF wr[t] THEN "write" ELSE "idle")

OPEN(h) == status[h.entry] = "OPEN" /\ gen[h.entry] = h.gen

-----------------------------------------------------------------------------
\* DEVICE: POOL:CLAIM, the fill and POOL:OPEN.

\* POOL:CLAIM of a FREE entry: CLAIMED, a new open, then the fill.
Claim(t) ==
    /\ pc[t] = "idle" /\ claims < Gens
    /\ \E r \in Entries :
        /\ status[r] = "FREE"
        /\ status' = [status EXCEPT ![r] = "CLAIMED"]
        /\ claims' = claims + 1
        /\ seq' = [seq EXCEPT ![r] = @ + 1]
        /\ opens' = opens \cup {[entry |-> r, n |-> seq[r] + 1]}
        /\ tgt' = [tgt EXCEPT ![t] = r]
    /\ Go(t, "fill")
    /\ UNCHANGED <<gen, users, handler, issued, hd, out, wr>>

\* DEVICE stores the operations, and POOL:OPEN makes the generation odd and
\* answers the handle.
Fill(t) ==
    LET r == tgt[t] IN
    /\ pc[t] = "fill"
    /\ status' = [status EXCEPT ![r] = "OPEN"]
    /\ gen' = [gen EXCEPT ![r] = @ + 1]
    /\ handler' = [handler EXCEPT ![r] = seq[r]]
    /\ issued' = issued \cup {[entry |-> r, gen |-> gen[r] + 1, n |-> seq[r]]}
    /\ tgt' = [tgt EXCEPT ![t] = Terminal]
    /\ Go(t, "idle")
    /\ UNCHANGED <<claims, users, seq, opens, hd, out, wr>>

-----------------------------------------------------------------------------
\* CLOSE: POOL:RETIRE, the shutdown operation and its leave. A handle
\* POOL:RETIRE misses is E-GENIO-STATE with nothing changed, so no step
\* models it.

\* POOL:RETIRE compares the handle's generation, makes it even and counts
\* the closer in one step: the entry is CLOSING and the task runs the
\* shutdown operation. A write handler may close any device, its own
\* included.
Close(t, h) ==
    LET r == h.entry IN
    /\ pc[t] \in {"idle", "write"} /\ h \in issued /\ OPEN(h)
    /\ status' = [status EXCEPT ![r] = "CLOSING"]
    /\ gen' = [gen EXCEPT ![r] = @ + 1]
    /\ users' = [users EXCEPT ![r] = @ + 1]
    /\ opens' = {o \in opens : o.entry # r}
    /\ tgt' = [tgt EXCEPT ![t] = r]
    /\ hd' = [hd EXCEPT ![t] = h]
    /\ Go(t, "shut")
    /\ UNCHANGED <<claims, handler, seq, issued, out, wr>>

\* The shutdown operation returns and CLOSE leaves; the leave that reads the
\* last user tears the entry down, else CLOSE returns.
ShutEnd(t) ==
    LET r == tgt[t] IN
    /\ pc[t] = "shut"
    /\ users' = [users EXCEPT ![r] = @ - 1]
    /\ IF users[r] = 1
       THEN /\ Go(t, "down")
            /\ UNCHANGED <<tgt, hd>>
       ELSE /\ tgt' = [tgt EXCEPT ![t] = Terminal]
            /\ hd' = [hd EXCEPT ![t] = NoHandle]
            /\ Back(t)
    /\ UNCHANGED <<claims, status, gen, handler, seq, opens, issued, out, wr>>

\* The close operation, then POOL:RELEASE: FREE, or SPENT when the next
\* generation would pass GenMax.
Teardown(t) ==
    LET r == tgt[t] IN
    /\ pc[t] = "down"
    /\ status' = [status EXCEPT ![r] =
                     IF gen[r] + 1 > GenMax THEN "SPENT" ELSE "FREE"]
    /\ tgt' = [tgt EXCEPT ![t] = Terminal]
    /\ hd' = [hd EXCEPT ![t] = NoHandle]
    /\ Back(t)
    /\ UNCHANGED <<claims, gen, users, handler, seq, opens, issued, out, wr>>

-----------------------------------------------------------------------------
\* OUTPUT!, WITH-IO's restore and the output funnel.

\* OUTPUT!'s FIND passes the handle.
Route(t, h) ==
    /\ pc[t] = "idle" /\ h \in issued /\ OPEN(h)
    /\ hd' = [hd EXCEPT ![t] = h]
    /\ Go(t, "route")
    /\ UNCHANGED <<entries, tgt, out, wr>>

\* OUTPUT! stores GENIO's write word in WRITE-CELL and the handle in
\* OUT-CELL.
RouteStore(t) ==
    /\ pc[t] = "route"
    /\ out' = [out EXCEPT ![t] = hd[t]]
    /\ hd' = [hd EXCEPT ![t] = NoHandle]
    /\ Go(t, "idle")
    /\ UNCHANGED <<entries, tgt, wr>>

\* OUTPUT! or WITH-IO's restore of the terminal.
RouteTerminal(t) ==
    /\ pc[t] = "idle"
    /\ out' = [out EXCEPT ![t] = NoHandle]
    /\ UNCHANGED <<entries, pc, tgt, hd, wr>>

\* `type` or `emit` with a device routed: the funnel calls WRITE-CELL, whose
\* POOL:USE counts the task as a user of the entry while the handle's
\* generation is open; else the bytes go to the terminal and the task's
\* cells are cleared.
Write(t) ==
    LET r == out[t].entry IN
    /\ pc[t] = "idle" /\ out[t] # NoHandle
    /\ IF OPEN(out[t])
       THEN /\ users' = [users EXCEPT ![r] = @ + 1]
            /\ wr' = [wr EXCEPT ![t] = TRUE]
            /\ Go(t, "write")
            /\ UNCHANGED out
       ELSE /\ out' = [out EXCEPT ![t] = NoHandle]
            /\ UNCHANGED <<users, pc, wr>>
    /\ UNCHANGED <<claims, status, gen, handler, seq, opens, issued, tgt, hd>>

\* The entry's write handler returns and the write leaves; the leave that
\* reads a CLOSING entry's last user tears it down.
WriteEnd(t) ==
    LET r == out[t].entry IN
    /\ pc[t] = "write"
    /\ users' = [users EXCEPT ![r] = @ - 1]
    /\ wr' = [wr EXCEPT ![t] = FALSE]
    /\ IF status[r] = "CLOSING" /\ users[r] = 1
       THEN /\ tgt' = [tgt EXCEPT ![t] = r]
            /\ hd' = [hd EXCEPT ![t] = out[t]]
            /\ Go(t, "down")
       ELSE /\ Go(t, "idle")
            /\ UNCHANGED <<tgt, hd>>
    /\ UNCHANGED <<claims, status, gen, handler, seq, opens, issued, out>>

Step(t) ==
    \/ Claim(t) \/ Fill(t) \/ ShutEnd(t) \/ Teardown(t)
    \/ RouteStore(t) \/ RouteTerminal(t) \/ Write(t) \/ WriteEnd(t)
    \/ \E h \in issued : Close(t, h) \/ Route(t, h)

Next == \E t \in Tasks : Step(t)

\* A CLOSE's own steps.
CloseStep(t) == ShutEnd(t) \/ Teardown(t)

\* A CLOSE's own steps are weakly fair; a task's other steps are not.
Spec == Init /\ [][Next]_vars /\ \A t \in Tasks : WF_vars(CloseStep(t))

-----------------------------------------------------------------------------
\* Properties

\* A CLAIMED or OPEN entry belongs to one open, and no other entry to any.
OneOpen ==
    \A r \in Entries :
        Cardinality({o \in opens : o.entry = r})
            = IF status[r] \in {"CLAIMED", "OPEN"} THEN 1 ELSE 0

\* A handle OPEN? passes names the open that holds its entry: the entry is
\* OPEN in the handle's generation only while the claim that made it is open.
OpenNamesOpen ==
    \A h \in issued : OPEN(h) => [entry |-> h.entry, n |-> h.n] \in opens

\* A close holds the entry of the open its handle names: a stale handle never
\* closes a later open of its entry.
CloseOwn ==
    \A t \in Tasks : pc[t] = "shut" => seq[tgt[t]] = hd[t].n

\* While a write runs, a CLOSE its handler calls included, the entry its
\* handle names is neither released nor claimed again, and its handler is
\* the one the handle's open stored. A CLOSE may make the entry CLOSING
\* meanwhile.
WriteLive ==
    \A t \in Tasks :
        LET r == out[t].entry IN
        wr[t] =>
            /\ status[r] \in {"OPEN", "CLOSING"}
            /\ seq[r] = out[t].n
            /\ handler[r] = out[t].n

\* The close operation runs with no user of its entry inside.
CloseQuiet ==
    [][\A t \in Tasks :
           pc[t] = "down" /\ pc'[t] # "down" => users[tgt[t]] = 0]_vars

\* At most one task tears an entry down, and only the close of the open its
\* handle names.
OneTeardown ==
    \A t \in Tasks :
        pc[t] = "down" =>
            /\ status[tgt[t]] = "CLOSING"
            /\ seq[tgt[t]] = hd[t].n
            /\ \A u \in Tasks \ {t} : pc[u] = "down" => tgt[u] # tgt[t]

\* With only its own steps fair, every CLOSE returns, whatever the other
\* tasks do.
CloseEnds == \A t \in Tasks : pc[t] = "shut" ~> pc[t] \notin {"shut", "down"}

\* With every task's steps fair, every CLOSING entry is given back.
GivenBack ==
    (\A t \in Tasks : WF_vars(Step(t))) =>
        \A r \in Entries :
            status[r] = "CLOSING" ~> status[r] \in {"FREE", "SPENT"}
=============================================================================
