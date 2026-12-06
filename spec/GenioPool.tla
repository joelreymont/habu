----------------------------- MODULE GenioPool -----------------------------
\* GENIO's routing (src/lib/genio-core.f) over the entries of its pool,
\* DEVICES, as tasks open, route, write to and close devices. A device is its
\* entry's handle, an entry and the generation its open made; the terminal's
\* handle is 0, which no OPEN answers. DEVICE claims an entry (POOL:CLAIM),
\* fills it and opens it (POOL:OPEN), which makes its generation odd and
\* answers the handle. CLOSE claims the close by POOL:RETIRE, which compares
\* the handle's generation and makes the generation even in one atomic step,
\* so a stale handle closes nothing, and then waits until the entry's users
\* read 0; RETIRE-ENTRY then clears the closing task's routing cells where
\* they hold the handle and gives the entry back by POOL:RELEASE, which
\* leaves it SPENT when its next generation would pass GenMax. OUTPUT! checks
\* its handle (POOL:FIND), then stores GENIO's write word in WRITE-CELL and
\* the handle in OUT-CELL. The output funnel calls WRITE-CELL, which runs the
\* routed device's write under POOL:USE: one atomic step checks that the
\* handle's generation is open and counts the task as a user, the entry's
\* write handler runs, and DONE drops the count when it returns; on a miss
\* the bytes go to the terminal and the task's OUT-CELL and WRITE-CELL are
\* cleared.
\*
\* Each step below is one atomic step of an interleaving. Each POOL call is
\* one step, but POOL:RETIRE is two, its atomic step and the end of its wait:
\* Pool.tla checks the races inside them (the free stack, chunks, fresh
\* numbers, generations and users). An entry's status is POOL's FREE, HELD,
\* OPEN or SPENT, with HELD split by who holds the entry: CLAIMED, the claim
\* between POOL:CLAIM and POOL:OPEN, or CLOSING, the RETIRE that won until
\* POOL:RELEASE; that split is the model's alone. DEVICE's fill is plain
\* stores, which POOL:OPEN's atomic-add releases, so the fill and the open
\* are one step. A task's OUT-CELL and WRITE-CELL are its own and only its
\* own code reads them, so OUTPUT!'s two stores are one step, and so is
\* RETIRE-ENTRY's clearing of them with POOL:RELEASE; nothing observes the
\* closer between the end of RETIRE's wait and POOL:RELEASE, so they are one
\* step too. OUTPUT! checks its handle and then stores: two steps, a close
\* between them. A device's own operations, input routing, BUSY-CELL,
\* WRITE-CELL, which changes only with OUT-CELL, the terminal's fd 1 and a
\* build's entries are left out.
EXTENDS Naturals, FiniteSets, TLC

\* Tasks: the tasks. NEntries: the entries of DEVICES. Gens: the claims of
\* all entries. GenMax: the last generation an entry opens in, the code's
\* GEN-MAX.
CONSTANTS Tasks, NEntries, Gens, GenMax

Entries == 1..NEntries
Terminal == 0
NoHandle == [entry |-> Terminal, gen |-> 0, n |-> 0]
Handles == [entry : Entries \cup {Terminal}, gen : 0..GenMax, n : 0..Gens]

\* Each task's place: idle in its own code; fill while DEVICE fills the entry
\* it claimed; free in RETIRE-ENTRY; route between OUTPUT!'s FIND and its
\* stores; write while the output funnel calls WRITE-CELL.
Places == {"idle", "fill", "free", "route", "write"}

\* claims: the claims of all entries so far. status, gen: each entry's status
\* and generation, odd while OPEN; it never wraps. users: each entry's users,
\* the writes POOL:USE counts. handler: the open whose fill stored the
\* entry's write handler, 0 before any. seq: the claims of each entry. opens:
\* the opens not yet closed, each an entry and the number of its claim.
\* issued: the handles DEVICE returned, each an entry, a generation and the
\* claim it came from; any task may hold any of them. pc, tgt, hd: each
\* task's place, the entry it fills or retires, and the handle its CLOSE or
\* OUTPUT! checked. out: its OUT-CELL (a handle, NoHandle the terminal).
VARIABLES claims, status, gen, users, handler, seq, opens, issued,
          pc, tgt, hd, out

entries == <<claims, status, gen, users, handler, seq, opens, issued>>
task == <<pc, tgt, hd, out>>
vars == <<entries, task>>

TypeOK ==
    /\ claims \in 0..Gens
    /\ status \in [Entries -> {"FREE", "CLAIMED", "OPEN", "CLOSING", "SPENT"}]
    /\ gen \in [Entries -> 0..(GenMax + 1)]
    /\ users \in [Entries -> 0..Cardinality(Tasks)]
    /\ handler \in [Entries -> 0..Gens]
    /\ seq \in [Entries -> 0..Gens]
    /\ opens \subseteq [entry : Entries, n : 1..Gens]
    /\ issued \subseteq [entry : Entries, gen : 1..GenMax, n : 1..Gens]
    /\ pc \in [Tasks -> Places]
    /\ tgt \in [Tasks -> Entries \cup {Terminal}]
    /\ hd \in [Tasks -> Handles]
    /\ out \in [Tasks -> Handles]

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

Go(t, p) == pc' = [pc EXCEPT ![t] = p]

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
    /\ UNCHANGED <<gen, users, handler, issued, hd, out>>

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
    /\ UNCHANGED <<claims, users, seq, opens, hd, out>>

-----------------------------------------------------------------------------
\* CLOSE: POOL:RETIRE, its wait, then RETIRE-ENTRY. A handle POOL:RETIRE
\* answers 0 for is E-GENIO-STATE with nothing changed, so no step models it.

\* POOL:RETIRE compares the handle's generation and claims the close in one
\* step: the entry is CLOSING in the next, even generation, and the task
\* waits.
Close(t, h) ==
    LET r == h.entry IN
    /\ pc[t] = "idle" /\ h \in issued /\ OPEN(h)
    /\ status' = [status EXCEPT ![r] = "CLOSING"]
    /\ gen' = [gen EXCEPT ![r] = @ + 1]
    /\ opens' = {o \in opens : o.entry # r}
    /\ tgt' = [tgt EXCEPT ![t] = r]
    /\ hd' = [hd EXCEPT ![t] = h]
    /\ Go(t, "free")
    /\ UNCHANGED <<claims, users, handler, seq, issued, out>>

\* Once the entry's users read 0, the end of POOL:RETIRE's wait,
\* RETIRE-ENTRY: the closing task's cells cleared when OUT-CELL holds the
\* handle, then POOL:RELEASE: FREE, or SPENT when the next generation would
\* pass GenMax.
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
\* OUTPUT!, WITH-IO's restore and the output funnel.

\* OUTPUT!'s FIND passes the handle.
Route(t, h) ==
    /\ pc[t] = "idle" /\ h \in issued /\ OPEN(h)
    /\ hd' = [hd EXCEPT ![t] = h]
    /\ Go(t, "route")
    /\ UNCHANGED <<entries, tgt, out>>

\* OUTPUT! stores GENIO's write word in WRITE-CELL and the handle in
\* OUT-CELL.
RouteStore(t) ==
    /\ pc[t] = "route"
    /\ out' = [out EXCEPT ![t] = hd[t]]
    /\ hd' = [hd EXCEPT ![t] = NoHandle]
    /\ Go(t, "idle")
    /\ UNCHANGED <<entries, tgt>>

\* OUTPUT! or WITH-IO's restore of the terminal.
RouteTerminal(t) ==
    /\ pc[t] = "idle"
    /\ out' = [out EXCEPT ![t] = NoHandle]
    /\ UNCHANGED <<entries, pc, tgt, hd>>

\* `type` or `emit` with a device routed: the funnel calls WRITE-CELL, whose
\* POOL:USE counts the task as a user of the entry while the handle's
\* generation is open; else the bytes go to the terminal and the task's
\* cells are cleared.
Write(t) ==
    LET r == out[t].entry IN
    /\ pc[t] = "idle" /\ out[t] # NoHandle
    /\ IF OPEN(out[t])
       THEN /\ users' = [users EXCEPT ![r] = @ + 1]
            /\ Go(t, "write")
            /\ UNCHANGED out
       ELSE /\ out' = [out EXCEPT ![t] = NoHandle]
            /\ UNCHANGED <<users, pc>>
    /\ UNCHANGED <<claims, status, gen, handler, seq, opens, issued, tgt, hd>>

\* The entry's write handler returns and DONE drops the count.
WriteEnd(t) ==
    LET r == out[t].entry IN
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
    \A t \in Tasks : pc[t] = "free" => seq[tgt[t]] = hd[t].n

\* While a write runs, the entry its handle names is neither released nor
\* claimed again, and its handler is the one the handle's open stored.
\* Another task's RETIRE may make the entry CLOSING meanwhile.
WriteLive ==
    \A t \in Tasks :
        LET r == out[t].entry IN
        pc[t] = "write" =>
            /\ status[r] \in {"OPEN", "CLOSING"}
            /\ seq[r] = out[t].n
            /\ handler[r] = out[t].n
=============================================================================
