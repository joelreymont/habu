----------------------------- MODULE GenioRows -----------------------------
\* GENIO's device rows (src/lib/genio-core.f) as tasks open, route, write to
\* and close devices, with the rows in grow-only chunks and no device count.
\* A row moves FREE -> CLAIMING by CLAIM-ROW's atomic-cas, CLAIMING -> LIVE
\* when DEVICE has filled it, LIVE -> CLOSING by CLAIM-CLOSE's atomic-cas,
\* and CLOSING -> FREE by RETIRE-ROW, which clears the closing task's routing
\* cells when its OUT-CELL names the row, adds one to the row's generation,
\* and only then stores FREE. A handle is a row and the generation DEVICE
\* read when it filled the row; OPEN? holds while the row is LIVE in that
\* generation. When CLAIM-ROW finds no FREE row it links a chunk of FREE
\* rows; rows never move and chunks are never unlinked.
\*
\* Each step below is one atomic step of an interleaving. A row's status is
\* stored by atomic-cas or atomic!, which release, and read by atomic@,
\* which acquires; DEVICE's fill and RETIRE-ROW's generation store are plain
\* stores the next status store releases, and the claimant's atomic-cas
\* acquires, so a fill or a store of the generation is one step with the
\* status store after it, and a claim sees the generation the last retire
\* stored. OPEN? reads the status, then the generation: a generation only
\* grows and is stored before FREE, so a row LIVE in a later generation than
\* the handle's never reads back the handle's, and the two reads are one
\* step. A chunk's rows are FREE before the store that links it. A task's
\* OUT-CELL and WRITE-CELL are its own and only its own code reads them, so
\* OUTPUT!'s two stores, and RETIRE-ROW's clearing of them, are one step.
\* CLOSE checks its handle (ROW) and then claims the row by atomic-cas of
\* LIVE, and OUTPUT! checks its handle and then reads the row's write
\* handler: each is two steps. A device's own operations, input routing,
\* BUSY-CELL and the terminal's fd 1 are left out.
EXTENDS Naturals, FiniteSets, TLC

\* Tasks: the tasks. ChunkRows: the rows a chunk links. Chunks: the chunks
\* that may be linked, the first at the start. Gens: the claims of one row,
\* so a row's generation stays at most Gens. A generation is only compared
\* for equality, so a row closed and claimed again, Gens = 2, is every race
\* a handle has with its row.
CONSTANTS Tasks, ChunkRows, Chunks, Gens

Rows == 1..(Chunks * ChunkRows)
Terminal == 0
None == 0
NoHandle == [row |-> Terminal, gen |-> 0, n |-> 0]

\* Each task's place: idle in its own code; claim in CLAIM-ROW's search;
\* fill while DEVICE fills the row it claimed; cas between CLOSE's ROW and
\* CLAIM-CLOSE; bump in RETIRE-ROW before its generation store; free before
\* its store of FREE; route between OUTPUT!'s ROW and its stores; write while
\* the output funnel calls WRITE-CELL.
Places == {"idle", "claim", "fill", "cas", "bump", "free", "route", "write"}

\* chunks: the chunks linked. status, gen: each row's status and generation.
\* handler: the open whose fill stored the row's write handler, 0 before
\* any. seq: the claims of each row. opens: the opens not yet closed, each a
\* row and the number of its claim. issued: the handles DEVICE returned,
\* each a row, a generation and the claim it came from; any task may hold
\* any of them.
\* pc, tgt, hd: each task's place, the row it claims or retires, and the
\* handle its CLOSE or OUTPUT! checked. out, wcell: its OUT-CELL (a row, 0
\* the terminal) and WRITE-CELL (the claim whose handler it holds, None for
\* 0). rgen: the generation of the handle it routed to.
VARIABLES chunks, status, gen, handler, seq, opens, issued,
          pc, tgt, hd, out, wcell, rgen

rows == <<chunks, status, gen, handler, seq, opens, issued>>
task == <<pc, tgt, hd, out, wcell, rgen>>
vars == <<rows, task>>

Linked == 1..(chunks * ChunkRows)

TypeOK ==
    /\ chunks \in 1..Chunks
    /\ status \in [Rows -> {"FREE", "CLAIMING", "LIVE", "CLOSING"}]
    /\ gen \in [Rows -> Nat]
    /\ handler \in [Rows -> 0..Gens]
    /\ seq \in [Rows -> 0..Gens]
    /\ opens \subseteq [row : Rows, n : 1..Gens]
    /\ issued \subseteq [row : Rows, gen : Nat, n : 1..Gens]
    /\ pc \in [Tasks -> Places]
    /\ tgt \in [Tasks -> Rows \cup {Terminal}]
    /\ out \in [Tasks -> Rows \cup {Terminal}]
    /\ hd \in [Tasks -> [row : Rows \cup {Terminal}, gen : Nat, n : 0..Gens]]
    /\ wcell \in [Tasks -> 0..Gens]
    /\ rgen \in [Tasks -> Nat]

Init ==
    /\ chunks = 1
    /\ status = [r \in Rows |-> "FREE"]
    /\ gen = [r \in Rows |-> 0]
    /\ handler = [r \in Rows |-> 0]
    /\ seq = [r \in Rows |-> 0]
    /\ opens = {}
    /\ issued = {}
    /\ pc = [t \in Tasks |-> "idle"]
    /\ tgt = [t \in Tasks |-> Terminal]
    /\ hd = [t \in Tasks |-> NoHandle]
    /\ out = [t \in Tasks |-> Terminal]
    /\ wcell = [t \in Tasks |-> None]
    /\ rgen = [t \in Tasks |-> 0]

Go(t, p) == pc' = [pc EXCEPT ![t] = p]

OPEN(h) == status[h.row] = "LIVE" /\ gen[h.row] = h.gen

\* A row CLAIM-ROW may still take: FREE, with claims left in the bound.
Claimable(r) == status[r] = "FREE" /\ seq[r] < Gens

-----------------------------------------------------------------------------
\* DEVICE: CLAIM-ROW, then the fill.

Open(t) ==
    /\ pc[t] = "idle"
    /\ Go(t, "claim")
    /\ UNCHANGED <<rows, tgt, hd, out, wcell, rgen>>

\* CLAIM-ROW's atomic-cas of FREE to CLAIMING on a linked row; a lost one
\* changes nothing and the search goes on.
Claim(t, r) ==
    /\ pc[t] = "claim" /\ r \in Linked /\ Claimable(r)
    /\ status' = [status EXCEPT ![r] = "CLAIMING"]
    /\ seq' = [seq EXCEPT ![r] = @ + 1]
    /\ opens' = opens \cup {[row |-> r, n |-> seq[r] + 1]}
    /\ tgt' = [tgt EXCEPT ![t] = r]
    /\ Go(t, "fill")
    /\ UNCHANGED <<chunks, gen, handler, issued, hd, out, wcell, rgen>>

\* CLAIM-ROW found no FREE row and links a chunk of them. The search's
\* finding may be stale by the link, so a chunk may be linked at any point
\* of the search; the search then goes on over the longer chain.
Grow(t) ==
    /\ pc[t] = "claim" /\ chunks < Chunks
    /\ chunks' = chunks + 1
    /\ UNCHANGED <<status, gen, handler, seq, opens, issued, task>>

\* The bound: no row is left to claim and no chunk to link. Stands for a
\* search that goes on into chunks the bound leaves out.
Spent(t) ==
    /\ pc[t] = "claim" /\ chunks = Chunks
    /\ \A r \in Rows : ~Claimable(r)
    /\ Go(t, "idle")
    /\ UNCHANGED <<rows, tgt, hd, out, wcell, rgen>>

\* DEVICE stores the operations, then LIVE, and returns the handle.
Fill(t) ==
    LET r == tgt[t] IN
    /\ pc[t] = "fill"
    /\ status' = [status EXCEPT ![r] = "LIVE"]
    /\ handler' = [handler EXCEPT ![r] = seq[r]]
    /\ issued' = issued \cup {[row |-> r, gen |-> gen[r], n |-> seq[r]]}
    /\ tgt' = [tgt EXCEPT ![t] = Terminal]
    /\ Go(t, "idle")
    /\ UNCHANGED <<chunks, gen, seq, opens, hd, out, wcell, rgen>>

-----------------------------------------------------------------------------
\* CLOSE: ROW, CLAIM-CLOSE, then RETIRE-ROW. A handle ROW rejects is
\* E-GENIO-STATE with nothing changed.

Close(t, h) ==
    /\ pc[t] = "idle" /\ h \in issued /\ OPEN(h)
    /\ hd' = [hd EXCEPT ![t] = h]
    /\ Go(t, "cas")
    /\ UNCHANGED <<rows, tgt, out, wcell, rgen>>

\* CLAIM-CLOSE's atomic-cas of LIVE to CLOSING, which has no generation; a
\* lost one is E-GENIO-STATE.
CloseCas(t) ==
    LET r == hd[t].row IN
    /\ pc[t] = "cas"
    /\ hd' = [hd EXCEPT ![t] = NoHandle]
    /\ IF status[r] = "LIVE"
       THEN /\ status' = [status EXCEPT ![r] = "CLOSING"]
            /\ opens' = {o \in opens : o.row # r}
            /\ tgt' = [tgt EXCEPT ![t] = r]
            /\ Go(t, "bump")
       ELSE /\ Go(t, "idle")
            /\ UNCHANGED <<status, opens, tgt>>
    /\ UNCHANGED <<chunks, gen, handler, seq, issued, out, wcell, rgen>>

\* RETIRE-ROW: the closing task's cells cleared when OUT-CELL names the row,
\* then the generation's store.
Bump(t) ==
    LET r == tgt[t] IN
    /\ pc[t] = "bump"
    /\ gen' = [gen EXCEPT ![r] = @ + 1]
    /\ IF out[t] = r
       THEN /\ out' = [out EXCEPT ![t] = Terminal]
            /\ wcell' = [wcell EXCEPT ![t] = None]
       ELSE UNCHANGED <<out, wcell>>
    /\ Go(t, "free")
    /\ UNCHANGED <<chunks, status, handler, seq, opens, issued, tgt, hd, rgen>>

\* RETIRE-ROW's last store, FREE.
Release(t) ==
    LET r == tgt[t] IN
    /\ pc[t] = "free"
    /\ status' = [status EXCEPT ![r] = "FREE"]
    /\ tgt' = [tgt EXCEPT ![t] = Terminal]
    /\ Go(t, "idle")
    /\ UNCHANGED <<chunks, gen, handler, seq, opens, issued, hd, out, wcell,
                   rgen>>

-----------------------------------------------------------------------------
\* OUTPUT! and RESTORE-OUT, and the output funnel.

\* OUTPUT!'s ROW passes the handle.
Route(t, h) ==
    /\ pc[t] = "idle" /\ h \in issued /\ OPEN(h)
    /\ hd' = [hd EXCEPT ![t] = h]
    /\ Go(t, "route")
    /\ UNCHANGED <<rows, tgt, out, wcell, rgen>>

\* OUTPUT! stores the row's write handler in WRITE-CELL and the row in
\* OUT-CELL.
RouteStore(t) ==
    LET r == hd[t].row IN
    /\ pc[t] = "route"
    /\ out' = [out EXCEPT ![t] = r]
    /\ wcell' = [wcell EXCEPT ![t] = handler[r]]
    /\ rgen' = [rgen EXCEPT ![t] = hd[t].gen]
    /\ hd' = [hd EXCEPT ![t] = NoHandle]
    /\ Go(t, "idle")
    /\ UNCHANGED <<rows, tgt>>

\* OUTPUT! of the terminal, or RESTORE-OUT of a handle OPEN? rejects.
RouteTerminal(t) ==
    /\ pc[t] = "idle"
    /\ out' = [out EXCEPT ![t] = Terminal]
    /\ wcell' = [wcell EXCEPT ![t] = None]
    /\ rgen' = [rgen EXCEPT ![t] = 0]
    /\ UNCHANGED <<rows, pc, tgt, hd>>

\* `type` or `emit` with a device routed: the funnel calls WRITE-CELL.
Write(t) ==
    /\ pc[t] = "idle" /\ out[t] # Terminal
    /\ Go(t, "write")
    /\ UNCHANGED <<rows, tgt, hd, out, wcell, rgen>>

WriteEnd(t) ==
    /\ pc[t] = "write"
    /\ Go(t, "idle")
    /\ UNCHANGED <<rows, tgt, hd, out, wcell, rgen>>

Next ==
    \E t \in Tasks :
        \/ Open(t) \/ Grow(t) \/ Spent(t) \/ Fill(t)
        \/ CloseCas(t) \/ Bump(t) \/ Release(t)
        \/ RouteStore(t) \/ RouteTerminal(t) \/ Write(t) \/ WriteEnd(t)
        \/ \E r \in Rows : Claim(t, r)
        \/ \E h \in issued : Close(t, h) \/ Route(t, h)

Spec == Init /\ [][Next]_vars

\* The tasks are alike: a state and its tasks swapped are checked once.
TaskPerms == Permutations(Tasks)

-----------------------------------------------------------------------------
\* Properties

\* A CLAIMING or LIVE row belongs to one open, and no other row to any.
OneOpen ==
    \A r \in Rows :
        Cardinality({o \in opens : o.row = r})
            = IF status[r] \in {"CLAIMING", "LIVE"} THEN 1 ELSE 0

\* A handle OPEN? passes names the open that holds its row: the row is LIVE
\* in the handle's generation only while the claim that made it is open.
OpenNamesOpen ==
    \A h \in issued : OPEN(h) => [row |-> h.row, n |-> h.n] \in opens

\* A task with a device routed holds a write handler: the funnel needs no
\* fallback for an OUT-CELL without one.
RoutedHasHandler ==
    \A t \in Tasks : out[t] # Terminal => wcell[t] # None

\* Rows are only ever added, and a chunk's rows are FREE and unclaimed until
\* it is linked.
RowsAdded == [][chunks' >= chunks]_vars

UnlinkedFree ==
    \A r \in Rows \ Linked : status[r] = "FREE" /\ seq[r] = 0

\* A write calls only a LIVE row's handler, the one its open stored, in the
\* generation the task routed to. Another task's CLOSE of the routed device
\* breaks it: RETIRE-ROW clears only the closing task's cells and the funnel
\* has no generation. Not in GenioRows.cfg until that is fixed.
WriteLive ==
    \A t \in Tasks :
        pc[t] = "write" =>
            LET r == out[t] IN
            /\ status[r] = "LIVE"
            /\ gen[r] = rgen[t]
            /\ [row |-> r, n |-> wcell[t]] \in opens
=============================================================================
