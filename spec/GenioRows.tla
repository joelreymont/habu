----------------------------- MODULE GenioRows -----------------------------
\* GENIO's device rows (src/lib/genio-core.f) as tasks open, route, write to
\* and close devices, with the rows in grow-only chunks and no device count.
\* A row moves FREE -> CLAIMING when CLAIM-ROW pops it off the free stack
\* or, with the stack empty, takes the next row never claimed, CLAIMING ->
\* LIVE when DEVICE has filled it, LIVE -> CLOSING by CLAIM-CLOSE's
\* atomic-cas, and CLOSING -> FREE by RETIRE-ROW, which clears the closing
\* task's routing cells when its OUT-CELL names the row, adds one to the
\* row's generation and pushes the row. A row whose next generation would
\* reach GenMod, the 2^32 generations a handle holds, RETIRE-ROW never
\* pushes, leaving it RETIRED, so no two fills of a row share a generation
\* modulo GenMod. A handle is a row and its fill's generation modulo GenMod;
\* OPEN? holds while the row is LIVE in that generation. A fresh take links
\* the chunk holding its row when none does, chunk c holding ChunkRows *
\* 2^(c-1); rows never move and chunks are never unlinked.
\*
\* The stack's head is its top row (0: empty) and a count modulo TagMod, the
\* code's 2^32, that every pop and push adds one to. A pop reads the head,
\* then the top row's next, then atomic-cas's the head to that next; a push
\* reads the head and stores its top as the row's next, then atomic-cas's
\* the head to the row; a lost atomic-cas starts again from the head.
\*
\* Each step below is one atomic step of an interleaving. The code stores
\* only LIVE and CLOSING: CLAIMING, FREE and RETIRED are the model's alone,
\* and a row the code released keeps CLOSING, which no reader tells from
\* them, since every read compares with LIVE. A row's status is stored by
\* atomic-cas or atomic!, which release, and read by atomic@, which
\* acquires; DEVICE's fill is plain stores, which its store of LIVE
\* releases, so a fill is one step with the status store after it, and
\* RETIRE-ROW's store of the generation is plain, released by its push's
\* atomic-cas. A pop's win is one step, and so are a fresh take's chunk
\* link and its atomic-cas of the next row never claimed: a lost atomic-cas
\* changes nothing, and a won one makes the row the task's alone. A
\* push's store of next is plain, released by its atomic-cas. OPEN? reads
\* the status, then the generation: a row's generation only grows, so a row
\* LIVE for a later fill never reads back the handle's, and the two reads
\* are one step. A chunk's rows are FREE before the store that links it. A
\* task's OUT-CELL and WRITE-CELL are its own and only its own code reads
\* them, so OUTPUT!'s two stores are one step, and RETIRE-ROW's clearing of
\* them is one step with its push. CLOSE checks its handle (ROW)
\* and then claims the row by atomic-cas of LIVE, and OUTPUT! checks its
\* handle and then reads the row's write handler: each is two steps. A
\* device's own operations, input routing, BUSY-CELL and the terminal's fd 1
\* are left out.
EXTENDS Naturals, FiniteSets, TLC

\* Tasks: the tasks. ChunkRows: the rows the first chunk links; each chunk
\* links twice the rows of the one before. Chunks: the chunks that may be
\* linked. Gens: the claims of all rows. GenMod: the generations a handle
\* tells apart, the code's 2^32. A generation is only compared for
\* equality, so two tasks' opens, each closed and claimed again, is every
\* race a handle has with its row; Gens > GenMod lets a row's claims pass
\* GenMod. A pop overtaken by a pop and a push of the row it read needs that
\* row released twice and not retired: GenMod 3 or more. TagMod: the counts
\* the stack's head tells apart, the code's 2^32; above twice Gens, the most
\* pops and pushes, it never wraps within one pop, as 2^32 pops and pushes
\* never run within one.
CONSTANTS Tasks, ChunkRows, Chunks, Gens, GenMod, TagMod

MaxRow == ChunkRows * (2^Chunks - 1)
Rows == 1..MaxRow
Terminal == 0
None == 0
NoHandle == [row |-> Terminal, gen |-> 0, n |-> 0]
Empty == [top |-> 0, cnt |-> 0]
Heads == [top : 0..MaxRow, cnt : 0..(TagMod - 1)]

\* Each task's place: idle in its own code; claim before a pop reads the
\* head, below before it reads the top's next, take before its atomic-cas,
\* fresh before the take of the next row never claimed; fill while DEVICE
\* fills the row it claimed; cas between CLOSE's ROW and CLAIM-CLOSE; free
\* in RETIRE-ROW; push before a push reads the head, pushcas before its
\* atomic-cas; route between OUTPUT!'s ROW and its stores; write while the
\* output funnel calls WRITE-CELL.
Places == {"idle", "claim", "below", "take", "fresh", "fill", "cas", "free",
           "push", "pushcas", "route", "write"}

\* chunks: the chunks linked. claims: the claims of all rows so far.
\* status, gen: each row's status and generation.
\* handler: the open whose fill stored the row's write handler, 0 before
\* any. seq: the claims of each row. opens: the opens not yet closed, each a
\* row and the number of its claim. issued: the handles DEVICE returned,
\* each a row, a generation and the claim it came from; any task may hold
\* any of them. head: the free stack's head. next: each row's next, the row
\* below it on the stack. unused: the first row never claimed.
\* pc, tgt, hd: each task's place, the row it claims, retires or pushes,
\* and the handle its CLOSE or OUTPUT! checked. out, wcell: its OUT-CELL (a
\* row, 0 the terminal) and WRITE-CELL (the claim whose handler it holds,
\* None for 0). rgen: the generation of the handle it routed to. seen,
\* below: the head its pop or push read, and the next its pop read, Empty
\* and 0 outside them.
VARIABLES chunks, claims, status, gen, handler, seq, opens, issued,
          head, next, unused,
          pc, tgt, hd, out, wcell, rgen, seen, below

rows == <<chunks, claims, status, gen, handler, seq, opens, issued,
          head, next, unused>>
task == <<pc, tgt, hd, out, wcell, rgen, seen, below>>
vars == <<rows, task>>

Linked == 1..(ChunkRows * (2^chunks - 1))

TypeOK ==
    /\ chunks \in 1..Chunks
    /\ claims \in 0..Gens
    /\ status \in [Rows -> {"FREE", "CLAIMING", "LIVE", "CLOSING", "RETIRED"}]
    /\ gen \in [Rows -> 0..Gens]
    /\ handler \in [Rows -> 0..Gens]
    /\ seq \in [Rows -> 0..Gens]
    /\ opens \subseteq [row : Rows, n : 1..Gens]
    /\ issued \subseteq [row : Rows, gen : 0..(GenMod - 1), n : 1..Gens]
    /\ head \in Heads
    /\ next \in [Rows -> 0..MaxRow]
    /\ unused \in 1..(MaxRow + 1)
    /\ pc \in [Tasks -> Places]
    /\ tgt \in [Tasks -> Rows \cup {Terminal}]
    /\ out \in [Tasks -> Rows \cup {Terminal}]
    /\ hd \in [Tasks -> [row : Rows \cup {Terminal}, gen : Nat, n : 0..Gens]]
    /\ wcell \in [Tasks -> 0..Gens]
    /\ rgen \in [Tasks -> Nat]
    /\ seen \in [Tasks -> Heads]
    /\ below \in [Tasks -> 0..MaxRow]

Init ==
    /\ chunks = 1
    /\ claims = 0
    /\ status = [r \in Rows |-> "FREE"]
    /\ gen = [r \in Rows |-> 0]
    /\ handler = [r \in Rows |-> 0]
    /\ seq = [r \in Rows |-> 0]
    /\ opens = {}
    /\ issued = {}
    /\ head = Empty
    /\ next = [r \in Rows |-> 0]
    /\ unused = 1
    /\ pc = [t \in Tasks |-> "idle"]
    /\ tgt = [t \in Tasks |-> Terminal]
    /\ hd = [t \in Tasks |-> NoHandle]
    /\ out = [t \in Tasks |-> Terminal]
    /\ wcell = [t \in Tasks |-> None]
    /\ rgen = [t \in Tasks |-> 0]
    /\ seen = [t \in Tasks |-> Empty]
    /\ below = [t \in Tasks |-> 0]

Go(t, p) == pc' = [pc EXCEPT ![t] = p]

OPEN(h) == status[h.row] = "LIVE" /\ gen[h.row] % GenMod = h.gen

\* The head with top r, its count one more.
Bump(r) == [top |-> r, cnt |-> (head.cnt + 1) % TagMod]

\* CLAIM-ROW's claim of row r: CLAIMING, a new open, then the fill.
Claimed(t, r) ==
    /\ status' = [status EXCEPT ![r] = "CLAIMING"]
    /\ claims' = claims + 1
    /\ seq' = [seq EXCEPT ![r] = @ + 1]
    /\ opens' = opens \cup {[row |-> r, n |-> seq[r] + 1]}
    /\ tgt' = [tgt EXCEPT ![t] = r]
    /\ Go(t, "fill")

-----------------------------------------------------------------------------
\* DEVICE: CLAIM-ROW, then the fill.

Open(t) ==
    /\ pc[t] = "idle"
    /\ Go(t, "claim")
    /\ UNCHANGED <<rows, tgt, hd, out, wcell, rgen, seen, below>>

\* The pop reads the head; an empty one sends CLAIM-ROW to a fresh take.
ReadHead(t) ==
    /\ pc[t] = "claim"
    /\ IF head.top = 0
       THEN /\ Go(t, "fresh")
            /\ UNCHANGED seen
       ELSE /\ seen' = [seen EXCEPT ![t] = head]
            /\ Go(t, "below")
    /\ UNCHANGED <<rows, tgt, hd, out, wcell, rgen, below>>

ReadNext(t) ==
    /\ pc[t] = "below"
    /\ below' = [below EXCEPT ![t] = next[seen[t].top]]
    /\ Go(t, "take")
    /\ UNCHANGED <<rows, tgt, hd, out, wcell, rgen, seen>>

\* The pop's atomic-cas of the head it read to the next it read; a lost
\* one reads the head again.
Take(t) ==
    /\ pc[t] = "take" /\ claims < Gens
    /\ IF head = seen[t]
       THEN /\ head' = Bump(below[t])
            /\ Claimed(t, seen[t].top)
       ELSE /\ Go(t, "claim")
            /\ UNCHANGED <<head, status, claims, seq, opens, tgt>>
    /\ seen' = [seen EXCEPT ![t] = Empty]
    /\ below' = [below EXCEPT ![t] = 0]
    /\ UNCHANGED <<chunks, gen, handler, issued, next, unused,
                   hd, out, wcell, rgen>>

\* The atomic-cas that takes the first row never claimed, its chunk linked
\* first when none is.
Fresh(t) ==
    /\ pc[t] = "fresh" /\ claims < Gens /\ unused <= MaxRow
    /\ unused' = unused + 1
    /\ chunks' = IF unused \in Linked THEN chunks ELSE chunks + 1
    /\ Claimed(t, unused)
    /\ UNCHANGED <<gen, handler, issued, head, next,
                   hd, out, wcell, rgen, seen, below>>

\* The bound: no claim is left, or no row to take fresh. Stands for a claim
\* that goes on into claims and rows the bound leaves out.
Spent(t) ==
    /\ \/ pc[t] \in {"claim", "below", "take", "fresh"} /\ claims = Gens
       \/ pc[t] = "fresh" /\ unused > MaxRow
    /\ Go(t, "idle")
    /\ seen' = [seen EXCEPT ![t] = Empty]
    /\ below' = [below EXCEPT ![t] = 0]
    /\ UNCHANGED <<rows, tgt, hd, out, wcell, rgen>>

\* DEVICE stores the operations, then LIVE, and returns the handle, which
\* holds the row's generation modulo GenMod.
Fill(t) ==
    LET r == tgt[t] IN
    /\ pc[t] = "fill"
    /\ status' = [status EXCEPT ![r] = "LIVE"]
    /\ handler' = [handler EXCEPT ![r] = seq[r]]
    /\ issued' = issued \cup {[row |-> r, gen |-> gen[r] % GenMod, n |-> seq[r]]}
    /\ tgt' = [tgt EXCEPT ![t] = Terminal]
    /\ Go(t, "idle")
    /\ UNCHANGED <<chunks, claims, gen, seq, opens, head, next, unused,
                   hd, out, wcell, rgen, seen, below>>

-----------------------------------------------------------------------------
\* CLOSE: ROW, CLAIM-CLOSE, then RETIRE-ROW. A handle ROW rejects is
\* E-GENIO-STATE with nothing changed.

Close(t, h) ==
    /\ pc[t] = "idle" /\ h \in issued /\ OPEN(h)
    /\ hd' = [hd EXCEPT ![t] = h]
    /\ Go(t, "cas")
    /\ UNCHANGED <<rows, tgt, out, wcell, rgen, seen, below>>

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
            /\ Go(t, "free")
       ELSE /\ Go(t, "idle")
            /\ UNCHANGED <<status, opens, tgt>>
    /\ UNCHANGED <<chunks, claims, gen, handler, seq, issued, head, next,
                   unused, out, wcell, rgen, seen, below>>

\* RETIRE-ROW: the closing task's cells cleared when OUT-CELL names the row,
\* the next generation and FREE, then the push; or RETIRED, never pushed,
\* when the next generation would reach GenMod.
Release(t) ==
    LET r == tgt[t] IN
    /\ pc[t] = "free"
    /\ IF out[t] = r
       THEN /\ out' = [out EXCEPT ![t] = Terminal]
            /\ wcell' = [wcell EXCEPT ![t] = None]
       ELSE UNCHANGED <<out, wcell>>
    /\ IF gen[r] + 1 = GenMod
       THEN /\ status' = [status EXCEPT ![r] = "RETIRED"]
            /\ tgt' = [tgt EXCEPT ![t] = Terminal]
            /\ Go(t, "idle")
            /\ UNCHANGED gen
       ELSE /\ status' = [status EXCEPT ![r] = "FREE"]
            /\ gen' = [gen EXCEPT ![r] = @ + 1]
            /\ Go(t, "push")
            /\ UNCHANGED tgt
    /\ UNCHANGED <<chunks, claims, handler, seq, opens, issued, head, next,
                   unused, hd, rgen, seen, below>>

\* The push reads the head and stores its top as the row's next.
PushNext(t) ==
    LET r == tgt[t] IN
    /\ pc[t] = "push"
    /\ seen' = [seen EXCEPT ![t] = head]
    /\ next' = [next EXCEPT ![r] = head.top]
    /\ Go(t, "pushcas")
    /\ UNCHANGED <<chunks, claims, status, gen, handler, seq, opens, issued,
                   head, unused, tgt, hd, out, wcell, rgen, below>>

\* The push's atomic-cas of the head it read to the row; a lost one reads
\* the head again.
PushCas(t) ==
    /\ pc[t] = "pushcas"
    /\ IF head = seen[t]
       THEN /\ head' = Bump(tgt[t])
            /\ tgt' = [tgt EXCEPT ![t] = Terminal]
            /\ Go(t, "idle")
       ELSE /\ Go(t, "push")
            /\ UNCHANGED <<head, tgt>>
    /\ seen' = [seen EXCEPT ![t] = Empty]
    /\ UNCHANGED <<chunks, claims, status, gen, handler, seq, opens, issued,
                   next, unused, hd, out, wcell, rgen, below>>

-----------------------------------------------------------------------------
\* OUTPUT! and RESTORE-OUT, and the output funnel.

\* OUTPUT!'s ROW passes the handle.
Route(t, h) ==
    /\ pc[t] = "idle" /\ h \in issued /\ OPEN(h)
    /\ hd' = [hd EXCEPT ![t] = h]
    /\ Go(t, "route")
    /\ UNCHANGED <<rows, tgt, out, wcell, rgen, seen, below>>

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
    /\ UNCHANGED <<rows, tgt, seen, below>>

\* OUTPUT! of the terminal, or RESTORE-OUT of a handle OPEN? rejects.
RouteTerminal(t) ==
    /\ pc[t] = "idle"
    /\ out' = [out EXCEPT ![t] = Terminal]
    /\ wcell' = [wcell EXCEPT ![t] = None]
    /\ rgen' = [rgen EXCEPT ![t] = 0]
    /\ UNCHANGED <<rows, pc, tgt, hd, seen, below>>

\* `type` or `emit` with a device routed: the funnel calls WRITE-CELL.
Write(t) ==
    /\ pc[t] = "idle" /\ out[t] # Terminal
    /\ Go(t, "write")
    /\ UNCHANGED <<rows, tgt, hd, out, wcell, rgen, seen, below>>

WriteEnd(t) ==
    /\ pc[t] = "write"
    /\ Go(t, "idle")
    /\ UNCHANGED <<rows, tgt, hd, out, wcell, rgen, seen, below>>

Next ==
    \E t \in Tasks :
        \/ Open(t) \/ ReadHead(t) \/ ReadNext(t) \/ Take(t) \/ Fresh(t)
        \/ Spent(t) \/ Fill(t)
        \/ CloseCas(t) \/ Release(t) \/ PushNext(t) \/ PushCas(t)
        \/ RouteStore(t) \/ RouteTerminal(t) \/ Write(t) \/ WriteEnd(t)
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

\* The rows on the stack, from the head down through next; k bounds a
\* cycle's walk.
RECURSIVE Chain(_, _)
Chain(r, k) == IF r = 0 \/ k = 0 THEN {} ELSE {r} \cup Chain(next[r], k - 1)

OnStack == Chain(head.top, MaxRow)

\* No row on the stack is claimed or open.
StackFree ==
    \A r \in OnStack : status[r] \notin {"CLAIMING", "LIVE"}

\* Every row taken that no open, close or retirement holds is on the stack
\* or in a release that has not pushed it: no FREE row is passed over.
FreeKept ==
    \A r \in 1..(unused - 1) :
        status[r] = "FREE" =>
            \/ r \in OnStack
            \/ \E t \in Tasks : pc[t] \in {"push", "pushcas"} /\ tgt[t] = r

\* A write calls only a LIVE row's handler, the one its open stored, in the
\* generation the task routed to. Another task's CLOSE of the routed device
\* breaks it: RETIRE-ROW clears only the closing task's cells and the funnel
\* has no generation. Not in GenioRows.cfg until that is fixed.
WriteLive ==
    \A t \in Tasks :
        pc[t] = "write" =>
            LET r == out[t] IN
            /\ status[r] = "LIVE"
            /\ gen[r] % GenMod = rgen[t]
            /\ [row |-> r, n |-> wcell[t]] \in opens
=============================================================================
