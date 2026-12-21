------------------------------- MODULE PgCancel -------------------------------
\* A PG connection entry's cancel cell (CONN-CANCEL, src/lib/pg.f): the
\* record its owner makes at connect, holding the PGcancelConn any task's
\* CANCEL takes to dispatch through and gives back. The cell holds 0, rec, or
\* rec|BUSY while a task dispatches through rec. The owner makes the record
\* into the cell once connected, and at the close, once its statement has
\* left flight (VACATE-CONN), empties the cell and frees what it took, unless
\* it was BUSY: then the dispatcher frees it, when its give-back finds the
\* cell changed. A dispatcher names the entry by a handle, then takes,
\* so the entry may close and reopen for the owner's next connect in between;
\* a take then finds the next connect's record, or none.
\*
\* Each connect's record (cancel-rec) carries a holder, freed with it. While
\* it holds the record, a CANCEL stores its name in the record's holder, and
\* stores 0 there before it gives the record back; only the task holding the
\* record BUSY writes its holder, so a CANCEL holding an earlier connect's
\* record writes that record alone. The owner's move of the exchange out of
\* flight (MOVE-EXCHANGE: the last result read, a send libpq rejected, the
\* connection's close) reads the cell, then the holder of the record the
\* cell holds, and posts a hint to the task it names (WAKE-CANCELLER), which
\* wakes the park; the close's move comes before its drop empties the cell.
\* The park also ends at its own time, which no step is bound to take.
\*
\* The entry, in the CONNS pool, is free, held by the owner, open with
\* generation gen, or closed by a retire whose use has not ended. Each POOL
\* word is one atomic step of the entry's state, with the meaning Pool.tla
\* proves: CLAIM-CONN-SLOT's POOL:CLAIM, CONNECT-START's POOL:OPEN,
\* RETIRE-CONN-SLOT's POOL:RETIRE, its hit's VACATE-CONN with END-USE's
\* release, since PG's retire is the entry's only use, and
\* RELEASE-CONN-SLOT's POOL:RELEASE for a connect that failed before its
\* PGconn. NAMED-SLOT's lookup is POOL:FIND's one load. GEN-MAX is far past
\* the generations the connects reach, so the entry is never spent.
\*
\* Each other step is one atomic@, atomic-cas or atomic! of the cancel cell,
\* a holder or the exchange, one TASK:WAKE or TASK:WAIT-UNTIL, or one call on
\* an object no other task reaches; a failed atomic-cas is a step that
\* changes only the task's place. CONN-CANCEL is read with atomic@ and
\* written with atomic-cas or atomic!, a holder is read with atomic@ and
\* written with atomic!, CONN-EXCHANGE is stored with atomic!, and POOL
\* reads and writes the entry's state with atomic@, atomic-add and
\* atomic-cas, all sequentially consistent with each other on arm64 and
\* x86-64, as BlockHeap.tla's and Pool.tla's headers show. CANCEL-MAKE's
\* record comes zeroed from the heap, so its holder is 0, and it stores the
\* PGcancelConn in it before the atomic! that publishes it, and a take's
\* atomic-cas acquires it. A hint is TASK:WAKE's, which a WAIT-UNTIL takes,
\* whoever posted it. The park holds at most one hint (TaskPark.tla): a post
\* while it holds one changes nothing, and a wait that takes the hint clears
\* it. TaskPark's take and clear are one step here: a hint that comes between
\* them, which the code drops, is the same hint coming just before the take,
\* since the CANCEL reads its statement only after the clear. A WAKE's CAS
\* and its post are one step too: while the post is in flight a WAIT-UNTIL
\* blocks and another WAKE changes nothing, as after it, and the waker goes
\* on to post (TaskPark's Spec).
\*
\* Object k is connect k's record with its PGcancelConn, which CANCEL-MAKE
\* makes and CANCEL-FREE frees together. Addresses are what the cell
\* compares: a record freed may be made again at its address, so a take that
\* read the old record may win its atomic-cas on the new one. The model tags
\* each cell value with the object it stands for (k), which no atomic-cas
\* compares.
\*
\* CANCEL-PENDING makes, dispatches and finishes a PGcancelConn of its own
\* that never enters the cell, so it is left out. So is the PGconn, which
\* only the owner touches, and the owner's own CANCEL, which waits on its
\* socket rather than for a hint. CONN-ARMED is left out: SAME-PENDING? is
\* one step, as the count, read last and raised before a send's move to
\* pending, makes its three reads.
EXTENDS Naturals

\* Dispatchers: tasks calling CANCEL; Calls: CANCELs each makes, each on a
\* handle of any generation the entry's opens reach; Connects: the owner's
\* connects on the entry, object k being connect k's; Addrs: the addresses
\* records are allocated at; Sends: the statements each connect sends;
\* HolderInEntry: the holder is kept in the entry, one for all its connects,
\* stored by a plain atomic! of the name and cleared by an atomic-cas of the
\* name to 0, as ada6c010's CANCELLER-NAME and CANCELLER-CLEAR did, else in
\* each connect's record. The hint reads the cell first either way.
CONSTANTS Dispatchers, Calls, Connects, Addrs, Sends, HolderInEntry

Objs == 1..Connects
Empty == [a |-> 0, busy |-> FALSE, k |-> 0]
Cells == {Empty} \cup [a : 1..Addrs, busy : BOOLEAN, k : Objs]
\* What the code's cell holds.
Bits(c) == <<c.a, c.busy>>
\* The generations the entry's handles hold.
Gens == {2 * k - 1 : k \in Objs}
\* A holder's values: no task, or a dispatcher.
Names == {0} \cup Dispatchers
\* Where holders are kept: each record, or the entry, which 0 stands for.
Holds == IF HolderInEntry THEN {0} ELSE Objs
\* Where the holder of the record cell value c stands for is kept.
Rec(c) == IF HolderInEntry THEN 0 ELSE c.k

\* cell: the entry's cancel cell. at: the object live at each address, 0 for
\* none. fin: the finishes of each object. made: the objects made. est,
\* gen: the entry's POOL state and generation, odd while open. hold: each
\* record's holder. flight: the open connection's statement is in flight.
\* hint: the hint each dispatcher's park holds, 0 or 1. opc: the owner's
\* place; conn: its
\* connect; sent: the statements that connect sent; oread, ogot: what its
\* CANCEL-CLEAR read and took; ocell, oname: the cell and the holder its
\* WAKE-CANCELLER read. dpc: each dispatcher's place; dk: the generation its
\* handle names; dread, dheld: what its CANCEL-TRY read and took; calls: its
\* CANCELs left.
VARIABLES cell, at, fin, made, est, gen, hold, flight, hint,
          opc, conn, sent, oread, ogot, ocell, oname,
          dpc, dk, dread, dheld, calls
vars == <<cell, at, fin, made, est, gen, hold, flight, hint,
          opc, conn, sent, oread, ogot, ocell, oname,
          dpc, dk, dread, dheld, calls>>

Init ==
    /\ cell = Empty
    /\ at = [a \in 1..Addrs |-> 0]
    /\ fin = [k \in Objs |-> 0]
    /\ made = {}
    /\ est = "free"
    /\ gen = 0
    /\ hold = [r \in Holds |-> 0]
    /\ flight = FALSE
    /\ hint = [d \in Dispatchers |-> 0]
    /\ opc = "free"
    /\ conn = 1
    /\ sent = 0
    /\ oread = Bits(Empty)
    /\ ogot = Empty
    /\ ocell = Empty
    /\ oname = 0
    /\ dpc = [d \in Dispatchers |-> "idle"]
    /\ dk = [d \in Dispatchers |-> 1]
    /\ dread = [d \in Dispatchers |-> Bits(Empty)]
    /\ dheld = [d \in Dispatchers |-> Empty]
    /\ calls = [d \in Dispatchers |-> Calls]

\* CANCEL-FREE of the record c holds: LIB-CANCEL-FINISH, then its delete.
Finish(c) ==
    /\ fin' = [fin EXCEPT ![c.k] = @ + 1]
    /\ at' = IF at[c.a] = c.k THEN [at EXCEPT ![c.a] = 0] ELSE at

DVars == <<dpc, dk, dread, dheld, calls>>
\* What the owner's steps but the exchange and hint steps leave alone.
WVars == <<hold, flight, hint, sent, ocell, oname>>

\* ---- The owner

\* CONNECT-START's CLAIM-CONN-SLOT, POOL:CLAIM.
Claim ==
    /\ opc = "free" /\ conn <= Connects /\ est = "free"
    /\ est' = "held"
    /\ opc' = "claimed"
    /\ UNCHANGED <<cell, at, fin, made, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars /\ UNCHANGED WVars

\* CONNECT-START's POOL:OPEN.
Open ==
    /\ opc = "claimed"
    /\ est' = "open"
    /\ gen' = gen + 1
    /\ opc' = "open"
    /\ sent' = 0
    /\ UNCHANGED <<cell, at, fin, made, conn, oread, ogot>>
    /\ UNCHANGED <<hold, flight, hint, ocell, oname>>
    /\ UNCHANGED DVars

\* A connect failing before its PGconn (STAGE's failure, or CONNECT-START's
\* NULL PGconn): RELEASE-CONN-SLOT's VACATE-CONN and POOL:RELEASE, with no
\* FINISH-SLOT.
Unstarted ==
    /\ opc = "claimed"
    /\ est' = "free"
    /\ opc' = "free"
    /\ conn' = conn + 1
    /\ UNCHANGED <<cell, at, fin, made, gen, oread, ogot>>
    /\ UNCHANGED DVars /\ UNCHANGED WVars

\* CANCEL-MAKE's atomic!, at an address no live record holds.
Make ==
    /\ opc = "open"
    /\ \E a \in 1..Addrs :
        /\ at[a] = 0
        /\ at' = [at EXCEPT ![a] = conn]
        /\ cell' = [a |-> a, busy |-> FALSE, k |-> conn]
    /\ made' = made \cup {conn}
    /\ opc' = "made"
    /\ UNCHANGED <<fin, est, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars /\ UNCHANGED WVars

\* CANCEL-MAKE's object that cannot complete, finished at once.
MakeBad ==
    /\ opc = "open"
    /\ fin' = [fin EXCEPT ![conn] = @ + 1]
    /\ made' = made \cup {conn}
    /\ opc' = "made"
    /\ UNCHANGED <<cell, at, est, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars /\ UNCHANGED WVars

\* MOVE-EXCHANGE's atomic! of a send's move to pending (ARM-QUERY,
\* PIPE-ARM): the statement enters flight, so it hints nobody.
Send ==
    /\ opc = "made" /\ ~flight /\ sent < Sends
    /\ flight' = TRUE
    /\ sent' = sent + 1
    /\ UNCHANGED <<cell, at, fin, made, est, gen, opc, conn, oread, ogot>>
    /\ UNCHANGED <<hold, hint, ocell, oname>>
    /\ UNCHANGED DVars

\* MOVE-EXCHANGE's atomic! of a move out of flight: the last result read
\* (QUERY-DONE, the pipeline's done) or a send libpq rejected (SEND-FAILED).
Out ==
    /\ opc = "made" /\ flight
    /\ flight' = FALSE
    /\ opc' = "hintCell"
    /\ UNCHANGED <<cell, at, fin, made, est, gen, conn, oread, ogot>>
    /\ UNCHANGED <<hold, hint, sent, ocell, oname>>
    /\ UNCHANGED DVars

\* Where the owner goes once WAKE-CANCELLER is done: back to the connection,
\* or on to the close's CANCEL-DROP.
AfterHint == IF est = "closed" THEN "clearRead" ELSE "made"

\* WAKE-CANCELLER's atomic@ of the cell; 0 ends it.
HintCell ==
    /\ opc = "hintCell"
    /\ ocell' = cell
    /\ opc' = IF cell = Empty THEN AfterHint ELSE "hintHold"
    /\ UNCHANGED <<cell, at, fin, made, est, gen, conn, oread, ogot>>
    /\ UNCHANGED <<hold, flight, hint, sent, oname>>
    /\ UNCHANGED DVars

\* WAKE-CANCELLER's atomic@ of the holder of the record the cell held.
HintHold ==
    /\ opc = "hintHold"
    /\ oname' = hold[Rec(ocell)]
    /\ opc' = "hintPost"
    /\ UNCHANGED <<cell, at, fin, made, est, gen, conn, oread, ogot>>
    /\ UNCHANGED <<hold, flight, hint, sent, ocell>>
    /\ UNCHANGED DVars

\* WAKE-CANCELLER's TASK:WAKE of the task read, none for 0.
HintPost ==
    /\ opc = "hintPost"
    /\ hint' = IF oname = 0 THEN hint ELSE [hint EXCEPT ![oname] = 1]
    /\ opc' = AfterHint
    /\ UNCHANGED <<cell, at, fin, made, est, gen, conn, oread, ogot>>
    /\ UNCHANGED <<hold, flight, sent, ocell, oname>>
    /\ UNCHANGED DVars

\* FINISH-SLOT: from CLOSE, ABANDON, a rejected or lost connect or
\* CANCEL-MAKE's NULL, before or after the make, a statement in flight or
\* not.
Close ==
    /\ opc \in {"open", "made"}
    /\ opc' = "retire"
    /\ UNCHANGED <<cell, at, fin, made, est, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars /\ UNCHANGED WVars

\* CANCEL-CLEAR's atomic@.
ClearRead ==
    /\ opc = "clearRead"
    /\ oread' = Bits(cell)
    /\ opc' = "clearCas"
    /\ UNCHANGED <<cell, at, fin, made, est, gen, conn, ogot>>
    /\ UNCHANGED DVars /\ UNCHANGED WVars

\* CANCEL-CLEAR's atomic-cas to 0, retried by CANCEL-DROP when it loses.
ClearCas ==
    /\ opc = "clearCas"
    /\ IF Bits(cell) = oread
       THEN /\ cell' = Empty
            /\ ogot' = cell
            /\ opc' = "drop"
       ELSE /\ opc' = "clearRead"
            /\ UNCHANGED <<cell, ogot>>
    /\ UNCHANGED <<at, fin, made, est, gen, conn, oread>>
    /\ UNCHANGED DVars /\ UNCHANGED WVars

\* CANCEL-DROP's CANCEL-FREE of what it took, unless 0 or BUSY.
Drop ==
    /\ opc = "drop"
    /\ IF ogot = Empty \/ ogot.busy
       THEN UNCHANGED <<fin, at>>
       ELSE Finish(ogot)
    /\ opc' = "release"
    /\ UNCHANGED <<cell, made, est, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars /\ UNCHANGED WVars

\* FINISH-SLOT's RETIRE-CONN-SLOT, POOL:RETIRE: the entry closes and its
\* generation turns even.
Retire ==
    /\ opc = "retire"
    /\ est' = "closed"
    /\ gen' = gen + 1
    /\ opc' = "vacate"
    /\ UNCHANGED <<cell, at, fin, made, conn, oread, ogot>>
    /\ UNCHANGED DVars /\ UNCHANGED WVars

\* The retire's hit, VACATE-CONN's MOVE-EXCHANGE close: its atomic! takes a
\* statement in flight out of it, which hints as Out does; then its
\* CANCEL-DROP.
Vacate ==
    /\ opc = "vacate"
    /\ flight' = FALSE
    /\ opc' = IF flight THEN "hintCell" ELSE "clearRead"
    /\ UNCHANGED <<cell, at, fin, made, est, gen, conn, oread, ogot>>
    /\ UNCHANGED <<hold, hint, sent, ocell, oname>>
    /\ UNCHANGED DVars

\* The hit's END-USE, the last, which releases the entry (POOL:END-USE).
Release ==
    /\ opc = "release"
    /\ est' = "free"
    /\ opc' = "free"
    /\ conn' = conn + 1
    /\ UNCHANGED <<cell, at, fin, made, gen, oread, ogot>>
    /\ UNCHANGED DVars /\ UNCHANGED WVars

\* ---- A dispatcher's CANCEL

OVars == <<made, est, gen, opc, conn, sent, oread, ogot, ocell, oname, flight>>

\* CANCEL on a handle of generation g. The task's own waits between
\* CANCELs may take any hint left, so none is kept.
Call(d) ==
    /\ dpc[d] = "idle" /\ calls[d] > 0
    /\ \E g \in Gens : dk' = [dk EXCEPT ![d] = g]
    /\ calls' = [calls EXCEPT ![d] = @ - 1]
    /\ dpc' = [dpc EXCEPT ![d] = "named"]
    /\ hint' = [hint EXCEPT ![d] = 0]
    /\ UNCHANGED <<cell, at, fin, dread, dheld, hold>>
    /\ UNCHANGED OVars

\* CANCEL's NAMED-SLOT, POOL:FIND through CONN-FOUND?: the entry while it
\* is open with the handle's generation, else NO-CONN, which ends the
\* CANCEL.
Named(d) ==
    /\ dpc[d] = "named"
    /\ dpc' = [dpc EXCEPT ![d] =
                  IF est = "open" /\ gen = dk[d] THEN "takeRead" ELSE "idle"]
    /\ UNCHANGED <<cell, at, fin, dk, dread, dheld, calls, hold, hint>>
    /\ UNCHANGED OVars

\* CANCEL-TRY's atomic@; 0 or BUSY makes it answer 0, which ends the
\* CANCEL.
TakeRead(d) ==
    /\ dpc[d] = "takeRead"
    /\ dread' = [dread EXCEPT ![d] = Bits(cell)]
    /\ dpc' = [dpc EXCEPT ![d] =
                  IF cell = Empty \/ cell.busy THEN "idle" ELSE "takeCas"]
    /\ UNCHANGED <<cell, at, fin, dk, dheld, calls, hold, hint>>
    /\ UNCHANGED OVars

\* CANCEL-TRY's atomic-cas to rec|BUSY, retried by CANCEL-TAKE when it
\* loses.
TakeCas(d) ==
    /\ dpc[d] = "takeCas"
    /\ IF Bits(cell) = dread[d]
       THEN /\ cell' = [cell EXCEPT !.busy = TRUE]
            /\ dheld' = [dheld EXCEPT ![d] = cell]
            /\ dpc' = [dpc EXCEPT ![d] = "holdStore"]
       ELSE /\ dpc' = [dpc EXCEPT ![d] = "takeRead"]
            /\ UNCHANGED <<cell, dheld>>
    /\ UNCHANGED <<at, fin, dk, dread, calls, hold, hint>>
    /\ UNCHANGED OVars

\* CANCEL's atomic! of this task's name into its record's holder.
HoldStore(d) ==
    /\ dpc[d] = "holdStore"
    /\ hold' = [hold EXCEPT ![Rec(dheld[d])] = d]
    /\ dpc' = [dpc EXCEPT ![d] = "check"]
    /\ UNCHANGED <<cell, at, fin, dk, dread, dheld, calls, hint>>
    /\ UNCHANGED OVars

\* HOLD-STATEMENT's SAME-PENDING? and HELD-ENDED?: the handle's
\* connection still open with its statement in flight parks the CANCEL,
\* after a DISPATCH-STEP, which changes nothing modelled; else it ends,
\* and CANCEL's finally runs.
Check(d) ==
    /\ dpc[d] = "check"
    /\ dpc' = [dpc EXCEPT ![d] =
                  IF est = "open" /\ gen = dk[d] /\ flight THEN "park"
                  ELSE "holdClear"]
    /\ UNCHANGED <<cell, at, fin, dk, dread, dheld, calls, hold, hint>>
    /\ UNCHANGED OVars

\* PARK's TASK:WAIT-UNTIL woken by a hint, which it takes; HELD-ENDED?
\* follows.
Park(d) ==
    /\ dpc[d] = "park" /\ hint[d] > 0
    /\ hint' = [hint EXCEPT ![d] = @ - 1]
    /\ dpc' = [dpc EXCEPT ![d] = "check"]
    /\ UNCHANGED <<cell, at, fin, dk, dread, dheld, calls, hold>>
    /\ UNCHANGED OVars

\* PARK's TASK:WAIT-UNTIL at its time: PARK-STEP's next dispatch, which
\* checks again, or E-DEADLINE past the bound, as a halt, into CANCEL's
\* finally. No step is bound to take it.
Timeout(d) ==
    /\ dpc[d] = "park"
    /\ \E p \in {"check", "holdClear"} : dpc' = [dpc EXCEPT ![d] = p]
    /\ UNCHANGED <<cell, at, fin, dk, dread, dheld, calls, hold, hint>>
    /\ UNCHANGED OVars

\* CANCEL's finally, before CANCEL-GIVE: an atomic! of 0 into its record's
\* holder; in the entry, an atomic-cas of this task's name to 0.
HoldClear(d) ==
    /\ dpc[d] = "holdClear"
    /\ hold' = IF HolderInEntry /\ hold[Rec(dheld[d])] # d THEN hold
               ELSE [hold EXCEPT ![Rec(dheld[d])] = 0]
    /\ dpc' = [dpc EXCEPT ![d] = "held"]
    /\ UNCHANGED <<cell, at, fin, dk, dread, dheld, calls, hint>>
    /\ UNCHANGED OVars

\* CANCEL-GIVE's LIB-CANCEL-RESET, from CANCEL's finally.
Reset(d) ==
    /\ dpc[d] = "held"
    /\ dpc' = [dpc EXCEPT ![d] = "giveCas"]
    /\ UNCHANGED <<cell, at, fin, dk, dread, dheld, calls, hold, hint>>
    /\ UNCHANGED OVars

\* CANCEL-GIVE's atomic-cas rec|BUSY to rec.
GiveCas(d) ==
    /\ dpc[d] = "giveCas"
    /\ IF Bits(cell) = <<dheld[d].a, TRUE>>
       THEN /\ cell' = [dheld[d] EXCEPT !.busy = FALSE]
            /\ dpc' = [dpc EXCEPT ![d] = "idle"]
       ELSE /\ dpc' = [dpc EXCEPT ![d] = "giveFinish"]
            /\ UNCHANGED cell
    /\ UNCHANGED <<at, fin, dk, dread, dheld, calls, hold, hint>>
    /\ UNCHANGED OVars

\* CANCEL-GIVE's CANCEL-FREE when its atomic-cas lost.
GiveFinish(d) ==
    /\ dpc[d] = "giveFinish"
    /\ Finish(dheld[d])
    /\ dpc' = [dpc EXCEPT ![d] = "idle"]
    /\ UNCHANGED <<cell, dk, dread, dheld, calls, hold, hint>>
    /\ UNCHANGED OVars

Done ==
    /\ opc = "free" /\ conn > Connects
    /\ \A d \in Dispatchers : dpc[d] = "idle" /\ calls[d] = 0

Terminated == Done /\ UNCHANGED vars

Owner ==
    \/ Claim \/ Open \/ Unstarted \/ Make \/ MakeBad \/ Send \/ Out
    \/ HintCell \/ HintHold \/ HintPost \/ Close \/ ClearRead \/ ClearCas
    \/ Drop \/ Retire \/ Vacate \/ Release

\* A dispatcher's steps but Timeout.
Dispatcher(d) ==
    \/ Call(d) \/ Named(d) \/ TakeRead(d) \/ TakeCas(d) \/ HoldStore(d)
    \/ Check(d) \/ Park(d) \/ HoldClear(d) \/ Reset(d) \/ GiveCas(d)
    \/ GiveFinish(d)

Next ==
    \/ Owner
    \/ \E d \in Dispatchers : Dispatcher(d) \/ Timeout(d)
    \/ Terminated

\* Every step but Timeout is weakly fair, the owner's and each
\* dispatcher's apart, so a park woken by no hint stays parked.
Spec ==
    /\ Init /\ [][Next]_vars
    /\ WF_vars(Owner)
    /\ \A d \in Dispatchers : WF_vars(Dispatcher(d))

\* A dispatcher holds the record it took from its take until its give-back.
Holding == {"holdStore", "check", "park", "holdClear", "held"}

TypeOK ==
    /\ cell \in Cells
    /\ at \in [1..Addrs -> 0..Connects]
    /\ fin \in [Objs -> Nat]
    /\ made \subseteq Objs
    /\ est \in {"free", "held", "open", "closed"}
    /\ gen \in 0..2 * Connects
    /\ hold \in [Holds -> Names]
    /\ flight \in BOOLEAN
    /\ hint \in [Dispatchers -> 0..1]
    /\ conn \in 1..Connects + 1
    /\ sent \in 0..Sends
    /\ ogot \in Cells
    /\ ocell \in Cells
    /\ oname \in Names
    /\ dk \in [Dispatchers -> Gens]
    /\ dpc \in [Dispatchers -> {"idle", "named", "takeRead", "takeCas",
                                "giveCas", "giveFinish"} \cup Holding]
    /\ dheld \in [Dispatchers -> Cells]
    /\ calls \in [Dispatchers -> 0..Calls]

\* No object is finished twice.
FinishedOnce == \A k \in Objs : fin[k] <= 1

\* No take wins, and no holder store, dispatch, reset or holder clear runs,
\* on a freed record, since a dispatcher holds a record from its take until
\* its give-back; and the owner's hint reads the holder of no freed record.
NoUseAfterFinish ==
    /\ \A d \in Dispatchers : dpc[d] \in Holding => fin[dheld[d].k] = 0
    /\ opc = "hintHold" => fin[ocell.k] = 0

\* A CANCEL parked on its connection's statement, once the statement has
\* left flight and the owner's WAKE-CANCELLER has read the holder of the
\* record its cell held and posted to the task it names, holds a hint, so
\* its park wakes before its time.
NoLostWake ==
    \A d \in Dispatchers :
        (/\ dpc[d] = "park"
         /\ ~flight
         /\ opc \notin {"hintCell", "hintHold", "hintPost"})
        => hint[d] > 0

\* Every object made is finished.
Finished == \A k \in Objs : k \in made ~> fin[k] = 1
================================================================================
