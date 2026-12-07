------------------------------- MODULE PgCancel -------------------------------
\* A PG connection entry's cancel cell (CONN-CANCEL, src/lib/pg.f): the
\* PGcancelConn its owner makes at connect, which any task's CANCEL takes to
\* dispatch through and gives back. The cell holds 0, obj, or obj|BUSY while a
\* task dispatches through obj. The owner makes the object into the cell once
\* connected, and at FINISH-SLOT empties the cell and finishes what it took,
\* unless it was BUSY: then the dispatcher finishes it, when its give-back
\* finds the cell changed. A dispatcher names the entry by a handle, then takes,
\* so the entry may close and reopen for the owner's next connect in between;
\* a take then finds the next connect's object, or none.
\*
\* The entry, in the CONNS pool (pg.f:273), is free, held by the
\* owner, open with generation gen, or closed by a retire whose use has not
\* ended. Each POOL word is one atomic step of the entry's state, with the
\* meaning Pool.tla proves: CLAIM-CONN-SLOT's POOL:CLAIM, CONNECT-START's
\* POOL:OPEN, RETIRE-CONN-SLOT's POOL:RETIRE, its hit's VACATE-CONN with
\* END-USE's release, since PG's retire is the entry's only use
\* (pg.f:1007-1008), and RELEASE-CONN-SLOT's POOL:RELEASE for a connect
\* that failed before its PGconn. NAMED-SLOT's lookup is POOL:FIND's one
\* load. GEN-MAX is far past the generations the connects reach, so the
\* entry is never spent.
\*
\* Each other step is one atomic@, atomic-cas or atomic! of the cancel cell,
\* or one call on an object no other task reaches; a failed atomic-cas is a
\* step that changes only the task's place. CONN-CANCEL is read with atomic@
\* and written with atomic-cas or atomic!, and POOL reads and writes the
\* entry's state with atomic@, atomic-add and atomic-cas, all sequentially
\* consistent with each other on arm64 and x86-64, as BlockHeap.tla's and
\* Pool.tla's headers show. libpq fills an object before the atomic! that
\* publishes it, and a take's atomic-cas acquires it.
\*
\* Addresses are what the cell compares: an object finished may be made
\* again at its address, so a take that read the old object may win its
\* atomic-cas on the new one. The model tags each cell value with the
\* object it stands for (k), which no atomic-cas compares.
\*
\* CANCEL-PENDING makes, dispatches and finishes an object of its own that
\* never enters the cell, so it is left out. So is the PGconn, which only
\* the owner touches.
EXTENDS Naturals

\* Dispatchers: tasks calling CANCEL; Calls: CANCELs each makes, each on a
\* handle of any generation the entry's opens reach; Connects: the owner's
\* connects on the entry, object k being connect k's; Addrs: the addresses
\* libpq allocates objects at.
CONSTANTS Dispatchers, Calls, Connects, Addrs

Objs == 1..Connects
Empty == [a |-> 0, busy |-> FALSE, k |-> 0]
Cells == {Empty} \cup [a : 1..Addrs, busy : BOOLEAN, k : Objs]
\* What the code's cell holds.
Bits(c) == <<c.a, c.busy>>
\* The generations the entry's handles hold.
Gens == {2 * k - 1 : k \in Objs}

\* cell: the entry's cancel cell. at: the object live at each address, 0 for
\* none. fin: the finishes of each object. made: the objects made. est,
\* gen: the entry's POOL state and generation, odd while open. opc: the
\* owner's place; conn: its connect; oread, ogot: what its CANCEL-CLEAR read
\* and took. dpc: each dispatcher's place; dk: the generation its handle
\* names; dread, dheld: what its CANCEL-TRY read and took; calls:
\* its CANCELs left.
VARIABLES cell, at, fin, made, est, gen, opc, conn, oread, ogot,
          dpc, dk, dread, dheld, calls
vars == <<cell, at, fin, made, est, gen, opc, conn, oread, ogot,
          dpc, dk, dread, dheld, calls>>

Init ==
    /\ cell = Empty
    /\ at = [a \in 1..Addrs |-> 0]
    /\ fin = [k \in Objs |-> 0]
    /\ made = {}
    /\ est = "free"
    /\ gen = 0
    /\ opc = "free"
    /\ conn = 1
    /\ oread = Bits(Empty)
    /\ ogot = Empty
    /\ dpc = [d \in Dispatchers |-> "idle"]
    /\ dk = [d \in Dispatchers |-> 1]
    /\ dread = [d \in Dispatchers |-> Bits(Empty)]
    /\ dheld = [d \in Dispatchers |-> Empty]
    /\ calls = [d \in Dispatchers |-> Calls]

\* LIB-CANCEL-FINISH of the object c holds.
Finish(c) ==
    /\ fin' = [fin EXCEPT ![c.k] = @ + 1]
    /\ at' = IF at[c.a] = c.k THEN [at EXCEPT ![c.a] = 0] ELSE at

DVars == <<dpc, dk, dread, dheld, calls>>

\* ---- The owner

\* CONNECT-START's CLAIM-CONN-SLOT, POOL:CLAIM (pg.f:1974, 897).
Claim ==
    /\ opc = "free" /\ conn <= Connects /\ est = "free"
    /\ est' = "held"
    /\ opc' = "claimed"
    /\ UNCHANGED <<cell, at, fin, made, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars

\* CONNECT-START's POOL:OPEN (pg.f:1984).
Open ==
    /\ opc = "claimed"
    /\ est' = "open"
    /\ gen' = gen + 1
    /\ opc' = "open"
    /\ UNCHANGED <<cell, at, fin, made, conn, oread, ogot>>
    /\ UNCHANGED DVars

\* A connect failing before its PGconn (STAGE, pg.f:1919; CONNECT-START,
\* pg.f:1980): RELEASE-CONN-SLOT's VACATE-CONN and POOL:RELEASE
\* (pg.f:1015-1016), with no FINISH-SLOT.
Unstarted ==
    /\ opc = "claimed"
    /\ est' = "free"
    /\ opc' = "free"
    /\ conn' = conn + 1
    /\ UNCHANGED <<cell, at, fin, made, gen, oread, ogot>>
    /\ UNCHANGED DVars

\* CANCEL-MAKE's atomic! (pg.f:1321), at an address no live object holds.
Make ==
    /\ opc = "open"
    /\ \E a \in 1..Addrs :
        /\ at[a] = 0
        /\ at' = [at EXCEPT ![a] = conn]
        /\ cell' = [a |-> a, busy |-> FALSE, k |-> conn]
    /\ made' = made \cup {conn}
    /\ opc' = "made"
    /\ UNCHANGED <<fin, est, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars

\* CANCEL-MAKE's object that cannot complete, finished at once
\* (pg.f:1316-1318).
MakeBad ==
    /\ opc = "open"
    /\ fin' = [fin EXCEPT ![conn] = @ + 1]
    /\ made' = made \cup {conn}
    /\ opc' = "made"
    /\ UNCHANGED <<cell, at, est, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars

\* FINISH-SLOT (pg.f:1071): from CLOSE, ABANDON, a rejected or lost connect
\* or CANCEL-MAKE's NULL (pg.f:1315), before or after the make.
Close ==
    /\ opc \in {"open", "made"}
    /\ opc' = "clearRead"
    /\ UNCHANGED <<cell, at, fin, made, est, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars

\* CANCEL-CLEAR's atomic@ (pg.f:958).
ClearRead ==
    /\ opc = "clearRead"
    /\ oread' = Bits(cell)
    /\ opc' = "clearCas"
    /\ UNCHANGED <<cell, at, fin, made, est, gen, conn, ogot>>
    /\ UNCHANGED DVars

\* CANCEL-CLEAR's atomic-cas to 0 (pg.f:959), retried by CANCEL-DROP
\* (pg.f:967) when it loses.
ClearCas ==
    /\ opc = "clearCas"
    /\ IF Bits(cell) = oread
       THEN /\ cell' = Empty
            /\ ogot' = cell
            /\ opc' = "drop"
       ELSE /\ opc' = "clearRead"
            /\ UNCHANGED <<cell, ogot>>
    /\ UNCHANGED <<at, fin, made, est, gen, conn, oread>>
    /\ UNCHANGED DVars

\* CANCEL-DROP's finish of what it took, unless 0 or BUSY (pg.f:969-971).
Drop ==
    /\ opc = "drop"
    /\ IF ogot = Empty \/ ogot.busy
       THEN UNCHANGED <<fin, at>>
       ELSE Finish(ogot)
    /\ opc' = "retire"
    /\ UNCHANGED <<cell, made, est, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars

\* FINISH-SLOT's RETIRE-CONN-SLOT, POOL:RETIRE (pg.f:1079, 1010): the
\* entry closes and its generation turns even.
Retire ==
    /\ opc = "retire"
    /\ est' = "closed"
    /\ gen' = gen + 1
    /\ opc' = "release"
    /\ UNCHANGED <<cell, at, fin, made, conn, oread, ogot>>
    /\ UNCHANGED DVars

\* The retire's hit, VACATE-CONN (pg.f:999-1004), and its END-USE, the
\* last, which releases the entry (pool.f:316-319).
Release ==
    /\ opc = "release"
    /\ est' = "free"
    /\ opc' = "free"
    /\ conn' = conn + 1
    /\ UNCHANGED <<cell, at, fin, made, gen, oread, ogot>>
    /\ UNCHANGED DVars

\* ---- A dispatcher's CANCEL

OVars == <<made, est, gen, opc, conn, oread, ogot>>

\* CANCEL (pg.f:2236) on a handle of generation g.
Call(d) ==
    /\ dpc[d] = "idle" /\ calls[d] > 0
    /\ \E g \in Gens : dk' = [dk EXCEPT ![d] = g]
    /\ calls' = [calls EXCEPT ![d] = @ - 1]
    /\ dpc' = [dpc EXCEPT ![d] = "named"]
    /\ UNCHANGED <<cell, at, fin, dread, dheld>>
    /\ UNCHANGED OVars

\* NAMED-SLOT's POOL:FIND (pg.f:2238, 883, 857): the entry while it is
\* open with the handle's generation, else NO-CONN, which ends the CANCEL
\* (pg.f:2239).
Named(d) ==
    /\ dpc[d] = "named"
    /\ dpc' = [dpc EXCEPT ![d] =
                  IF est = "open" /\ gen = dk[d] THEN "takeRead" ELSE "idle"]
    /\ UNCHANGED <<cell, at, fin, dk, dread, dheld, calls>>
    /\ UNCHANGED OVars

\* CANCEL-TRY's atomic@ (pg.f:934); 0 or BUSY ends the CANCEL (pg.f:935,
\* 936, 2241).
TakeRead(d) ==
    /\ dpc[d] = "takeRead"
    /\ dread' = [dread EXCEPT ![d] = Bits(cell)]
    /\ dpc' = [dpc EXCEPT ![d] =
                  IF cell = Empty \/ cell.busy THEN "idle" ELSE "takeCas"]
    /\ UNCHANGED <<cell, at, fin, dk, dheld, calls>>
    /\ UNCHANGED OVars

\* CANCEL-TRY's atomic-cas to obj|BUSY (pg.f:937), retried by CANCEL-TAKE
\* (pg.f:944) when it loses.
TakeCas(d) ==
    /\ dpc[d] = "takeCas"
    /\ IF Bits(cell) = dread[d]
       THEN /\ cell' = [cell EXCEPT !.busy = TRUE]
            /\ dheld' = [dheld EXCEPT ![d] = cell]
            /\ dpc' = [dpc EXCEPT ![d] = "held"]
       ELSE /\ dpc' = [dpc EXCEPT ![d] = "takeRead"]
            /\ UNCHANGED <<cell, dheld>>
    /\ UNCHANGED <<at, fin, dk, dread, calls>>
    /\ UNCHANGED OVars

\* HOLD-STATEMENT's DISPATCH-STEP (pg.f:2162-2163): a reset and a dispatch
\* through the object, any number of times, which change nothing modelled.
Dispatch(d) ==
    /\ dpc[d] = "held"
    /\ UNCHANGED vars

\* CANCEL-GIVE's LIB-CANCEL-RESET (pg.f:950), from CANCEL's finally
\* (pg.f:2245).
Reset(d) ==
    /\ dpc[d] = "held"
    /\ dpc' = [dpc EXCEPT ![d] = "giveCas"]
    /\ UNCHANGED <<cell, at, fin, dk, dread, dheld, calls>>
    /\ UNCHANGED OVars

\* CANCEL-GIVE's atomic-cas obj|BUSY to obj (pg.f:952).
GiveCas(d) ==
    /\ dpc[d] = "giveCas"
    /\ IF Bits(cell) = <<dheld[d].a, TRUE>>
       THEN /\ cell' = [dheld[d] EXCEPT !.busy = FALSE]
            /\ dpc' = [dpc EXCEPT ![d] = "idle"]
       ELSE /\ dpc' = [dpc EXCEPT ![d] = "giveFinish"]
            /\ UNCHANGED cell
    /\ UNCHANGED <<at, fin, dk, dread, dheld, calls>>
    /\ UNCHANGED OVars

\* CANCEL-GIVE's LIB-CANCEL-FINISH when its atomic-cas lost (pg.f:953).
GiveFinish(d) ==
    /\ dpc[d] = "giveFinish"
    /\ Finish(dheld[d])
    /\ dpc' = [dpc EXCEPT ![d] = "idle"]
    /\ UNCHANGED <<cell, dk, dread, dheld, calls>>
    /\ UNCHANGED OVars

Done ==
    /\ opc = "free" /\ conn > Connects
    /\ \A d \in Dispatchers : dpc[d] = "idle" /\ calls[d] = 0

Terminated == Done /\ UNCHANGED vars

Next ==
    \/ Claim \/ Open \/ Unstarted \/ Make \/ MakeBad \/ Close
    \/ ClearRead \/ ClearCas \/ Drop \/ Retire \/ Release
    \/ \E d \in Dispatchers :
        \/ Call(d) \/ Named(d) \/ TakeRead(d)
        \/ TakeCas(d) \/ Dispatch(d) \/ Reset(d) \/ GiveCas(d)
        \/ GiveFinish(d)
    \/ Terminated

Spec == Init /\ [][Next]_vars /\ WF_vars(Next)

TypeOK ==
    /\ cell \in Cells
    /\ at \in [1..Addrs -> 0..Connects]
    /\ fin \in [Objs -> Nat]
    /\ made \subseteq Objs
    /\ est \in {"free", "held", "open", "closed"}
    /\ gen \in 0..2 * Connects
    /\ conn \in 1..Connects + 1
    /\ ogot \in Cells
    /\ dk \in [Dispatchers -> Gens]
    /\ dpc \in [Dispatchers -> {"idle", "named", "takeRead", "takeCas", "held",
                                "giveCas", "giveFinish"}]
    /\ dheld \in [Dispatchers -> Cells]
    /\ calls \in [Dispatchers -> 0..Calls]

\* No object is finished twice.
FinishedOnce == \A k \in Objs : fin[k] <= 1

\* No take wins, and no dispatch or reset runs, on a finished object: a
\* dispatcher holds an object from its take until its give-back.
NoUseAfterFinish ==
    \A d \in Dispatchers : dpc[d] = "held" => fin[dheld[d].k] = 0

\* Every object made is finished.
Finished == \A k \in Objs : k \in made ~> fin[k] = 1
================================================================================
