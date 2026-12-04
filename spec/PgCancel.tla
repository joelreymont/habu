------------------------------- MODULE PgCancel -------------------------------
\* A PG connection row's cancel cell (CONN-CANCEL, src/lib/pg.f): the
\* PGcancelConn its owner makes at connect, which any task's CANCEL takes to
\* dispatch through and gives back. The cell holds 0, obj, or obj|BUSY while a
\* task dispatches through obj. The owner makes the object into the cell once
\* connected, and at FINISH-SLOT empties the cell and finishes what it took,
\* unless it was BUSY: then the dispatcher finishes it, when its give-back
\* finds the cell changed. A dispatcher names the row by a handle, then takes,
\* so the row may close and reopen for the owner's next connect in between;
\* a take then finds the next connect's object, or none.
\*
\* Each step is one atomic@, atomic-cas or atomic! of a row's cell, or one
\* call on an object no other task reaches; a failed atomic-cas is a step
\* that changes only the task's place. CONN-LIVE, CONN-GEN and CONN-CANCEL are
\* read with atomic@ and written with atomic-cas or atomic!, which are
\* sequentially consistent with each other on arm64 and x86-64, as
\* BlockHeap.tla's header shows. libpq fills an object before the atomic!
\* that publishes it, and a take's atomic-cas acquires it.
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
\* handle of any connect; Connects: the owner's connects on the row, object k
\* being connect k's; Addrs: the addresses libpq allocates objects at.
CONSTANTS Dispatchers, Calls, Connects, Addrs

Objs == 1..Connects
Empty == [a |-> 0, busy |-> FALSE, k |-> 0]
Cells == {Empty} \cup [a : 1..Addrs, busy : BOOLEAN, k : Objs]
\* What the code's cell holds.
Bits(c) == <<c.a, c.busy>>

\* cell: the row's cancel cell. at: the object live at each address, 0 for
\* none. fin: the finishes of each object. made: the objects made. live,
\* gen: the row's CONN-LIVE and CONN-GEN, gen being k while connect k is
\* open. opc: the owner's place; conn: its connect; oread, ogot: what its
\* CANCEL-CLEAR read and took. dpc: each dispatcher's place; dk: the connect
\* its handle names; dread, dheld: what its CANCEL-TRY read and took; calls:
\* its CANCELs left.
VARIABLES cell, at, fin, made, live, gen, opc, conn, oread, ogot,
          dpc, dk, dread, dheld, calls
vars == <<cell, at, fin, made, live, gen, opc, conn, oread, ogot,
          dpc, dk, dread, dheld, calls>>

Init ==
    /\ cell = Empty
    /\ at = [a \in 1..Addrs |-> 0]
    /\ fin = [k \in Objs |-> 0]
    /\ made = {}
    /\ live = 0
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

\* CLAIM-CONN-SLOT's atomic-cas of CONN-LIVE (pg.f:882).
Claim ==
    /\ opc = "free" /\ conn <= Connects /\ live = 0
    /\ live' = 1
    /\ opc' = "claimed"
    /\ UNCHANGED <<cell, at, fin, made, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars

\* OPEN-CONN-SLOT's BUMP-CONN-GEN (pg.f:1087).
Open ==
    /\ opc = "claimed"
    /\ gen' = conn
    /\ opc' = "open"
    /\ UNCHANGED <<cell, at, fin, made, live, conn, oread, ogot>>
    /\ UNCHANGED DVars

\* CONNECT-START failing before its PGconn: RETIRE-CONN-SLOT (pg.f:1962,
\* 1990, 1995) with no FINISH-SLOT.
Unstarted ==
    /\ opc = "open"
    /\ opc' = "retireGen"
    /\ UNCHANGED <<cell, at, fin, made, live, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars

\* CANCEL-MAKE's atomic! (pg.f:1375), at an address no live object holds.
Make ==
    /\ opc = "open"
    /\ \E a \in 1..Addrs :
        /\ at[a] = 0
        /\ at' = [at EXCEPT ![a] = conn]
        /\ cell' = [a |-> a, busy |-> FALSE, k |-> conn]
    /\ made' = made \cup {conn}
    /\ opc' = "made"
    /\ UNCHANGED <<fin, live, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars

\* CANCEL-MAKE's object that cannot complete, finished at once (pg.f:1372).
MakeBad ==
    /\ opc = "open"
    /\ fin' = [fin EXCEPT ![conn] = @ + 1]
    /\ made' = made \cup {conn}
    /\ opc' = "made"
    /\ UNCHANGED <<cell, at, live, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars

\* FINISH-SLOT (pg.f:1141): from CLOSE, ABANDON, a rejected or lost connect
\* or CANCEL-MAKE's NULL (pg.f:1369), before or after the make.
Close ==
    /\ opc \in {"open", "made"}
    /\ opc' = "clearRead"
    /\ UNCHANGED <<cell, at, fin, made, live, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars

\* CANCEL-CLEAR's atomic@ (pg.f:1029).
ClearRead ==
    /\ opc = "clearRead"
    /\ oread' = Bits(cell)
    /\ opc' = "clearCas"
    /\ UNCHANGED <<cell, at, fin, made, live, gen, conn, ogot>>
    /\ UNCHANGED DVars

\* CANCEL-CLEAR's atomic-cas to 0 (pg.f:1030), retried by CANCEL-DROP
\* (pg.f:1038) when it loses.
ClearCas ==
    /\ opc = "clearCas"
    /\ IF Bits(cell) = oread
       THEN /\ cell' = Empty
            /\ ogot' = cell
            /\ opc' = "drop"
       ELSE /\ opc' = "clearRead"
            /\ UNCHANGED <<cell, ogot>>
    /\ UNCHANGED <<at, fin, made, live, gen, conn, oread>>
    /\ UNCHANGED DVars

\* CANCEL-DROP's finish of what it took, unless 0 or BUSY (pg.f:1040-1042).
Drop ==
    /\ opc = "drop"
    /\ IF ogot = Empty \/ ogot.busy
       THEN UNCHANGED <<fin, at>>
       ELSE Finish(ogot)
    /\ opc' = "retireGen"
    /\ UNCHANGED <<cell, made, live, gen, conn, oread, ogot>>
    /\ UNCHANGED DVars

\* RETIRE-CONN-SLOT's CONN-GEN! (pg.f:1103).
RetireGen ==
    /\ opc = "retireGen"
    /\ gen' = 0
    /\ opc' = "retireLive"
    /\ UNCHANGED <<cell, at, fin, made, live, conn, oread, ogot>>
    /\ UNCHANGED DVars

\* RETIRE-CONN-SLOT's CONN-LIVE! (pg.f:1105).
RetireLive ==
    /\ opc = "retireLive"
    /\ live' = 0
    /\ opc' = "free"
    /\ conn' = conn + 1
    /\ UNCHANGED <<cell, at, fin, made, gen, oread, ogot>>
    /\ UNCHANGED DVars

\* ---- A dispatcher's CANCEL

OVars == <<made, live, gen, opc, conn, oread, ogot>>

\* CANCEL (pg.f:2250) on a handle of connect k.
Call(d) ==
    /\ dpc[d] = "idle" /\ calls[d] > 0
    /\ \E k \in Objs : dk' = [dk EXCEPT ![d] = k]
    /\ calls' = [calls EXCEPT ![d] = @ - 1]
    /\ dpc' = [dpc EXCEPT ![d] = "named"]
    /\ UNCHANGED <<cell, at, fin, dread, dheld>>
    /\ UNCHANGED OVars

\* NAMED-SLOT's CONN-LIVE@ (pg.f:856).
NamedLive(d) ==
    /\ dpc[d] = "named"
    /\ dpc' = [dpc EXCEPT ![d] = IF live = 0 THEN "idle" ELSE "namedGen"]
    /\ UNCHANGED <<cell, at, fin, dk, dread, dheld, calls>>
    /\ UNCHANGED OVars

\* NAMED-SLOT's CONN-GEN@ (pg.f:857).
NamedGen(d) ==
    /\ dpc[d] = "namedGen"
    /\ dpc' = [dpc EXCEPT ![d] = IF gen = dk[d] THEN "takeRead" ELSE "idle"]
    /\ UNCHANGED <<cell, at, fin, dk, dread, dheld, calls>>
    /\ UNCHANGED OVars

\* CANCEL-TRY's atomic@ (pg.f:1005); 0 or BUSY ends the CANCEL (pg.f:1006,
\* 1007, 2255).
TakeRead(d) ==
    /\ dpc[d] = "takeRead"
    /\ dread' = [dread EXCEPT ![d] = Bits(cell)]
    /\ dpc' = [dpc EXCEPT ![d] =
                  IF cell = Empty \/ cell.busy THEN "idle" ELSE "takeCas"]
    /\ UNCHANGED <<cell, at, fin, dk, dheld, calls>>
    /\ UNCHANGED OVars

\* CANCEL-TRY's atomic-cas to obj|BUSY (pg.f:1008), retried by CANCEL-TAKE
\* (pg.f:1015) when it loses.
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

\* HOLD-STATEMENT's DISPATCH-STEP (pg.f:2180-2181): a reset and a dispatch
\* through the object, any number of times, which change nothing modelled.
Dispatch(d) ==
    /\ dpc[d] = "held"
    /\ UNCHANGED vars

\* CANCEL-GIVE's LIB-CANCEL-RESET (pg.f:1021), from CANCEL's finally.
Reset(d) ==
    /\ dpc[d] = "held"
    /\ dpc' = [dpc EXCEPT ![d] = "giveCas"]
    /\ UNCHANGED <<cell, at, fin, dk, dread, dheld, calls>>
    /\ UNCHANGED OVars

\* CANCEL-GIVE's atomic-cas obj|BUSY to obj (pg.f:1023).
GiveCas(d) ==
    /\ dpc[d] = "giveCas"
    /\ IF Bits(cell) = <<dheld[d].a, TRUE>>
       THEN /\ cell' = [dheld[d] EXCEPT !.busy = FALSE]
            /\ dpc' = [dpc EXCEPT ![d] = "idle"]
       ELSE /\ dpc' = [dpc EXCEPT ![d] = "giveFinish"]
            /\ UNCHANGED cell
    /\ UNCHANGED <<at, fin, dk, dread, dheld, calls>>
    /\ UNCHANGED OVars

\* CANCEL-GIVE's LIB-CANCEL-FINISH when its atomic-cas lost (pg.f:1024).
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
    \/ ClearRead \/ ClearCas \/ Drop \/ RetireGen \/ RetireLive
    \/ \E d \in Dispatchers :
        \/ Call(d) \/ NamedLive(d) \/ NamedGen(d) \/ TakeRead(d)
        \/ TakeCas(d) \/ Dispatch(d) \/ Reset(d) \/ GiveCas(d)
        \/ GiveFinish(d)
    \/ Terminated

Spec == Init /\ [][Next]_vars /\ WF_vars(Next)

TypeOK ==
    /\ cell \in Cells
    /\ at \in [1..Addrs -> 0..Connects]
    /\ fin \in [Objs -> Nat]
    /\ made \subseteq Objs
    /\ live \in {0, 1}
    /\ gen \in 0..Connects
    /\ conn \in 1..Connects + 1
    /\ ogot \in Cells
    /\ dpc \in [Dispatchers -> {"idle", "named", "namedGen", "takeRead",
                                "takeCas", "held", "giveCas", "giveFinish"}]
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
