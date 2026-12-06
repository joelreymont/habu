----------------------------- MODULE PgRegistry -----------------------------
\* PG's connection and result records (src/lib/pg.f) as entries of two POOL
\* pools, CONNS and RESULTS (pg.f:273-274), while tasks connect, run
\* statements, fill, scope, clear and look up results, and close. A task
\* claims a connection entry, stores its owner and fields, and opens it once
\* its PGconn is stored (CONNECT-START), or gives it back unopened. A
\* statement claims a result entry, which ARM-QUERY marks with its
\* connection; QUERY-DONE fills and opens it; CLEAR-SLOT and SCOPE-LEAVE
\* retire it. CLOSE's FINISH-SLOT scans every result entry the pool ever
\* claimed for those marked with its connection: it gives back the
\* statement's held result, detaches a scoped one and retires the rest, then
\* retires the connection. Any task may look up any handle, a forged or stale
\* one included.
\*
\* Each POOL word (CLAIM, OPEN, FIND, OPEN?, RETIRE with its hit and its
\* END-USE, RELEASE) is one atomic step of the pool's state, with the meaning
\* Pool.tla proves: a held entry has one holder (OneHolder), FIND answers an
\* entry only for the generation of its current OPEN and no open entry's
\* generation passes GenMax (HandleNamesOne), a generation is odd exactly
\* while open (OddIsOpen), one RETIRE closes each generation (RetireOnce),
\* the last use releases the entry (OneLeaver, GivenBack), and every entry
\* below `unused` is mapped (MappedReads). Those are not checked here again.
\* A claim takes any free entry claimed before, else the next fresh one;
\* Pool.tla's claim pops one of them, so the model allows more than the code.
\* A claim finding no entry is disabled: the code's CLAIM throws E-FULL only
\* past $FFFFFFFF entries, and its caller then holds nothing. POOL's claim
\* loop is Pool.tla's (ClaimEnds); no PG step loops, so no step here is fair.
\* PG never enters an entry by POOL:USE, so a retire's own use is the last
\* (pg.f:1007-1008): RETIRE's hit runs the vacate and its END-USE releases.
\* Each retire step is its hit alone, so an invariant rejects each miss:
\* ScopeOpen one by SCOPE-LEAVE, and one by CLEAR-SLOT, since SCOPE-ENTER may
\* scope any handle CLEAR-SLOT may retire; FinishOwn one by DROP-RESULT or
\* RETIRE-CONN-SLOT. No miss is left to the deadlock check, which another
\* task's lookup of a still open entry keeps from firing.
\* A retire's winning atomic-cas, its hit's vacate and its END-USE are one
\* step, as are a release's vacate and its RELEASE, since no other task's step
\* tells the states between them apart: FIND misses a closed entry, CLAIM
\* cannot take an entry before RELEASE pushes it, and the only vacated cell
\* another modelled step reads, RES-CONN, never matches that reader's handle.
\*
\* PG's own steps are one step per shared read or write. FIND and the pool's
\* atomic-add and atomic-cas are LDAR, LDADDAL and CASAL on arm64 and a plain
\* load, lock xadd and lock cmpxchg on x86-64 (Pool.tla's header), so a plain
\* store before OPEN's add is seen by a lookup whose FIND read that
\* generation, and the plain read after the FIND sees it or a later store; a
\* plain store before END-USE's add and RELEASE's push is seen by the next
\* claimer. Every RES-CONN that names a connection was stored by that
\* connection's owner, the task that later scans for it, and a task's read
\* answers its own last store to a cell or a later one, so FINISH-SLOT's
\* plain reads answer what this interleaving answers. A store no other task
\* reads before the next POOL step publishes the entry joins a step beside
\* it: FILL-CONN-SLOT's fields the owner's, CONN-PG! the OPEN after it,
\* RES-PG! the RES-OWNER! after it, VACATE-RES's other fields its RES-CONN!,
\* and a task's own reads of its own entries (RES-SCOPED@, RES-HANDLE@) the
\* step that needs them.
\*
\* Left out: a task's second connection, since FINISH-SLOT matches by
\* handle and two of one task's connections differ by handle as two tasks'
\* do; NAMED-SLOT, POOL:FIND alone, which writes nothing and whose answer
\* CANCEL (PgCancel.tla) and the pipeline's HAND use; the pipeline, whose
\* reserved results keep NO-CONN or a fresh zero, so FINISH-SLOT passes them
\* and PIPE-END's RETIRE-RESERVED releases them (pg.f:2654-2659), and whose
\* HAND fills one by FILL-RES-SLOT, as QUERY-DONE does, into a scope
\* (pg.f:2638-2640); RES-PG and E-CLEARED; nested scopes.
EXTENDS Integers, FiniteSets, TLC

\* Tasks: the tasks; None: no task, a fresh entry's owner. Conns, Results:
\* the entries of CONNS and RESULTS. GenMax: the largest generation a handle
\* holds, GEN-MAX in the code; odd.
CONSTANTS Tasks, None, Conns, Results, GenMax

CEnt == 1..Conns
REnt == 1..Results
OddGens == {g \in 1..GenMax : g % 2 = 1}
CHandles == [e : CEnt, g : OddGens]
RHandles == [e : REnt, g : OddGens]
\* A fresh entry's zero, which names no handle.
NoHandle == [e |-> 0, g |-> 0]
\* NO-CONN (pg.f:208): RES-CONN of a result no connection holds.
NoConn == [e |-> -1, g |-> -1]
States == {"free", "held", "open", "spent"}
Max(a, b) == IF a > b THEN a ELSE b

\* The entries a CLAIM may answer.
Claimable(st, unused, n) ==
    IF \E e \in 1..unused : st[e] = "free"
    THEN {e \in 1..unused : st[e] = "free"}
    ELSE IF unused < n THEN {unused + 1} ELSE {}

\* RELEASE: free, or spent when its next odd generation would pass GenMax.
Released(g) == IF g + 1 > GenMax THEN "spent" ELSE "free"

\* The order of FILL-RES-SLOT's RES-OWNER!, OPEN and RES-HANDLE !
\* (pg.f:1022-1025). Its RES-CONN! (pg.f:1023) stores the handle ARM-QUERY
\* stored (pg.f:1350), which changes nothing.
FillOrder == <<"fillOwner", "fillOpen", "fillHandle">>
NextFill(p) == FillOrder[(CHOOSE k \in 1..2 : FillOrder[k] = p) + 1]

\* cst, cgen, cunused: each connection entry's pool state and generation, and
\* the pool's `unused`; rst, rgen, runused: the same for results, and rby:
\* each result entry's holder, the task that claimed it, kept while held or
\* open. cowner, exch: CONN-OWNER and CONN-EXCHANGE, "open" for every
\* exchange but `closed`. rowner, rconn, rscoped, rhandle: RES-OWNER,
\* RES-CONN, RES-SCOPED and RES-HANDLE. of: the connection whose statement
\* claimed a result, which no code reads. pc: each task's place; conn: its
\* open connection's handle; cur: the connection entry its connect works on;
\* pend: its statement's result entry, 0 for none; opn: its open unscoped
\* results' handles; scp: its scope's result; arg: a lookup's handle or
\* OPEN's answer; idx, bnd: FINISH-SLOT's entry and POOL:BOUNDS' limit.
VARIABLES cst, cgen, cunused, rst, rgen, rby, runused,
          cowner, exch, rowner, rconn, rscoped, rhandle, of,
          pc, conn, cur, pend, opn, scp, arg, idx, bnd

cpool == <<cst, cgen, cunused>>
rpool == <<rst, rgen, rby, runused>>
cfld == <<cowner, exch>>
rfld == <<rowner, rconn, rscoped, rhandle, of>>
vars == <<cpool, rpool, cfld, rfld, pc, conn, cur, pend, opn, scp, arg, idx,
          bnd>>

Perms == Permutations(Tasks)

Init ==
    /\ cst = [e \in CEnt |-> "free"]
    /\ cgen = [e \in CEnt |-> 0]
    /\ cunused = 0
    /\ rst = [i \in REnt |-> "free"]
    /\ rgen = [i \in REnt |-> 0]
    /\ rby = [i \in REnt |-> None]
    /\ runused = 0
    /\ cowner = [e \in CEnt |-> None]
    /\ exch = [e \in CEnt |-> "closed"]
    /\ rowner = [i \in REnt |-> None]
    /\ rconn = [i \in REnt |-> NoHandle]
    /\ rscoped = [i \in REnt |-> FALSE]
    /\ rhandle = [i \in REnt |-> NoHandle]
    /\ of = [i \in REnt |-> NoHandle]
    /\ pc = [t \in Tasks |-> "idle"]
    /\ conn = [t \in Tasks |-> NoHandle]
    /\ cur = [t \in Tasks |-> 0]
    /\ pend = [t \in Tasks |-> 0]
    /\ opn = [t \in Tasks |-> {}]
    /\ scp = [t \in Tasks |-> NoHandle]
    /\ arg = [t \in Tasks |-> NoHandle]
    /\ idx = [t \in Tasks |-> 0]
    /\ bnd = [t \in Tasks |-> 0]

Go(t, p) == pc' = [pc EXCEPT ![t] = p]

CHit(h) == h.e \in CEnt /\ cst[h.e] = "open" /\ cgen[h.e] = h.g
RHit(h) == h.e \in REnt /\ rst[h.e] = "open" /\ rgen[h.e] = h.g

\* VACATE-RES (pg.f:1032-1036): RES-CONN! NO-CONN, with RES-SCOPED!.
VacateRes(i) ==
    /\ rconn' = [rconn EXCEPT ![i] = NoConn]
    /\ rscoped' = [rscoped EXCEPT ![i] = FALSE]

\* POOL:RELEASE of a result entry of generation g (pool.f:280-282).
ReleaseRes(i, g) ==
    /\ rst' = [rst EXCEPT ![i] = Released(g)]
    /\ rby' = [rby EXCEPT ![i] = None]

\* RETIRE-RES-SLOT (pg.f:1039-1040) on a hit: POOL:RETIRE's winning
\* atomic-cas (pool.f:339-341), its hit's VACATE-RES and its END-USE, the
\* last, which RELEASEs (pool.f:318-319), one step.
RetireRes(h) ==
    /\ RHit(h)
    /\ rgen' = [rgen EXCEPT ![h.e] = @ + 1]
    /\ ReleaseRes(h.e, rgen[h.e] + 1)
    /\ VacateRes(h.e)

\* FINISH-SLOT's next entry, or its connection's retire past the last.
Advance(t) ==
    /\ idx' = [idx EXCEPT ![t] = @ + 1]
    /\ Go(t, IF idx[t] + 1 <= bnd[t] THEN "scan" ELSE "retireConn")

\* ---- A connection

\* CONNECT-START's CLAIM-CONN-SLOT (pg.f:1974, 897).
ClaimConn(t) ==
    /\ pc[t] = "idle" /\ conn[t] = NoHandle
    /\ \E e \in Claimable(cst, cunused, Conns) :
        /\ cst' = [cst EXCEPT ![e] = "held"]
        /\ cunused' = Max(cunused, e)
        /\ cur' = [cur EXCEPT ![t] = e]
    /\ Go(t, "connOwner")
    /\ UNCHANGED <<cgen, rpool, cfld, rfld, conn, pend, opn, scp, arg, idx,
                   bnd>>

\* FILL-CONN-SLOT's CONN-OWNER! (pg.f:990); its other stores join it.
ConnOwner(t) ==
    /\ pc[t] = "connOwner"
    /\ cowner' = [cowner EXCEPT ![cur[t]] = t]
    /\ Go(t, "connStart")
    /\ UNCHANGED <<cpool, rpool, exch, rfld, conn, cur, pend, opn, scp, arg,
                   idx, bnd>>

\* A connect failing before its PGconn (STAGE, pg.f:1919; CONNECT-START,
\* pg.f:1980): RELEASE-CONN-SLOT (pg.f:1014-1016), VACATE-CONN, whose
\* MOVE-EXCHANGE stores `closed` (pg.f:1003), and POOL:RELEASE, one step.
ConnRelease(t) ==
    /\ pc[t] = "connStart"
    /\ exch' = [exch EXCEPT ![cur[t]] = "closed"]
    /\ cst' = [cst EXCEPT ![cur[t]] = Released(cgen[cur[t]])]
    /\ cur' = [cur EXCEPT ![t] = 0]
    /\ Go(t, "idle")
    /\ UNCHANGED <<cgen, cunused, rpool, cowner, rfld, conn, pend, opn, scp,
                   arg, idx, bnd>>

\* CONNECT-START's POOL:OPEN (pg.f:1984), after CONN-PG! (pg.f:1983).
ConnOpen(t) ==
    /\ pc[t] = "connStart"
    /\ LET n == cur[t] IN
        /\ cst' = [cst EXCEPT ![n] = "open"]
        /\ cgen' = [cgen EXCEPT ![n] = @ + 1]
        /\ conn' = [conn EXCEPT ![t] = [e |-> n, g |-> cgen[n] + 1]]
    /\ cur' = [cur EXCEPT ![t] = 0]
    /\ Go(t, "connMove")
    /\ UNCHANGED <<cunused, rpool, cfld, rfld, pend, opn, scp, arg, idx, bnd>>

\* CONNECT-START's MOVE-EXCHANGE to `open` (pg.f:1993).
ConnMove(t) ==
    /\ pc[t] = "connMove"
    /\ exch' = [exch EXCEPT ![conn[t].e] = "open"]
    /\ Go(t, "idle")
    /\ UNCHANGED <<cpool, rpool, cowner, rfld, conn, cur, pend, opn, scp, arg,
                   idx, bnd>>

\* ---- FINISH-SLOT (pg.f:1071), from CLOSE (pg.f:2075), ABANDON
\* (pg.f:2084), CONNECT-START's ABANDON-SLOT before its exchange moves
\* (pg.f:1989) and the connect's and statement's failures; a statement may
\* be in flight.

\* POOL:BOUNDS (pg.f:1073).
Close(t) ==
    /\ pc[t] \in {"idle", "connMove"} /\ conn[t] # NoHandle
    /\ bnd' = [bnd EXCEPT ![t] = runused]
    /\ idx' = [idx EXCEPT ![t] = 1]
    /\ Go(t, IF runused >= 1 THEN "scan" ELSE "retireConn")
    /\ UNCHANGED <<cpool, rpool, cfld, rfld, conn, cur, pend, opn, scp, arg>>

\* RES-CONN@ of each entry (pg.f:1074).
Scan(t) ==
    /\ pc[t] = "scan"
    /\ IF rconn[idx[t]] = conn[t]
       THEN Go(t, "dropOpen") /\ UNCHANGED idx
       ELSE Advance(t)
    /\ UNCHANGED <<cpool, rpool, cfld, rfld, conn, cur, pend, opn, scp, arg,
                   bnd>>

\* DROP-RESULT's POOL:OPEN? (pg.f:1062) and its RES-SCOPED@ (pg.f:1063).
DropOpen(t) ==
    /\ pc[t] = "dropOpen"
    /\ IF rst[idx[t]] = "open"
       THEN Go(t, IF rscoped[idx[t]] THEN "detach" ELSE "dropRetire")
            /\ UNCHANGED idx
       ELSE (Go(t, "dropRelease") /\ UNCHANGED idx)
    /\ UNCHANGED <<cpool, rpool, cfld, rfld, conn, cur, pend, opn, scp, arg,
                   bnd>>

\* DETACH-RES-SLOT's RES-CONN! NO-CONN (pg.f:1055), after its LIB-CLEAR.
Detach(t) ==
    /\ pc[t] = "detach"
    /\ rconn' = [rconn EXCEPT ![idx[t]] = NoConn]
    /\ Advance(t)
    /\ UNCHANGED <<cpool, rpool, cfld, rowner, rscoped, rhandle, of, conn, cur,
                   pend, opn, scp, arg, bnd>>

\* The held result's RELEASE-RES-SLOT (pg.f:1062, 1044-1046): VACATE-RES and
\* POOL:RELEASE, one step.
DropRelease(t) ==
    /\ pc[t] = "dropRelease"
    /\ VacateRes(idx[t])
    /\ ReleaseRes(idx[t], rgen[idx[t]])
    /\ Advance(t)
    /\ UNCHANGED <<cpool, rgen, runused, cfld, rowner, rhandle, of, conn, cur,
                   pend, opn, scp, arg, bnd>>

\* DROP-RESULT's RETIRE-RES-SLOT by RES-HANDLE@ (pg.f:1065), after its
\* LIB-CLEAR.
DropRetire(t) ==
    /\ pc[t] = "dropRetire"
    /\ LET h == rhandle[idx[t]] IN
        /\ opn' = [opn EXCEPT ![t] = @ \ {h}]
        /\ RetireRes(h)
    /\ Advance(t)
    /\ UNCHANGED <<cpool, runused, cfld, rowner, rhandle, of, conn, cur, pend,
                   scp, arg, bnd>>

\* FINISH-SLOT's RETIRE-CONN-SLOT (pg.f:1079, 1009-1010) on a hit:
\* POOL:RETIRE's winning atomic-cas, its hit's VACATE-CONN, whose
\* MOVE-EXCHANGE stores `closed` (pg.f:1003), and its END-USE, the last,
\* which RELEASEs, one step.
RetireConn(t) ==
    /\ pc[t] = "retireConn"
    /\ LET h == conn[t] IN
        /\ CHit(h)
        /\ cgen' = [cgen EXCEPT ![h.e] = @ + 1]
        /\ cst' = [cst EXCEPT ![h.e] = Released(cgen[h.e] + 1)]
        /\ exch' = [exch EXCEPT ![h.e] = "closed"]
    /\ conn' = [conn EXCEPT ![t] = NoHandle]
    /\ pend' = [pend EXCEPT ![t] = 0]
    /\ idx' = [idx EXCEPT ![t] = 0]
    /\ bnd' = [bnd EXCEPT ![t] = 0]
    /\ Go(t, "idle")
    /\ UNCHANGED <<cunused, rpool, cowner, rfld, cur, opn, scp, arg>>

\* ---- A statement

\* CLAIM-RES-SLOT's POOL:CLAIM (pg.f:898), from CLAIM-STATEMENT (pg.f:1611)
\* and the sends (pg.f:1657, 1675, 1686, 1716).
ClaimRes(t) ==
    /\ pc[t] = "idle" /\ conn[t] # NoHandle /\ pend[t] = 0
    /\ \E i \in Claimable(rst, runused, Results) :
        /\ rst' = [rst EXCEPT ![i] = "held"]
        /\ rby' = [rby EXCEPT ![i] = t]
        /\ runused' = Max(runused, i)
        /\ of' = [of EXCEPT ![i] = conn[t]]
        /\ pend' = [pend EXCEPT ![t] = i]
    /\ Go(t, "arm")
    /\ UNCHANGED <<cpool, rgen, cfld, rowner, rconn, rscoped, rhandle, conn,
                   cur, opn, scp, arg, idx, bnd>>

\* ARM-QUERY's RES-CONN! (pg.f:1350), from every send (pg.f:1627, 1643, 1659,
\* 1676, 1687, 1717); the send then goes out or fails. A failed send's
\* CONN-LOST (SEND-FAILED, pg.f:1616-1618) is Close with this result pending.
Arm(t) ==
    /\ pc[t] = "arm"
    /\ rconn' = [rconn EXCEPT ![pend[t]] = conn[t]]
    /\ Go(t, "idle")
    /\ UNCHANGED <<cpool, rpool, cfld, rowner, rscoped, rhandle, of, conn, cur,
                   pend, opn, scp, arg, idx, bnd>>

\* QUERY-DONE (pg.f:1357-1363): its own stores, then FILL-RES-SLOT.
QueryDone(t) ==
    /\ pc[t] = "idle" /\ pend[t] # 0
    /\ Go(t, FillOrder[1])
    /\ UNCHANGED <<cpool, rpool, cfld, rfld, conn, cur, pend, opn, scp, arg,
                   idx, bnd>>

\* FILL-RES-SLOT's RES-PG! and RES-OWNER! (pg.f:1021-1022).
ResOwner(t) ==
    /\ pc[t] = "fillOwner"
    /\ rowner' = [rowner EXCEPT ![pend[t]] = t]
    /\ Go(t, NextFill("fillOwner"))
    /\ UNCHANGED <<cpool, rpool, cfld, rconn, rscoped, rhandle, of, conn, cur,
                   pend, opn, scp, arg, idx, bnd>>

\* FILL-RES-SLOT's POOL:OPEN (pg.f:1024).
ResOpen(t) ==
    /\ pc[t] = "fillOpen"
    /\ LET i == pend[t] IN
        /\ rst' = [rst EXCEPT ![i] = "open"]
        /\ rgen' = [rgen EXCEPT ![i] = @ + 1]
        /\ arg' = [arg EXCEPT ![t] = [e |-> i, g |-> rgen[i] + 1]]
    /\ Go(t, NextFill("fillOpen"))
    /\ UNCHANGED <<cpool, rby, runused, cfld, rfld, conn, cur, pend, opn, scp,
                   idx, bnd>>

\* FILL-RES-SLOT's RES-HANDLE ! (pg.f:1025).
ResHandle(t) ==
    /\ pc[t] = "fillHandle"
    /\ rhandle' = [rhandle EXCEPT ![pend[t]] = arg[t]]
    /\ opn' = [opn EXCEPT ![t] = @ \cup {arg[t]}]
    /\ pend' = [pend EXCEPT ![t] = 0]
    /\ arg' = [arg EXCEPT ![t] = NoHandle]
    /\ Go(t, "idle")
    /\ UNCHANGED <<cpool, rpool, cfld, rowner, rconn, rscoped, of, conn, cur,
                   scp, idx, bnd>>

\* ---- A result

\* SCOPE-ENTER's RES-SCOPED! (pg.f:1816), with its RES-OUTER! and SCOPE-HEAD.
ScopeEnter(t) ==
    /\ pc[t] = "idle" /\ scp[t] = NoHandle
    /\ \E h \in opn[t] :
        /\ rscoped' = [rscoped EXCEPT ![h.e] = TRUE]
        /\ opn' = [opn EXCEPT ![t] = @ \ {h}]
        /\ scp' = [scp EXCEPT ![t] = h]
    /\ UNCHANGED <<cpool, rpool, cfld, rowner, rconn, rhandle, of, pc, conn,
                   cur, pend, arg, idx, bnd>>

\* CLEAR-SLOT's RETIRE-RES-SLOT (pg.f:1699).
Clear(t) ==
    /\ pc[t] = "idle"
    /\ \E h \in opn[t] :
        /\ opn' = [opn EXCEPT ![t] = @ \ {h}]
        /\ RetireRes(h)
    /\ UNCHANGED <<cpool, runused, cfld, rowner, rhandle, of, pc, conn, cur,
                   pend, scp, arg, idx, bnd>>

\* SCOPE-LEAVE's RETIRE-RES-SLOT (pg.f:1827).
ScopeLeave(t) ==
    /\ pc[t] = "idle" /\ scp[t] # NoHandle
    /\ scp' = [scp EXCEPT ![t] = NoHandle]
    /\ RetireRes(scp[t])
    /\ UNCHANGED <<cpool, runused, cfld, rowner, rhandle, of, pc, conn, cur,
                   pend, opn, arg, idx, bnd>>

\* ---- A lookup of any handle

\* CONN-SLOT's and LIVE?'s POOL:FIND (pg.f:874, 2009, 857); a miss throws
\* or answers false, writing nothing.
FindConn(t) ==
    /\ pc[t] = "idle"
    /\ \E h \in CHandles : CHit(h) /\ arg' = [arg EXCEPT ![t] = h]
    /\ Go(t, "connLook")
    /\ UNCHANGED <<cpool, rpool, cfld, rfld, conn, cur, pend, opn, scp, idx,
                   bnd>>

\* CONN-SLOT's and LIVE?'s CONN-OWNER@ (pg.f:875, 2010).
ConnLook(t) ==
    /\ pc[t] = "connLook"
    /\ IF cowner[arg[t].e] = t
       THEN Go(t, "connOk") /\ UNCHANGED arg
       ELSE Go(t, "idle") /\ arg' = [arg EXCEPT ![t] = NoHandle]
    /\ UNCHANGED <<cpool, rpool, cfld, rfld, conn, cur, pend, opn, scp, idx,
                   bnd>>

\* RESULT-SLOT's POOL:FIND (pg.f:891, 864), after its sign test (pg.f:890).
FindRes(t) ==
    /\ pc[t] = "idle"
    /\ \E h \in RHandles : RHit(h) /\ arg' = [arg EXCEPT ![t] = h]
    /\ Go(t, "resLook")
    /\ UNCHANGED <<cpool, rpool, cfld, rfld, conn, cur, pend, opn, scp, idx,
                   bnd>>

\* RESULT-SLOT's RES-OWNER@ (pg.f:892).
ResLook(t) ==
    /\ pc[t] = "resLook"
    /\ IF rowner[arg[t].e] = t
       THEN Go(t, "resOk") /\ UNCHANGED arg
       ELSE Go(t, "idle") /\ arg' = [arg EXCEPT ![t] = NoHandle]
    /\ UNCHANGED <<cpool, rpool, cfld, rfld, conn, cur, pend, opn, scp, idx,
                   bnd>>

\* The accepted lookup returns.
Accepted(t) ==
    /\ pc[t] \in {"connOk", "resOk"}
    /\ arg' = [arg EXCEPT ![t] = NoHandle]
    /\ Go(t, "idle")
    /\ UNCHANGED <<cpool, rpool, cfld, rfld, conn, cur, pend, opn, scp, idx,
                   bnd>>

Quiet(t) ==
    /\ pc[t] = "idle" /\ conn[t] = NoHandle /\ scp[t] = NoHandle
    /\ opn[t] = {} /\ pend[t] = 0

\* Every task quiet: a final state, not a deadlock, once every entry is spent.
Terminated == (\A t \in Tasks : Quiet(t)) /\ UNCHANGED vars

Next ==
    \/ \E t \in Tasks :
        \/ ClaimConn(t) \/ ConnOwner(t) \/ ConnRelease(t) \/ ConnOpen(t)
        \/ ConnMove(t)
        \/ Close(t) \/ Scan(t) \/ DropOpen(t) \/ Detach(t) \/ DropRelease(t)
        \/ DropRetire(t) \/ RetireConn(t)
        \/ ClaimRes(t) \/ Arm(t)
        \/ QueryDone(t) \/ ResOwner(t) \/ ResOpen(t) \/ ResHandle(t)
        \/ ScopeEnter(t) \/ Clear(t) \/ ScopeLeave(t)
        \/ FindConn(t) \/ ConnLook(t) \/ FindRes(t) \/ ResLook(t)
        \/ Accepted(t)
    \/ Terminated

Spec == Init /\ [][Next]_vars

Handle == {NoHandle} \cup CHandles \cup RHandles
Places == {"idle", "connOwner", "connStart", "connMove",
           "scan", "dropOpen", "detach", "dropRelease", "dropRetire",
           "retireConn", "arm", "fillOwner", "fillOpen", "fillHandle",
           "connLook", "connOk", "resLook", "resOk"}

TypeOK ==
    /\ cst \in [CEnt -> States] /\ rst \in [REnt -> States]
    /\ cgen \in [CEnt -> 0..GenMax + 1] /\ rgen \in [REnt -> 0..GenMax + 1]
    /\ rby \in [REnt -> Tasks \cup {None}]
    /\ cunused \in 0..Conns /\ runused \in 0..Results
    /\ cowner \in [CEnt -> Tasks \cup {None}]
    /\ exch \in [CEnt -> {"closed", "open"}]
    /\ rowner \in [REnt -> Tasks \cup {None}]
    /\ rconn \in [REnt -> {NoHandle, NoConn} \cup CHandles]
    /\ rscoped \in [REnt -> BOOLEAN]
    /\ rhandle \in [REnt -> {NoHandle} \cup RHandles]
    /\ of \in [REnt -> {NoHandle} \cup CHandles]
    /\ pc \in [Tasks -> Places]
    /\ conn \in [Tasks -> {NoHandle} \cup CHandles]
    /\ cur \in [Tasks -> 0..Conns]
    /\ pend \in [Tasks -> 0..Results]
    /\ opn \in [Tasks -> SUBSET RHandles]
    /\ scp \in [Tasks -> {NoHandle} \cup RHandles]
    /\ arg \in [Tasks -> Handle]
    /\ idx \in [Tasks -> 0..Results + 1]
    /\ bnd \in [Tasks -> 0..Results]

\* CONN-SLOT and LIVE? accept a handle, and RESULT-SLOT accepts one, only
\* for the task holding that entry open with that generation.
AcceptOwn ==
    \A t \in Tasks :
        LET h == arg[t] IN
        /\ pc[t] = "connOk" => arg[t] = conn[t] /\ CHit(arg[t])
        /\ pc[t] = "resOk" =>
               rst[h.e] = "open" /\ rgen[h.e] = h.g /\ rby[h.e] = t

\* Every claimed connection entry's exchange reads `closed`, the premise
\* Pg.tla's Claim takes.
ClaimedClosed == \A e \in CEnt : cst[e] = "held" => exch[e] = "closed"

\* FINISH-SLOT drops only results the closing task holds for the connection
\* it closes, its retires hit, and it leaves none of them held or open but a
\* detached scoped one.
FinishOwn ==
    \A t \in Tasks :
        /\ pc[t] = "dropOpen" =>
               LET i == idx[t] IN
               rby[i] = t /\ rst[i] \in {"held", "open"} /\ of[i] = conn[t]
        /\ pc[t] = "retireConn" =>
               \A i \in REnt :
                   rst[i] \in {"held", "open"} /\ of[i] = conn[t] =>
                       rst[i] = "open" /\ rscoped[i] /\ rconn[i] = NoConn
        /\ pc[t] = "dropRetire" => RHit(rhandle[idx[t]])
        /\ pc[t] = "retireConn" => CHit(conn[t])

\* A scope's result stays open with its generation until SCOPE-LEAVE retires it.
ScopeOpen == \A t \in Tasks : scp[t] # NoHandle => RHit(scp[t])

\* Once every task is idle with its connection closed and no scope open, no
\* connection or result entry is held or open.
NoLeak ==
    (\A t \in Tasks :
        pc[t] = "idle" /\ conn[t] = NoHandle /\ scp[t] = NoHandle) =>
        /\ \A e \in CEnt : cst[e] \notin {"held", "open"}
        /\ \A i \in REnt : rst[i] \notin {"held", "open"}
=============================================================================
