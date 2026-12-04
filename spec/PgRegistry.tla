----------------------------- MODULE PgRegistry -----------------------------
(* PG's connection and result tables (src/lib/pg.f) as tasks claim, open,  *)
(* look up, finish and retire their rows. Both tables have one shape, so a *)
(* row here stands for a row of either: a row opened as a connection reads *)
(* conn = NoConn, one opened as a result names its task's connection row   *)
(* by conn. A table is SEGMENTS segment cells; segment s holds             *)
(* ROWS_FIRST * 2^s rows and is mapped by the first claim whose scan finds *)
(* it empty with every earlier row taken. A row's gen counts its           *)
(* occupancies: even while free or claimed, odd while open; a retire that  *)
(* passes GMAX leaves the row spent, live for ever and never claimed.      *)
(*                                                                         *)
(* Each step below is one atomic step of an interleaving. A row's live is  *)
(* claimed by atomic-cas 0 -> 1 and freed by atomic!, and read by atomic@; *)
(* gen is written by atomic! and read by atomic@; a segment cell is moved  *)
(* 0 -> address by atomic-cas and read by atomic@. Every other field is    *)
(* one aligned cell, so a plain read answers its old or new value. A       *)
(* failed atomic-cas changes nothing, so only the winning one changes the  *)
(* table. On arm64 atomic-cas is CASAL, atomic! STLR and atomic@ LDAR,     *)
(* and ARMv8 orders a load-acquire after every earlier store-release of    *)
(* the same thread (the Arm ARM, B2.3, "Load-Acquire, Store-Release":      *)
(* RCsc). On x86-64 atomic-cas is lock cmpxchg and atomic! xchg, both full *)
(* barriers, and atomic@ a plain load, which TSO keeps after every earlier *)
(* locked store. So: the owner a plain store writes before gen's release   *)
(* store is seen by every lookup whose acquire read that gen, and the      *)
(* lookup's read of owner comes after it; the fields a retire writes       *)
(* before live's release store are seen by the claim whose atomic-cas      *)
(* acquires live; and a segment's rows, written before the atomic-cas      *)
(* that installs it, are seen by every task that reads the cell. A fresh   *)
(* segment is zeroed, then GROW stores FreshConn into each row's conn,     *)
(* then it is installed; a row of a segment not installed is never read or *)
(* written (MappedReads), so Init's rows stand for that fresh content and  *)
(* Install only moves the cell. The loser of an Install frees its segment, *)
(* which nothing could name, and scans the winner's.                       *)
(*                                                                         *)
(* RetStore is a retire's stores before live's: exch, conn and gen. Other  *)
(* tasks read gen (lookups) and conn (FinishScan), each read alone, and a  *)
(* row's conn is never the scanning task's connection while another task   *)
(* holds the row, so the order of these stores changes no outcome and they *)
(* are one step. Unclaim is a retire of a result row claimed and not       *)
(* filled: its stores before live's leave conn NoConn and gen even, so it  *)
(* is one step. FINISH-SLOT scans the result table alone, so FinishScan    *)
(* passes a row claimed in the connection table (tab). It reads a          *)
(* segment's cell and then each of its rows' live: a cell is never emptied *)
(* and no row the scanning task holds is in a segment it read empty, so    *)
(* the cell's read joins each live's.                                      *)
(*                                                                         *)
(* A result claim runs on to its fill or its release with no other step of *)
(* the claiming task between them, while every other task's steps          *)
(* interleave; the claiming task's own steps in that window are left out.  *)
(* A scoped result's detach, which keeps the row until its scope retires   *)
(* it, and CANCEL's use of the row NAMED-SLOT answers are left out.        *)
EXTENDS Integers

(* Tasks: the tasks; None: no task. ROWS_FIRST: rows of segment 0.         *)
(* SEGMENTS: segment cells of a table. GMAX: the largest generation a      *)
(* handle carries, GENERATION-MAX in the code; odd.                        *)
CONSTANTS Tasks, None, ROWS_FIRST, SEGMENTS, GMAX

NoConn == -1
FreshConn == NoConn
Segs == 0..(SEGMENTS - 1)
SegStart(s) == ROWS_FIRST * (2^s - 1)
SegEnd(s) == SegStart(s + 1) - 1
Rows == 0..(SegStart(SEGMENTS) - 1)
SegOf(r) == CHOOSE s \in Segs : SegStart(s) <= r /\ r <= SegEnd(s)
Gens == 0..(GMAX + 1)
Handles == 0..GMAX
Odd(g) == g % 2 = 1

(* seg: each segment cell, 1 once installed. live, gen, owner, exch, conn: *)
(* each row's fields; exch is a connection's exchange, "other" for any     *)
(* tag but closed. pc: what each task is doing. History the code does not  *)
(* hold: holder, the task whose atomic-cas claimed the row, None while it  *)
(* is free or spent; use, what the row is: "free", "claimed" (claimed, not *)
(* yet opened or filled), "conn" or "res" (open), "retiring" (between      *)
(* RetStore and RetLive), "spent"; given, the generations each row's opens *)
(* have handed out; tab, the table the row is claimed in, "conn" or       *)
(* "res", "none" while it is free or spent.                                *)
VARIABLES seg, live, gen, owner, exch, conn, pc, holder, use, given, tab
vars == <<seg, live, gen, owner, exch, conn, pc, holder, use, given, tab>>

(* A task's pc: at, its step; r, the row it works on; s, the segment its   *)
(* claim scans; g, the generation a lookup's handle carries; k, a          *)
(* retire's continuation ("one", "conn", "scan"); c, the connection a      *)
(* result claim or a close is for, NoConn for a connection claim; i, a     *)
(* close's scan row.                                                       *)
Idle == [at |-> "idle", r |-> 0, s |-> 0, g |-> 0, k |-> "", c |-> NoConn,
         i |-> 0]

Claiming == {"seg", "map", "install", "scan"}

TypeOK ==
    /\ seg \in [Segs -> {0, 1}]
    /\ live \in [Rows -> {0, 1}]
    /\ gen \in [Rows -> Gens]
    /\ owner \in [Rows -> Tasks \cup {None}]
    /\ exch \in [Rows -> {"closed", "other"}]
    /\ conn \in [Rows -> Rows \cup {NoConn}]
    /\ holder \in [Rows -> Tasks \cup {None}]
    /\ use \in [Rows -> {"free", "claimed", "conn", "res", "retiring",
                         "spent"}]
    /\ given \in [Rows -> SUBSET (1..GMAX)]
    /\ tab \in [Rows -> {"none", "conn", "res"}]
    /\ \A t \in Tasks :
        /\ pc[t].r \in Rows /\ pc[t].s \in Segs /\ pc[t].g \in Gens
        /\ pc[t].c \in Rows \cup {NoConn} /\ pc[t].i \in Rows

Init ==
    /\ seg = [s \in Segs |-> 0]
    /\ live = [r \in Rows |-> 0]
    /\ gen = [r \in Rows |-> 0]
    /\ owner = [r \in Rows |-> None]
    /\ exch = [r \in Rows |-> "closed"]
    /\ conn = [r \in Rows |-> FreshConn]
    /\ pc = [t \in Tasks |-> Idle]
    /\ holder = [r \in Rows |-> None]
    /\ use = [r \in Rows |-> "free"]
    /\ given = [r \in Rows |-> {}]
    /\ tab = [r \in Rows |-> "none"]

At(t, a) == pc' = [pc EXCEPT ![t].at = a]
Done(t) == pc' = [pc EXCEPT ![t] = Idle]

(* ---- A claim: CLAIM-CONN-SLOT, or CLAIM-RES-SLOT for connection c.      *)

ClaimStart(t, c) ==
    /\ pc[t].at = "idle"
    /\ c # NoConn => holder[c] = t /\ use[c] = "conn"
    /\ pc' = [pc EXCEPT ![t] = [Idle EXCEPT !.at = "seg", !.c = c]]
    /\ UNCHANGED <<seg, live, gen, owner, exch, conn, holder, use, given, tab>>

(* atomic@ of segment s's cell. *)
SegRead(t) ==
    LET s == pc[t].s IN
    /\ pc[t].at = "seg"
    /\ pc' = [pc EXCEPT ![t].at = IF seg[s] = 1 THEN "scan" ELSE "map",
                        ![t].r = SegStart(s)]
    /\ UNCHANGED <<seg, live, gen, owner, exch, conn, holder, use, given, tab>>

(* GROW maps a zeroed segment and fills it, private to the task. *)
Map(t) ==
    /\ pc[t].at = "map"
    /\ At(t, "install")
    /\ UNCHANGED <<seg, live, gen, owner, exch, conn, holder, use, given, tab>>

(* SEG-INSTALL: atomic-cas of the cell 0 -> the fresh segment. *)
Install(t) ==
    LET s == pc[t].s IN
    /\ pc[t].at = "install"
    /\ seg' = [seg EXCEPT ![s] = 1]
    /\ At(t, "scan")
    /\ UNCHANGED <<live, gen, owner, exch, conn, holder, use, given, tab>>

(* atomic-cas of row r's live 0 -> 1; a loss moves to the next row, the    *)
(* next segment, or past the last one E-CAPACITY.                          *)
ScanCas(t) ==
    LET r == pc[t].r
        s == pc[t].s
    IN
    /\ pc[t].at = "scan"
    /\ IF live[r] = 0
       THEN /\ live' = [live EXCEPT ![r] = 1]
            /\ holder' = [holder EXCEPT ![r] = t]
            /\ use' = [use EXCEPT ![r] = "claimed"]
            /\ tab' = [tab EXCEPT ![r] = IF pc[t].c = NoConn THEN "conn"
                                                            ELSE "res"]
            /\ At(t, "claimed")
       ELSE /\ UNCHANGED <<live, holder, use, tab>>
            /\ IF r < SegEnd(s) THEN pc' = [pc EXCEPT ![t].r = r + 1]
               ELSE IF s + 1 < SEGMENTS
               THEN pc' = [pc EXCEPT ![t].at = "seg", ![t].s = s + 1]
               ELSE Done(t)
    /\ UNCHANGED <<seg, gen, owner, exch, conn, given>>

ClaimStep(t) == SegRead(t) \/ Map(t) \/ Install(t) \/ ScanCas(t)

(* ---- Opening: OPEN-CONN-SLOT, or FILL-RES-SLOT: the owner, then the     *)
(* generation, then a result's connection. A connection's exchange leaves  *)
(* closed with its generation: CONNECT-START's move comes later, and only  *)
(* ClaimedClosed reads exch.                                               *)

OpenOwner(t) ==
    LET r == pc[t].r IN
    /\ pc[t].at = "claimed"
    /\ owner' = [owner EXCEPT ![r] = t]
    /\ At(t, "owned")
    /\ UNCHANGED <<seg, live, gen, exch, conn, holder, use, given, tab>>

OpenGen(t) ==
    LET r == pc[t].r
        c == pc[t].c
    IN
    /\ pc[t].at = "owned"
    /\ gen' = [gen EXCEPT ![r] = gen[r] + 1]
    /\ given' = [given EXCEPT ![r] = given[r] \cup {gen[r] + 1}]
    /\ use' = [use EXCEPT ![r] = IF c = NoConn THEN "conn" ELSE "res"]
    /\ exch' = IF c = NoConn THEN [exch EXCEPT ![r] = "other"] ELSE exch
    /\ IF c = NoConn THEN Done(t) ELSE At(t, "genned")
    /\ UNCHANGED <<seg, live, owner, conn, holder, tab>>

OpenConn(t) ==
    LET r == pc[t].r IN
    /\ pc[t].at = "genned"
    /\ conn' = [conn EXCEPT ![r] = pc[t].c]
    /\ Done(t)
    /\ UNCHANGED <<seg, live, gen, owner, exch, holder, use, given, tab>>

(* RETIRE-RES-SLOT on a result row claimed and not filled. *)
Unclaim(t) ==
    LET r == pc[t].r IN
    /\ pc[t].at = "claimed"
    /\ pc[t].c # NoConn
    /\ live' = [live EXCEPT ![r] = 0]
    /\ holder' = [holder EXCEPT ![r] = None]
    /\ use' = [use EXCEPT ![r] = "free"]
    /\ Done(t)
    /\ tab' = [tab EXCEPT ![r] = "none"]
    /\ UNCHANGED <<seg, gen, owner, exch, conn, given>>

(* ---- Retiring: CLEAR of one result, or CLOSE's FINISH-SLOT, which       *)
(* retires the connection's results and then the connection.               *)

Clear(t, r) ==
    /\ pc[t].at = "idle"
    /\ holder[r] = t /\ use[r] = "res"
    /\ pc' = [pc EXCEPT ![t] = [Idle EXCEPT !.at = "rstore", !.r = r,
                                            !.k = "one"]]
    /\ UNCHANGED <<seg, live, gen, owner, exch, conn, holder, use, given, tab>>

Close(t, c) ==
    /\ pc[t].at = "idle"
    /\ holder[c] = t /\ use[c] = "conn"
    /\ pc' = [pc EXCEPT ![t] = [Idle EXCEPT !.at = "flive", !.c = c]]
    /\ UNCHANGED <<seg, live, gen, owner, exch, conn, holder, use, given, tab>>

(* The scan's next row, or past the last the connection's own retire. *)
ScanNext(t) ==
    IF pc[t].i + 1 \in Rows
    THEN pc' = [pc EXCEPT ![t].at = "flive", ![t].i = pc[t].i + 1]
    ELSE pc' = [pc EXCEPT ![t].at = "rstore", ![t].r = pc[t].c,
                          ![t].k = "conn"]

FinishLive(t) ==
    LET i == pc[t].i IN
    /\ pc[t].at = "flive"
    /\ IF seg[SegOf(i)] = 1 /\ live[i] = 1 /\ tab[i] # "conn"
       THEN At(t, "fconn") ELSE ScanNext(t)
    /\ UNCHANGED <<seg, live, gen, owner, exch, conn, holder, use, given, tab>>

FinishConn(t) ==
    LET i == pc[t].i IN
    /\ pc[t].at = "fconn"
    /\ IF conn[i] = pc[t].c
       THEN pc' = [pc EXCEPT ![t].at = "rstore", ![t].r = i, ![t].k = "scan"]
       ELSE ScanNext(t)
    /\ UNCHANGED <<seg, live, gen, owner, exch, conn, holder, use, given, tab>>

RetStore(t) ==
    LET r == pc[t].r IN
    /\ pc[t].at = "rstore"
    /\ exch' = [exch EXCEPT ![r] = "closed"]
    /\ conn' = [conn EXCEPT ![r] = NoConn]
    /\ gen' = [gen EXCEPT ![r] = gen[r] + 1]
    /\ use' = [use EXCEPT ![r] = "retiring"]
    /\ At(t, "rlive")
    /\ UNCHANGED <<seg, live, owner, holder, given, tab>>

(* live's release store of 0, unless the row is spent. *)
RetLive(t) ==
    LET r == pc[t].r IN
    /\ pc[t].at = "rlive"
    /\ IF gen[r] > GMAX
       THEN /\ use' = [use EXCEPT ![r] = "spent"]
            /\ UNCHANGED live
       ELSE /\ live' = [live EXCEPT ![r] = 0]
            /\ use' = [use EXCEPT ![r] = "free"]
    /\ holder' = [holder EXCEPT ![r] = None]
    /\ IF pc[t].k = "scan" THEN ScanNext(t) ELSE Done(t)
    /\ tab' = [tab EXCEPT ![r] = "none"]
    /\ UNCHANGED <<seg, gen, owner, exch, conn, given>>

(* ---- Lookups of any handle (g, r), forged ones included, whose         *)
(* generation is at most GMAX, as HANDLE-GEN's is: CONN-SLOT's reads of    *)
(* live, gen and owner. NAMED-SLOT's are its first two: it answers the row *)
(* where CONN-SLOT reaches lkowner. LookSeg rejects an even generation, 0  *)
(* included, as the handle's own test, and reads the row's segment cell    *)
(* (ROW-ADDR).                                                             *)

LookStart(t, g, r) ==
    /\ pc[t].at = "idle"
    /\ pc' = [pc EXCEPT ![t] = [Idle EXCEPT !.at = "lkseg", !.g = g,
                                            !.r = r]]
    /\ UNCHANGED <<seg, live, gen, owner, exch, conn, holder, use, given, tab>>

LookSeg(t) ==
    /\ pc[t].at = "lkseg"
    /\ IF ~Odd(pc[t].g) \/ seg[SegOf(pc[t].r)] = 0
       THEN Done(t) ELSE At(t, "lklive")
    /\ UNCHANGED <<seg, live, gen, owner, exch, conn, holder, use, given, tab>>

LookLive(t) ==
    /\ pc[t].at = "lklive"
    /\ IF live[pc[t].r] = 0 THEN Done(t) ELSE At(t, "lkgen")
    /\ UNCHANGED <<seg, live, gen, owner, exch, conn, holder, use, given, tab>>

LookGen(t) ==
    /\ pc[t].at = "lkgen"
    /\ IF gen[pc[t].r] # pc[t].g THEN Done(t)
       ELSE At(t, "lkowner")
    /\ UNCHANGED <<seg, live, gen, owner, exch, conn, holder, use, given, tab>>

LookOwner(t) ==
    /\ pc[t].at = "lkowner"
    /\ IF owner[pc[t].r] # t THEN Done(t) ELSE At(t, "accepted")
    /\ UNCHANGED <<seg, live, gen, owner, exch, conn, holder, use, given, tab>>

Accepted(t) ==
    /\ pc[t].at = "accepted"
    /\ Done(t)
    /\ UNCHANGED <<seg, live, gen, owner, exch, conn, holder, use, given, tab>>

Next ==
    \E t \in Tasks :
        \/ \E c \in Rows \cup {NoConn} : ClaimStart(t, c)
        \/ ClaimStep(t)
        \/ OpenOwner(t) \/ OpenGen(t) \/ OpenConn(t) \/ Unclaim(t)
        \/ \E r \in Rows : Clear(t, r) \/ Close(t, r)
        \/ FinishLive(t) \/ FinishConn(t) \/ RetStore(t) \/ RetLive(t)
        \/ \E g \in Handles, r \in Rows : LookStart(t, g, r)
        \/ LookSeg(t) \/ LookLive(t) \/ LookGen(t) \/ LookOwner(t)
        \/ Accepted(t)

(* A claim's steps run on once begun; a task's other steps are its        *)
(* caller's choice.                                                        *)
Fairness == \A t \in Tasks : WF_vars(ClaimStep(t))

Spec == Init /\ [][Next]_vars /\ Fairness

(* ---- Properties                                                        *)

(* A claimed row is claimed again only after it is freed: no atomic-cas    *)
(* wins a row another task holds.                                          *)
OneClaimer ==
    [][\A r \in Rows :
           holder[r] # None => holder'[r] \in {holder[r], None}]_vars

(* Rows never leave: an installed segment stays installed. *)
RowsStay == [][\A s \in Segs : seg[s] = 1 => seg'[s] = 1]_vars

(* A row's generation is odd exactly while it is open. *)
OddIsOpen == \A r \in Rows : Odd(gen[r]) <=> use[r] \in {"conn", "res"}

(* No open hands out a generation an earlier open of the row handed out, *)
(* so a handle names one occupancy.                                        *)
HandleNamesOne ==
    [][\A r \in Rows :
           (use'[r] # use[r] /\ use'[r] \in {"conn", "res"})
               => gen'[r] \notin given[r]]_vars

(* CONN-SLOT accepts (g, r) for t only while t holds r open with gen g. *)
AcceptOwn ==
    \A t \in Tasks :
        pc[t].at = "accepted"
            => /\ holder[pc[t].r] = t
               /\ use[pc[t].r] \in {"conn", "res"}
               /\ gen[pc[t].r] = pc[t].g

(* Neither lookup accepts an even or spent generation. *)
AcceptOdd ==
    \A t \in Tasks :
        pc[t].at \in {"lkowner", "accepted"} => Odd(pc[t].g) /\ pc[t].g <= GMAX

(* Every claimed row reads exch = closed: Pg.tla's Claim takes this. *)
ClaimedClosed == \A r \in Rows : use[r] = "claimed" => exch[r] = "closed"

(* FinishScan retires only the task's own filled results of the           *)
(* connection it closes: never a half-claimed row or another connection's  *)
(* result.                                                                 *)
FinishOwn ==
    \A t \in Tasks :
        (pc[t].at = "rstore" /\ pc[t].k = "scan")
            => /\ holder[pc[t].r] = t
               /\ use[pc[t].r] = "res"
               /\ conn[pc[t].r] = pc[t].c

(* No step reads a row of a segment not installed. *)
MappedReads ==
    \A t \in Tasks :
        /\ pc[t].at \in {"scan", "lklive", "lkgen", "lkowner"}
               => seg[SegOf(pc[t].r)] = 1
        /\ pc[t].at = "fconn" => seg[SegOf(pc[t].i)] = 1

(* A claim ends: it answers a row or throws past the last segment. *)
ClaimEnds == \A t \in Tasks : pc[t].at \in Claiming ~> pc[t].at \notin Claiming
=============================================================================
