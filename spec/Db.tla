---- MODULE Db ----
EXTENDS Integers, FiniteSets, DbCommitTable
CONSTANTS Readers, Writes, Compactions, Mutant
ASSUME Mutant \in {"none", "dbfree", "leak", "anyfile", "nocap", "late", "nobound",
                    "replace", "rootfirst",
                    "earlyack", "unsyncedsel", "keptlock", "repin", "noreach"}
Slots == 0..2
Slot(g) == IF g = 0 THEN 0 ELSE IF g % 2 = 1 THEN 1 ELSE 2
\* Version numbers stand for an entire immutable reachable graph, not its pages.
VARIABLES phase, selected, durableSel, root, durableRoot, data, shadow,
          done, stage, pins, tok, hfile, hmap, hcend, wmap, wfile, wend, dbmap, maps,
          ino, fend, fsize
rvars == <<stage,pins,tok,hfile,hmap,hcend>>
wvars == <<wmap,wfile,wend>>
mapvars == <<dbmap,maps>>
hvars == <<rvars,wvars,mapvars>>
filevars == <<ino,fend,fsize>>
vars == <<phase,selected,durableSel,root,durableRoot,data,shadow,done,hvars,filevars>>
core == <<phase,selected,durableSel,root,durableRoot,data,shadow,done>>
NoPin == -1
\* A pages file is an inode; a slot's path names one, ino[s]. The OS reuses
\* an inode only when no path, descriptor or mapping holds it. The slots,
\* each handle and the database's keep hold at most one each, so a shadow
\* always finds one free. fend is a file's committed end: the ghost a map's
\* marks are checked against. fsize is the pages the file holds, past which
\* a read fails.
Inos == 1..(Cardinality(Readers) + 4)
NoIno == 0
\* The process's maps, one per pages file, found by the file's identity, so
\* a map's id is its file's inode. refs counts the handles on it and the
\* database's keep; token is the one the last PIN gave it, which orders the
\* keep only; cap is the pages its extents cover; marks the pages whose
\* checks it holds.
NoMap == 0
Gone == [refs |-> 0, token |-> 0, cap |-> 0, marks |-> {}]
\* Pages a version's root reaches; it grows with each write to a pair, and
\* the root page is the version's last.
End(v) == v + 1
Init == /\ phase = "idle" /\ selected = 0 /\ durableSel = 0
        /\ root = [s \in Slots |-> IF s = 0 THEN 0 ELSE -1]
        /\ durableRoot = root
        /\ data = [s \in Slots |-> IF s = 0 THEN {0} ELSE {}]
        /\ shadow = NoPin /\ done = 0 /\ pins = [r \in Readers |-> NoPin]
        /\ tok = [r \in Readers |-> NoPin] /\ hfile = [r \in Readers |-> NoIno]
        /\ hmap = [r \in Readers |-> NoMap]
        /\ stage = [r \in Readers |-> "none"] /\ hcend = [r \in Readers |-> 0]
        /\ wmap = NoMap /\ wfile = NoIno /\ wend = 0
        /\ dbmap = NoMap /\ maps = [i \in Inos |-> Gone]
        /\ ino = [s \in Slots |-> IF s = 0 THEN 1 ELSE NoIno]
        /\ fend = [i \in Inos |-> IF i = 1 THEN End(0) ELSE 0]
        /\ fsize = fend
Active == Slot(selected)
Durable == Slot(durableSel)
Mark(p) == /\ phase' = p
Live(m) == maps[m].refs > 0
Unref(x) == IF x.refs = 1 THEN Gone ELSE [x EXCEPT !.refs = @ - 1]
\* A file something holds: a path names it, a handle has it open or a map
\* of it lives. The OS reuses an inode nothing holds.
Held(i) == \/ \E t \in Slots : ino[t] = i
           \/ \E r \in Readers : hfile[r] = i
           \/ wfile = i \/ Live(i)
\* KIND-AT's find, under MAP-GATE: the map of file f; under "anyfile" any
\* map the process has.
Find(f) == IF Mutant = "anyfile" /\ \E i \in Inos : Live(i)
           THEN CHOOSE i \in Inos : Live(i) ELSE f
\* GROW: an extent of twice e pages when e passes the map's; under "replace"
\* growth makes a new map in its place, without its marks.
Grown(x, e) == CASE e <= x.cap \/ Mutant = "nocap" -> x
                 [] Mutant = "replace" -> [x EXCEPT !.cap = 2 * e, !.marks = {}]
                 [] OTHER -> [x EXCEPT !.cap = 2 * e]
Marked(x, e) == [x EXCEPT !.marks = @ \cup {e}]
\* The attach: map m made at twice the handle's end e if the process has
\* none, else grown to cover e; pinned for the handle.
Joined(m, e) == IF maps[m].refs = 0 THEN [Gone EXCEPT !.refs = 1, !.cap = 2 * e]
                ELSE [Grown(maps[m], e) EXCEPT !.refs = @ + 1]
\* The database stops keeping a map.
Drop(x) == CASE Mutant = "dbfree" -> Gone
             [] Mutant = "leak" -> x
             [] OTHER -> Unref(x)
\* PIN's keep, from maps x: the handle's map m gets token t; the database
\* keeps it in place of its map when it keeps none or one of an older token.
KeepIn(x, m, t) ==
  LET y == [x EXCEPT ![m].token = t]
      moves == dbmap # m /\ (dbmap = NoMap \/ Mutant = "late" \/ x[dbmap].token < t) IN
  /\ maps' = IF moves THEN [i \in Inos |-> IF i = m THEN [y[i] EXCEPT !.refs = @ + 1]
                                          ELSE IF i = dbmap THEN Drop(y[i]) ELSE y[i]]
             ELSE y
  /\ dbmap' = IF moves THEN m ELSE dbmap
\* The writer's handle closes.
WDrop == /\ wmap' = NoMap /\ wfile' = NoIno /\ wend' = 0
         /\ maps' = IF wmap = NoMap THEN maps ELSE [maps EXCEPT ![wmap] = Unref(@)]
Begin == /\ phase = "idle" /\ root[Active] < Writes
         /\ Mark("begun")
         /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,hvars,filevars>>
Stage == /\ phase = "begun" /\ Mark("staged")
         /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,hvars,filevars>>
Abort == /\ phase \in {"begun","staged"} /\ Mark("idle")
         /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,hvars,filevars>>
DataSync == /\ phase = "staged" /\ Mark("append-synced")
            /\ <<"staged", "synced", "pages-synced">> \in Lines
            /\ data' = [data EXCEPT ![Active] = @ \cup {root[Active]+1}]
            /\ fsize' = [fsize EXCEPT ![ino[Active]] = End(root[Active]+1)]
            /\ UNCHANGED <<selected,durableSel,root,durableRoot,shadow,done,hvars,ino,fend>>
RootRename == /\ phase = "append-synced" /\ Mark("root-renamed")
              /\ root' = [root EXCEPT ![Active] = @+1]
              /\ fend' = [fend EXCEPT ![ino[Active]] = End(root[Active]+1)]
              /\ UNCHANGED <<selected,durableSel,durableRoot,data,shadow,done,hvars,ino,fsize>>
RootSync == /\ phase = "root-renamed" /\ Mark("root-synced")
            /\ <<"pages-synced", "installed", "complete">> \in Lines
            /\ durableRoot' = root
            /\ UNCHANGED <<selected,durableSel,root,data,shadow,done,hvars,filevars>>
Ack == /\ phase \in IF Mutant = "earlyack" THEN {"root-renamed", "root-synced"}
                     ELSE {"root-synced"}
       /\ Mark(IF Mutant = "keptlock" THEN "root-synced" ELSE "idle")
       /\ done' = root[Active]
       /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,hvars,filevars>>
\* The collector holds the writer's lease, so no DB:WRITE handle is open;
\* RECLAIM-CURRENT's own, which attaches in its OPEN, is modelled from its
\* first page check (WCheck).
\* PICK-SHADOW finds the slot's path empty, as Retire left it, and
\* CREATE-DATA makes a new pages file there, exclusively: an inode no path,
\* descriptor or map holds.
ShadowStart == LET s == Slot(selected+1)
                   f == CHOOSE i \in Inos : ~Held(i) IN
               /\ phase = "idle" /\ selected < Compactions /\ wmap = NoMap
               /\ s # Active
               /\ Mark("shadow-copy") /\ shadow' = s
               /\ ino' = [ino EXCEPT ![s] = f]
               /\ fend' = [fend EXCEPT ![f] = 0]
               /\ fsize' = [fsize EXCEPT ![f] = 0]
               /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,done,hvars>>
ShadowDataSync == /\ phase = "shadow-copy" /\ Mark("shadow-data-synced")
                  /\ data' = [data EXCEPT ![shadow] = {root[Active]}]
                  /\ fsize' = [fsize EXCEPT ![ino[shadow]] = End(root[Active])]
                  /\ UNCHANGED <<selected,durableSel,root,durableRoot,shadow,done,hvars,ino,fend>>
ShadowRootSync == /\ phase = "shadow-data-synced" /\ Mark("shadow-root-synced")
                  /\ root' = [root EXCEPT ![shadow] = root[Active]]
                  /\ durableRoot' = root'
                  /\ fend' = [fend EXCEPT ![ino[shadow]] = End(root[Active])]
                  /\ UNCHANGED <<selected,durableSel,data,shadow,done,hvars,ino,fsize>>
\* CHECK-SHADOW's WITH-READ attaches (PIN-OWN) to the shadow file's map,
\* VERIFY marks its pages and the close drops the pin, so its marks stay
\* only where a reused handle's early attach holds that map.
Verify == LET f == ino[shadow]
              e == End(root[shadow]) IN
          /\ phase = "shadow-root-synced" /\ Mark("shadow-verified")
          /\ maps' = IF Live(f) THEN [maps EXCEPT ![f] = Marked(Grown(@, e), e)] ELSE maps
          /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,rvars,wvars,dbmap,filevars>>
\* The cutover: the database keeps the old pair's map until a PIN of the
\* new token.
SelectRename == /\ phase = "shadow-verified"
                /\ Mark(IF Mutant = "unsyncedsel" THEN "idle" ELSE "selector-renamed")
                /\ selected' = selected+1
                /\ UNCHANGED <<durableSel,root,durableRoot,data,shadow,done,hvars,filevars>>
SelectSync == /\ phase = "selector-renamed" /\ Mark("selector-synced")
              /\ durableSel' = selected
              /\ UNCHANGED <<selected,root,durableRoot,data,shadow,done,hvars,filevars>>
\* An open descriptor keeps its file's generation; unlink drops only the name.
\* RECLAIM-CURRENT's handle closes as RECLAIM ends.
Retire == /\ phase \in {"selector-synced","cleanup-ready"} /\ Mark("idle")
          /\ root' = [s \in Slots |-> IF s = Active THEN root[s] ELSE -1]
          /\ durableRoot' = [s \in Slots |-> IF s = Active THEN durableRoot[s] ELSE -1]
          /\ data' = [s \in Slots |-> IF s = Active THEN {root[s],durableRoot[s]} ELSE {}]
          /\ shadow' = NoPin
          /\ ino' = [s \in Slots |-> IF s = Active THEN ino[s] ELSE NoIno]
          /\ WDrop
          /\ UNCHANGED <<selected,durableSel,done,rvars,dbmap,fend,fsize>>
\* A reader handle's open, OPEN-SELECTED-MODE: SELECTED; the pages file at
\* the token's slot path opened, then its root file read and ADMIT-ROOT;
\* SELECTED again as the confirm; then PIN. A failed step closes the pair
\* and the retry opens again on the same handle.
Select(r) == /\ phase # "crashed" /\ (Mutant = "repin" \/ stage[r] = "none")
             /\ stage' = [stage EXCEPT ![r] = "sel"]
             /\ tok' = [tok EXCEPT ![r] = selected]
             /\ UNCHANGED <<core,pins,hfile,hmap,hcend,wvars,mapvars,filevars>>
\* The pages file at the slot path; under "rootfirst" after Record.
Open(r) == LET s == Slot(tok[r]) IN
           /\ stage[r] = IF Mutant = "rootfirst" THEN "rec" ELSE "sel"
           /\ ino[s] # NoIno
           /\ stage' = [stage EXCEPT ![r] = "data"]
           /\ hfile' = [hfile EXCEPT ![r] = ino[s]]
           /\ UNCHANGED <<core,pins,tok,hmap,hcend,wvars,mapvars,filevars>>
\* Under "rootfirst" the root record is read before the pages file opens.
Record(r) == LET s == Slot(tok[r]) IN
             /\ Mutant = "rootfirst" /\ stage[r] = "sel" /\ root[s] >= 0
             /\ stage' = [stage EXCEPT ![r] = "rec"]
             /\ pins' = [pins EXCEPT ![r] = root[s]]
             /\ UNCHANGED <<core,tok,hfile,hmap,hcend,wvars,mapvars,filevars>>
\* The root record at the slot path, which may no longer be the pages
\* file's, then ADMIT-ROOT's read of its root page from the pages file with
\* COMMITTED-END still hcend, the handle's last, which close does not
\* clear: when that covers the page, KIND-AT attaches to the file's map,
\* grown to hcend. A read past the file's size fails (PREAD-EXACT) and
\* marks nothing; one that passes marks the page in that map.
Admit(r) == LET s == Slot(tok[r])
                v == IF Mutant = "rootfirst" THEN pins[r] ELSE root[s]
                e == End(v)
                ok == e <= fsize[hfile[r]]
                m == Find(hfile[r])
                early == hcend[r] >= e /\ hmap[r] = NoMap
                x == Joined(m, hcend[r]) IN
            /\ stage[r] = "data" /\ v >= 0
            /\ stage' = [stage EXCEPT ![r] = IF ok THEN "open" ELSE "failed"]
            /\ pins' = IF ok THEN [pins EXCEPT ![r] = v] ELSE pins
            /\ hcend' = IF ok THEN [hcend EXCEPT ![r] = e] ELSE hcend
            /\ hmap' = IF early THEN [hmap EXCEPT ![r] = m] ELSE hmap
            /\ maps' = IF early THEN [maps EXCEPT ![m] = IF ok THEN Marked(x, e) ELSE x]
                       ELSE maps
            /\ UNCHANGED <<core,tok,hfile,wvars,dbmap,filevars>>
Confirm(r) == /\ stage[r] = "open" /\ selected = tok[r]
              /\ stage' = [stage EXCEPT ![r] = "confirmed"]
              /\ UNCHANGED <<core,pins,tok,hfile,hmap,hcend,wvars,mapvars,filevars>>
\* PIN under MAP-GATE: the handle attaches to its file's map, or REACHes its
\* end in the map it attached in ADMIT-ROOT, then keeps it as the
\* database's when its token is newer. Its page checks then mark up to its
\* end. Under "late" the keep moves to any token.
Map(r) == LET e == End(pins[r])
              m == IF hmap[r] = NoMap THEN Find(hfile[r]) ELSE hmap[r]
              x == IF hmap[r] = NoMap THEN Joined(m, e) ELSE Grown(maps[m], e) IN
          /\ stage[r] = "confirmed"
          /\ stage' = [stage EXCEPT ![r] = "pinned"]
          /\ hmap' = [hmap EXCEPT ![r] = m]
          /\ KeepIn([maps EXCEPT ![m] = Marked(x, e)], m, tok[r])
          /\ UNCHANGED <<core,pins,tok,hfile,hcend,wvars,filevars>>
\* CLOSE, or a failed open's DROP-DATA, calls UNPIN; COMMITTED-END stays.
Unpin(r) == /\ stage[r] # "none"
            /\ stage' = [stage EXCEPT ![r] = "none"]
            /\ pins' = [pins EXCEPT ![r] = NoPin]
            /\ tok' = [tok EXCEPT ![r] = NoPin]
            /\ hfile' = [hfile EXCEPT ![r] = NoIno]
            /\ hmap' = [hmap EXCEPT ![r] = NoMap]
            /\ maps' = IF hmap[r] = NoMap THEN maps
                       ELSE [maps EXCEPT ![hmap[r]] = Unref(@)]
            /\ UNCHANGED <<core,hcend,wvars,dbmap,filevars>>
\* OPEN-WRITE between transactions, under the writer's lease: OPEN (a reused
\* handle attaches there to the selected pair's file, marking only its root
\* page, End(root[Active]); not modelled), then PIN with the selected token.
WPin == LET f == ino[Active]
            e == End(root[Active])
            m == Find(f) IN
        /\ phase = "idle" /\ wmap = NoMap
        /\ wmap' = m /\ wfile' = f /\ wend' = e
        /\ KeepIn([maps EXCEPT ![m] = Joined(m, e)], m, selected)
        /\ UNCHANGED <<core,rvars,filevars>>
\* A page check of the writer's handle: a transaction's reads, or the
\* collector's VERIFY-NODE and COPY-TREE on RECLAIM-CURRENT's plain OPEN,
\* which attaches at its first. KIND-AT, bounded by COMMITTED-END, REACHes
\* the handle's end and marks its page.
\* Under "nobound" the bound is the map's extent: a synced page no root
\* names yet is marked.
WCheck == LET synced == Mutant = "nobound" /\ phase = "append-synced"
              e == End(IF synced THEN root[Active] + 1 ELSE root[Active])
              f == IF wmap = NoMap THEN ino[Active] ELSE wfile
              m == IF wmap = NoMap THEN Find(f) ELSE wmap
              x == IF wmap = NoMap THEN Joined(m, e) ELSE IF Mutant = "noreach" THEN maps[m] ELSE Grown(maps[m], e) IN
          /\ \/ phase \in {"begun","staged"} /\ wmap # NoMap
             \/ phase = "shadow-copy"
             \/ synced /\ wmap # NoMap
          /\ maps' = [maps EXCEPT ![m] = Marked(x, e)]
          /\ wmap' = m /\ wfile' = f /\ wend' = e
          /\ UNCHANGED <<core,rvars,dbmap,filevars>>
\* DB:WRITE's handle closes between transactions.
WClose == /\ phase = "idle" /\ wmap # NoMap
          /\ WDrop
          /\ UNCHANGED <<core,rvars,dbmap,filevars>>
\* The readers' process ends: its maps go with it.
Closed == /\ stage' = [r \in Readers |-> "none"] /\ hcend' = [r \in Readers |-> 0]
          /\ pins' = [r \in Readers |-> NoPin] /\ tok' = [r \in Readers |-> NoPin]
          /\ hfile' = [r \in Readers |-> NoIno] /\ hmap' = [r \in Readers |-> NoMap]
          /\ wmap' = NoMap /\ wfile' = NoIno /\ wend' = 0
          /\ dbmap' = NoMap /\ maps' = [i \in Inos |-> Gone]
\* Killing the owner process does not roll an OS-visible rename back.
\* Other processes' pinned FDs and maps may continue; a power loss closes
\* all. A writer handle in the readers' process makes it the owner.
Kill == /\ phase # "crashed" /\ Mark("crashed")
        /\ \/ wmap = NoMap /\ UNCHANGED hvars
           \/ Closed
        /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,filevars>>
\* Between rename and directory fsync, a power loss may persist either
\* whole name. Only one kind of publication can be in that window.
PowerLoss == /\ phase # "crashed" /\ Mark("crashed")
             /\ selected' \in {selected,durableSel}
             /\ root' \in {root,durableRoot}
             /\ durableSel' = selected' /\ durableRoot' = root'
             /\ fend' = [i \in Inos |-> IF \E s \in Slots : ino[s] = i
                                        THEN End(root'[CHOOSE s \in Slots : ino[s] = i])
                                        ELSE fend[i]]
             /\ Closed
             /\ UNCHANGED <<data,shadow,done,ino,fsize>>
Reopen == /\ phase = "crashed" /\ Mark("reopened")
          /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,hvars,filevars>>
\* RETIRE-INACTIVE syncs the directory before a selected shadow permits
\* retirement; an original 48-byte manifest does not need a selector sync.
RecoverSelect == /\ phase = "reopened" /\ Mark("cleanup-ready")
                 /\ durableSel' = selected
                 /\ durableRoot' = IF selected # 0 THEN root ELSE durableRoot
                 /\ UNCHANGED <<selected,root,data,shadow,done,hvars,filevars>>
TxWork == Stage \/ DataSync \/ RootRename \/ RootSync \/ Ack
GCWork == ShadowDataSync \/ ShadowRootSync \/ Verify \/ SelectRename
          \/ SelectSync \/ Retire
Work == TxWork \/ GCWork \/ Reopen \/ RecoverSelect
Read(r) == Select(r) \/ Open(r) \/ Record(r) \/ Admit(r) \/ Confirm(r) \/ Map(r) \/ Unpin(r)
Write == WPin \/ WCheck \/ WClose
Next == Begin \/ ShadowStart \/ Abort \/ Work \/ Write \/ Kill \/ PowerLoss
        \/ \E r \in Readers : Read(r)
Spec == Init /\ [][Next]_vars
Safe == /\ root[Active] \in data[Active] /\ durableRoot[Durable] \in data[Durable]
        /\ root[Active] >= done /\ durableRoot[Durable] >= done
        /\ \A r \in Readers : pins[r] \in {NoPin} \cup (0..Writes)
NoEarlyRetire == selected # durableSel => /\ root[Durable] # -1 /\ root[Active] = root[Durable]
PinStability == [][\A r \in Readers : pins[r] # NoPin /\ pins'[r] # NoPin => pins'[r] = pins[r]]_vars
Handles(m) == {r \in Readers : hmap[r] = m}
MapLive == /\ \A r \in Readers : hmap[r] # NoMap => Live(hmap[r])
           /\ wmap # NoMap => Live(wmap)
           /\ dbmap # NoMap => Live(dbmap)
NoLeak == \A m \in Inos : Live(m) => m = dbmap \/ m = wmap \/ Handles(m) # {}
MapFits == /\ \A r \in Readers : hmap[r] # NoMap /\ Live(hmap[r]) =>
                /\ hmap[r] = hfile[r]
                /\ End(pins[r]) <= maps[hmap[r]].cap
           /\ wmap # NoMap /\ Live(wmap) => /\ wmap = wfile
                                            /\ wend <= maps[wmap].cap
CurrentNewest == dbmap # NoMap => \A m \in Inos :
                   Live(m) => maps[m].token <= maps[dbmap].token
\* Every marked page holds final bytes: a committed page of its file, or a
\* page of a file no path names, which no writer touches again.
MarksCommitted == \A m \in Inos : Live(m) => \A p \in maps[m].marks :
                    \/ p <= fend[m]
                    \/ p <= fsize[m] /\ \A s \in Slots : ino[s] # m
\* A map that stays live keeps every mark: no page is checked twice.
MarksKept == [][\A m \in Inos : Live(m) /\ maps'[m].refs > 0 =>
                  maps[m].marks \subseteq maps'[m].marks]_vars
\* Liveness is conditional: crashes/abort cease, the worker progresses and
\* every open handle closes. The collector may wait on writer handles that
\* open again, so its start is strongly fair.
LiveSpec == Init /\ [][(Begin \/ ShadowStart \/ Work \/ Write \/ \E r \in Readers : Read(r))]_vars
                 /\ WF_vars(Work) /\ WF_vars(Begin) /\ SF_vars(ShadowStart)
                 /\ WF_vars(WClose) /\ \A r \in Readers : WF_vars(Unpin(r))
Progress == <>(done = Writes /\ durableSel = Compactions /\ phase = "idle")
Orphan(m) == Live(m) /\ m # dbmap /\ \A s \in Slots : ino[s] # m
\* A map of a file no path names, not the database's keep, is freed or
\* becomes the keep: a late PIN, when the database keeps none, keeps a
\* retired pair's map until a PIN of a newer token.
MapFreed == \A m \in Inos : Orphan(m) ~> (~Live(m) \/ m = dbmap)
\* TLC's view (Db.cfg): fend and fsize of a file nothing holds are read
\* again only after ShadowStart resets them, so states that differ only
\* there are one.
View == <<core, hvars, ino,
          [i \in Inos |-> IF Held(i) THEN <<fend[i], fsize[i]>> ELSE <<0, 0>>]>>
====
