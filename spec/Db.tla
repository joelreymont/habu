---- MODULE Db ----
EXTENDS Integers, FiniteSets, DbCommitTable
CONSTANTS Readers, Writes, Compactions, Mutant
ASSUME Mutant \in {"none", "dbfree", "stay", "leak", "anytoken", "nocap", "late",
                    "earlyack", "unsyncedsel", "keptlock", "repin"}
Slots == 0..2
Slot(g) == IF g = 0 THEN 0 ELSE IF g % 2 = 1 THEN 1 ELSE 2
\* Version numbers stand for an entire immutable reachable graph, not its pages.
VARIABLES phase, selected, durableSel, root, durableRoot, data, shadow,
          done, pins, tok, hmap, dbmap, maps
mapvars == <<tok,hmap,dbmap,maps>>
vars == <<phase,selected,durableSel,root,durableRoot,data,shadow,done,pins,mapvars>>
NoPin == -1
\* The shared mappings of the readers' process. A selected generation is its
\* pair's token; the model has one store, so a map's tree is always the
\* handle's. Every map in use is named by the database or pinned by a handle,
\* so one id per reader and one for the database suffice.
MapIds == 1..(Cardinality(Readers) + 1)
NoMap == 0
Gone == [state |-> "free", token |-> 0, cap |-> 0, pins |-> 0]
\* Pages a version's root reaches; it grows with each write to a pair.
End(v) == v + 1
Init == /\ phase = "idle" /\ selected = 0 /\ durableSel = 0
        /\ root = [s \in Slots |-> IF s = 0 THEN 0 ELSE -1]
        /\ durableRoot = root
        /\ data = [s \in Slots |-> IF s = 0 THEN {0} ELSE {}]
        /\ shadow = NoPin /\ done = 0 /\ pins = [r \in Readers |-> NoPin]
        /\ tok = [r \in Readers |-> NoPin] /\ hmap = [r \in Readers |-> NoMap]
        /\ dbmap = NoMap /\ maps = [m \in MapIds |-> Gone]
Active == Slot(selected)
Durable == Slot(durableSel)
Mark(p) == /\ phase' = p
Begin == /\ phase = "idle" /\ root[Active] < Writes
         /\ Mark("begun")
         /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,pins,mapvars>>
Stage == /\ phase = "begun" /\ Mark("staged")
         /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,pins,mapvars>>
Abort == /\ phase \in {"begun","staged"} /\ Mark("idle")
         /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,pins,mapvars>>
DataSync == /\ phase = "staged" /\ Mark("append-synced")
            /\ <<"staged", "synced", "pages-synced">> \in Lines
            /\ data' = [data EXCEPT ![Active] = @ \cup {root[Active]+1}]
            /\ UNCHANGED <<selected,durableSel,root,durableRoot,shadow,done,pins,mapvars>>
RootRename == /\ phase = "append-synced" /\ Mark("root-renamed")
              /\ root' = [root EXCEPT ![Active] = @+1]
              /\ UNCHANGED <<selected,durableSel,durableRoot,data,shadow,done,pins,mapvars>>
RootSync == /\ phase = "root-renamed" /\ Mark("root-synced")
            /\ <<"pages-synced", "installed", "complete">> \in Lines
            /\ durableRoot' = root
            /\ UNCHANGED <<selected,durableSel,root,data,shadow,done,pins,mapvars>>
Ack == /\ phase \in IF Mutant = "earlyack" THEN {"root-renamed", "root-synced"}
                     ELSE {"root-synced"}
       /\ Mark(IF Mutant = "keptlock" THEN "root-synced" ELSE "idle")
       /\ done' = root[Active]
       /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,pins,mapvars>>
ShadowStart == /\ phase = "idle" /\ selected < Compactions
               /\ Mark("shadow-copy") /\ shadow' = Slot(selected+1)
               /\ shadow' # Active
               /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,done,pins,mapvars>>
ShadowDataSync == /\ phase = "shadow-copy" /\ Mark("shadow-data-synced")
                  /\ data' = [data EXCEPT ![shadow] = {root[Active]}]
                  /\ UNCHANGED <<selected,durableSel,root,durableRoot,shadow,done,pins,mapvars>>
ShadowRootSync == /\ phase = "shadow-data-synced" /\ Mark("shadow-root-synced")
                  /\ root' = [root EXCEPT ![shadow] = root[Active]]
                  /\ durableRoot' = root'
                  /\ UNCHANGED <<selected,durableSel,data,shadow,done,pins,mapvars>>
Verify == /\ phase = "shadow-root-synced" /\ Mark("shadow-verified")
          /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,pins,mapvars>>
\* The cutover: the database's map stays on the old pair until a Map of the
\* new token replaces it.
SelectRename == /\ phase = "shadow-verified"
                /\ Mark(IF Mutant = "unsyncedsel" THEN "idle" ELSE "selector-renamed")
                /\ selected' = selected+1
                /\ UNCHANGED <<durableSel,root,durableRoot,data,shadow,done,pins,mapvars>>
SelectSync == /\ phase = "selector-renamed" /\ Mark("selector-synced")
              /\ durableSel' = selected
              /\ UNCHANGED <<selected,root,durableRoot,data,shadow,done,pins,mapvars>>
\* Pin stores an open FD's immutable generation. Unlink only drops the name.
Retire == /\ phase \in {"selector-synced","cleanup-ready"} /\ Mark("idle")
          /\ root' = [s \in Slots |-> IF s = Active THEN root[s] ELSE -1]
          /\ durableRoot' = [s \in Slots |-> IF s = Active THEN durableRoot[s] ELSE -1]
          /\ data' = [s \in Slots |-> IF s = Active THEN {root[s],durableRoot[s]} ELSE {}]
          /\ shadow' = NoPin
          /\ UNCHANGED <<selected,durableSel,done,pins,mapvars>>
Pin(r) == /\ phase # "crashed" /\ (Mutant = "repin" \/ pins[r] = NoPin)
          /\ pins' = [pins EXCEPT ![r] = root[Active]]
          /\ tok' = [tok EXCEPT ![r] = selected]
          /\ UNCHANGED <<phase,selected,durableSel,root,durableRoot,data,shadow,done,hmap,dbmap,maps>>
Unref(x) == IF x.pins = 1 THEN Gone ELSE [x EXCEPT !.pins = @ - 1]
\* The database stops naming its map.
Drop(x) == CASE Mutant = "dbfree" -> Gone
             [] Mutant = "leak" -> [x EXCEPT !.state = "retired"]
             [] Mutant = "stay" -> Unref(x)
             [] OTHER -> Unref([x EXCEPT !.state = "retired"])
Fits(m, t, e) == /\ Mutant = "anytoken" \/ maps[m].token = t
                 /\ Mutant = "nocap" \/ e <= maps[m].cap
\* PIN under MAP-GATE, once the handle's token is confirmed. Tokens only
\* grow, so a token older than the database map's was confirmed before a
\* cutover a newer handle has mapped: it pins a map of its own, which the
\* database never names. Else the database's map if it fits, else a new one
\* at twice the handle's end that the database names instead.
Map(r) == LET t == tok[r]
              e == End(pins[r])
              d == dbmap
              n == CHOOSE m \in MapIds : maps[m].state = "free"
              Fresh(s, k) == [state |-> s, token |-> t, cap |-> 2 * e, pins |-> k] IN
          /\ pins[r] # NoPin /\ hmap[r] = NoMap
          /\ IF d # NoMap /\ Mutant # "late" /\ t < maps[d].token
             THEN /\ maps' = [maps EXCEPT ![n] = Fresh("retired", 1)]
                  /\ hmap' = [hmap EXCEPT ![r] = n]
                  /\ UNCHANGED dbmap
             ELSE IF d # NoMap /\ Fits(d, t, e)
             THEN /\ maps' = [maps EXCEPT ![d].pins = @ + 1]
                  /\ hmap' = [hmap EXCEPT ![r] = d]
                  /\ UNCHANGED dbmap
             ELSE /\ maps' = [m \in MapIds |->
                                IF m = n THEN Fresh("current", 2)
                                ELSE IF m = d THEN Drop(maps[m]) ELSE maps[m]]
                  /\ hmap' = [hmap EXCEPT ![r] = n]
                  /\ dbmap' = n
          /\ UNCHANGED <<phase,selected,durableSel,root,durableRoot,data,shadow,done,pins,tok>>
\* CLOSE, whose DROP-DATA calls UNPIN; a handle may close before it maps.
Unpin(r) == /\ pins[r] # NoPin
            /\ pins' = [pins EXCEPT ![r] = NoPin]
            /\ tok' = [tok EXCEPT ![r] = NoPin]
            /\ hmap' = [hmap EXCEPT ![r] = NoMap]
            /\ maps' = IF hmap[r] = NoMap THEN maps
                       ELSE [maps EXCEPT ![hmap[r]] = Unref(@)]
            /\ UNCHANGED <<phase,selected,durableSel,root,durableRoot,data,shadow,done,dbmap>>
\* The readers' process ends: its maps go with it.
Closed == /\ pins' = [r \in Readers |-> NoPin]
          /\ tok' = [r \in Readers |-> NoPin] /\ hmap' = [r \in Readers |-> NoMap]
          /\ dbmap' = NoMap /\ maps' = [m \in MapIds |-> Gone]
\* Killing the owner process does not roll an OS-visible rename back.
\* Other processes' pinned FDs and maps may continue; a power loss closes all.
Kill == /\ phase # "crashed" /\ Mark("crashed")
        /\ (UNCHANGED <<pins,mapvars>>) \/ Closed
        /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done>>
\* Between rename and directory fsync, a power loss may persist either
\* whole name. Only one kind of publication can be in that window.
PowerLoss == /\ phase # "crashed" /\ Mark("crashed")
             /\ selected' \in {selected,durableSel}
             /\ root' \in {root,durableRoot}
             /\ durableSel' = selected' /\ durableRoot' = root'
             /\ Closed
             /\ UNCHANGED <<data,shadow,done>>
Reopen == /\ phase = "crashed" /\ Mark("reopened")
          /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,pins,mapvars>>
\* RETIRE-INACTIVE syncs the directory before a selected shadow permits
\* retirement; an original 48-byte manifest does not need a selector sync.
RecoverSelect == /\ phase = "reopened" /\ Mark("cleanup-ready")
                 /\ durableSel' = selected
                 /\ durableRoot' = IF selected # 0 THEN root ELSE durableRoot
                 /\ UNCHANGED <<selected,root,data,shadow,done,pins,mapvars>>
TxWork == Stage \/ DataSync \/ RootRename \/ RootSync \/ Ack
GCWork == ShadowDataSync \/ ShadowRootSync \/ Verify \/ SelectRename \/ SelectSync \/ Retire
Work == TxWork \/ GCWork \/ Reopen \/ RecoverSelect
Read(r) == Pin(r) \/ Map(r) \/ Unpin(r)
Next == Begin \/ ShadowStart \/ Abort \/ Work \/ Kill \/ PowerLoss
        \/ \E r \in Readers : Read(r)
Spec == Init /\ [][Next]_vars
Safe == /\ root[Active] \in data[Active] /\ durableRoot[Durable] \in data[Durable]
        /\ root[Active] >= done /\ durableRoot[Durable] >= done
        /\ \A r \in Readers : pins[r] \in {NoPin} \cup (0..Writes)
NoEarlyRetire == selected # durableSel => /\ root[Durable] # -1 /\ root[Active] = root[Durable]
PinStability == [][\A r \in Readers : pins[r] # NoPin /\ pins'[r] # NoPin => pins'[r] = pins[r]]_vars
Handles(m) == {r \in Readers : hmap[r] = m}
MapLive == \A r \in Readers : hmap[r] # NoMap => maps[hmap[r]].state # "free"
OneCurrent == \A m \in MapIds : maps[m].state = "current" <=> m = dbmap
NoLeak == \A m \in MapIds : maps[m].state # "free" => m = dbmap \/ Handles(m) # {}
MapFits == \A r \in Readers : hmap[r] # NoMap /\ maps[hmap[r]].state # "free" =>
             /\ End(pins[r]) <= maps[hmap[r]].cap
             /\ maps[hmap[r]].token = tok[r]
CurrentNewest == dbmap # NoMap => \A m \in MapIds :
                   maps[m].state # "free" => maps[m].token <= maps[dbmap].token
\* Liveness is conditional: crashes/abort cease, the worker progresses and
\* every open handle closes.
LiveSpec == Init /\ [][(Begin \/ ShadowStart \/ Work \/ \E r \in Readers : Read(r))]_vars
                 /\ WF_vars(Work) /\ WF_vars(Begin) /\ WF_vars(ShadowStart)
                 /\ \A r \in Readers : WF_vars(Unpin(r))
Progress == <>(done = Writes /\ durableSel = Compactions /\ phase = "idle")
MapFreed == \A m \in MapIds : maps[m].state = "retired" ~> maps[m].state = "free"
====
