---- MODULE Db ----
EXTENDS Integers, DbCommitTable
CONSTANTS Readers, Writes, Compactions
Slots == 0..2
Slot(g) == IF g = 0 THEN 0 ELSE IF g % 2 = 1 THEN 1 ELSE 2
\* Version numbers stand for an entire immutable reachable graph, not its pages.
VARIABLES phase, selected, durableSel, root, durableRoot, data, shadow,
          done, pins
vars == <<phase,selected,durableSel,root,durableRoot,data,shadow,done,pins>>
NoPin == -1
Init == /\ phase = "idle" /\ selected = 0 /\ durableSel = 0
        /\ root = [s \in Slots |-> IF s = 0 THEN 0 ELSE -1]
        /\ durableRoot = root
        /\ data = [s \in Slots |-> IF s = 0 THEN {0} ELSE {}]
        /\ shadow = NoPin /\ done = 0 /\ pins = [r \in Readers |-> NoPin]
Active == Slot(selected)
Durable == Slot(durableSel)
Mark(p) == /\ phase' = p
Begin == /\ phase = "idle" /\ root[Active] < Writes
         /\ Mark("begun")
         /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,pins>>
Stage == /\ phase = "begun" /\ Mark("staged")
         /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,pins>>
Abort == /\ phase \in {"begun","staged"} /\ Mark("idle")
         /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,pins>>
DataSync == /\ phase = "staged" /\ Mark("append-synced")
            /\ <<"staged", "synced", "pages-synced">> \in Lines
            /\ data' = [data EXCEPT ![Active] = @ \cup {root[Active]+1}]
            /\ UNCHANGED <<selected,durableSel,root,durableRoot,shadow,done,pins>>
RootRename == /\ phase = "append-synced" /\ Mark("root-renamed")
              /\ root' = [root EXCEPT ![Active] = @+1]
              /\ UNCHANGED <<selected,durableSel,durableRoot,data,shadow,done,pins>>
RootSync == /\ phase = "root-renamed" /\ Mark("root-synced")
            /\ <<"pages-synced", "installed", "complete">> \in Lines
            /\ durableRoot' = root
            /\ UNCHANGED <<selected,durableSel,root,data,shadow,done,pins>>
Ack == /\ phase = "root-synced" /\ Mark("idle") /\ done' = root[Active]
       /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,pins>>
ShadowStart == /\ phase = "idle" /\ selected < Compactions
               /\ Mark("shadow-copy") /\ shadow' = Slot(selected+1)
               /\ shadow' # Active
               /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,done,pins>>
ShadowDataSync == /\ phase = "shadow-copy" /\ Mark("shadow-data-synced")
                  /\ data' = [data EXCEPT ![shadow] = {root[Active]}]
                  /\ UNCHANGED <<selected,durableSel,root,durableRoot,shadow,done,pins>>
ShadowRootSync == /\ phase = "shadow-data-synced" /\ Mark("shadow-root-synced")
                  /\ root' = [root EXCEPT ![shadow] = root[Active]]
                  /\ durableRoot' = root'
                  /\ UNCHANGED <<selected,durableSel,data,shadow,done,pins>>
Verify == /\ phase = "shadow-root-synced" /\ Mark("shadow-verified")
          /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,pins>>
SelectRename == /\ phase = "shadow-verified" /\ Mark("selector-renamed")
                /\ selected' = selected+1
                /\ UNCHANGED <<durableSel,root,durableRoot,data,shadow,done,pins>>
SelectSync == /\ phase = "selector-renamed" /\ Mark("selector-synced")
              /\ durableSel' = selected
              /\ UNCHANGED <<selected,root,durableRoot,data,shadow,done,pins>>
\* Pin stores an open FD's immutable generation. Unlink only drops the name.
Retire == /\ phase \in {"selector-synced","cleanup-ready"} /\ Mark("idle")
          /\ root' = [s \in Slots |-> IF s = Active THEN root[s] ELSE -1]
          /\ durableRoot' = [s \in Slots |-> IF s = Active THEN durableRoot[s] ELSE -1]
          /\ data' = [s \in Slots |-> IF s = Active THEN {root[s],durableRoot[s]} ELSE {}]
          /\ shadow' = NoPin
          /\ UNCHANGED <<selected,durableSel,done,pins>>
Pin(r) == /\ phase # "crashed" /\ pins[r] = NoPin
          /\ pins' = [pins EXCEPT ![r] = root[Active]]
          /\ UNCHANGED <<phase,selected,durableSel,root,durableRoot,data,shadow,done>>
Unpin(r) == /\ pins[r] # NoPin
            /\ pins' = [pins EXCEPT ![r] = NoPin]
            /\ UNCHANGED <<phase,selected,durableSel,root,durableRoot,data,shadow,done>>
\* Killing the owner process does not roll an OS-visible rename back.
\* Other processes' pinned FDs may continue; a power loss closes all FDs.
Kill == /\ phase # "crashed" /\ Mark("crashed")
        /\ pins' \in {pins,[r \in Readers |-> NoPin]}
        /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done>>
\* Between rename and directory fsync, a power loss may persist either
\* whole name. Only one kind of publication can be in that window.
PowerLoss == /\ phase # "crashed" /\ Mark("crashed")
             /\ selected' \in {selected,durableSel}
             /\ root' \in {root,durableRoot}
             /\ durableSel' = selected' /\ durableRoot' = root'
             /\ pins' = [r \in Readers |-> NoPin]
             /\ UNCHANGED <<data,shadow,done>>
Reopen == /\ phase = "crashed" /\ Mark("reopened")
          /\ UNCHANGED <<selected,durableSel,root,durableRoot,data,shadow,done,pins>>
\* RETIRE-INACTIVE syncs the directory before a selected shadow permits
\* retirement; an original 48-byte manifest does not need a selector sync.
RecoverSelect == /\ phase = "reopened" /\ Mark("cleanup-ready")
                 /\ durableSel' = selected
                 /\ durableRoot' = IF selected # 0 THEN root ELSE durableRoot
                 /\ UNCHANGED <<selected,root,data,shadow,done,pins>>
TxWork == Stage \/ DataSync \/ RootRename \/ RootSync \/ Ack
GCWork == ShadowDataSync \/ ShadowRootSync \/ Verify \/ SelectRename \/ SelectSync \/ Retire
Work == TxWork \/ GCWork \/ Reopen \/ RecoverSelect
Next == Begin \/ ShadowStart \/ Abort \/ Work \/ Kill \/ PowerLoss
        \/ \E r \in Readers : Pin(r) \/ Unpin(r)
Spec == Init /\ [][Next]_vars
Safe == /\ root[Active] \in data[Active] /\ durableRoot[Durable] \in data[Durable]
        /\ root[Active] >= done /\ durableRoot[Durable] >= done
        /\ \A r \in Readers : pins[r] \in {NoPin} \cup (0..Writes)
NoEarlyRetire == selected # durableSel => /\ root[Durable] # -1 /\ root[Active] = root[Durable]
PinStability == [][\A r \in Readers : pins[r] # NoPin /\ pins'[r] # NoPin => pins'[r] = pins[r]]_vars
\* Liveness is conditional: crashes/abort cease and the worker progresses.
LiveSpec == Init /\ [][(Begin \/ ShadowStart \/ Work \/ \E r \in Readers : Pin(r) \/ Unpin(r))]_vars
                 /\ WF_vars(Work) /\ WF_vars(Begin) /\ WF_vars(ShadowStart)
Progress == <>(done = Writes /\ durableSel = Compactions /\ phase = "idle")
====
