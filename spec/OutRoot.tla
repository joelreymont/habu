------------------------------ MODULE OutRoot ------------------------------
\* An out root's reclaim machine (src/lib/build-out.f): processes that build
\* into one out root, each running an hb whose stamp names its tree
\* <out>/obj/<stamp>, and what a later process removes of what killed builds
\* and old engines leave there.
\*
\* A process is OUT, ENTERING or IN, and may end in any state (exit, die,
\* kill, power loss): the kernel then drops its locks. Enter takes the lock
\* on <out>/obj, the only wait. Under it the process reclaims: it probes each
\* stage directory (FS-LOCK:TRY) and removes one whose lock it obtained, and
\* probes each tree but its own and removes one that is dead: no stage
\* directory in it is held and its engine record is missing or names no hb
\* file whose stamp is the tree's. It then settles: makes its tree if absent,
\* makes and locks its stage directory, writes the record through it if it is
\* missing, and closes obj, dropping that lock: it is IN. An IN process stages its
\* siblings in its stage directory and publishes them into its tree.
\*
\* Each of these steps is a step of its own, so an end may cut any of them
\* short: a removal leaves a half-removed tree, possibly without its record
\* or some of its stage directories. An hb file may be deleted or replaced
\* at any step, and a stamp that comes back, its modification time set back,
\* is left out. Writing a record is one step: it is staged in the stage
\* directory and renamed into the tree, so a write cut short leaves the
\* record missing.
EXTENDS Naturals

\* Procs: the processes, each running once. Engines: the hb stamps, each
\* naming one tree. None: no process or engine.
CONSTANTS Procs, Engines, None

ProcStates == {"OUT", "ENTERING", "IN", "ENDED"}
\* A stage directory: none yet, made and not yet locked, HELD by its process,
\* LEFT once its process ended, or gone.
StageStates == {"none", "made", "held", "left", "gone"}
TreeStates == {"none", "whole", "partial"}

\* pst: each process's state; engine: the stamp of the hb it runs, which
\* names its tree. obj: the process holding the obj lock. stage: each
\* process's stage directory, in the tree engine names. tree: each tree,
\* "partial" once a removal began. record: the tree's engine record is
\* present. file: the hb file with that stamp exists. sib: an IN process has
\* a sibling staged and not yet published.
\* An entering process's scan: scanS and scanT, the stage directories and
\* trees it has yet to probe; liveS and liveT, those it found held or live;
\* rmS and rmT, the stage directory or tree it is removing.
VARIABLES pst, engine, obj, stage, tree, record, file, sib,
          scanS, scanT, liveS, liveT, rmS, rmT
vars == <<pst, engine, obj, stage, tree, record, file, sib,
          scanS, scanT, liveS, liveT, rmS, rmT>>

\* Trees earlier runs left, with or without a record (every tree before this
\* feature has none), and hb files present or gone; no stage directory yet.
Init ==
    /\ pst = [p \in Procs |-> "OUT"]
    /\ engine \in [Procs -> Engines]
    /\ obj = None
    /\ stage = [p \in Procs |-> "none"]
    /\ tree \in [Engines -> {"none", "whole"}]
    /\ record \in [Engines -> BOOLEAN]
    /\ \A t \in Engines : tree[t] = "none" => ~record[t]
    /\ file \in [Engines -> BOOLEAN]
    /\ sib = [p \in Procs |-> FALSE]
    /\ scanS = [p \in Procs |-> {}]
    /\ scanT = [p \in Procs |-> {}]
    /\ liveS = [p \in Procs |-> {}]
    /\ liveT = [p \in Procs |-> {}]
    /\ rmS = [p \in Procs |-> None]
    /\ rmT = [p \in Procs |-> None]

Present(q) == stage[q] \in {"made", "held", "left"}
In(q, t) == engine[q] = t /\ Present(q)
Live(t) ==
    \/ \E q \in Procs : engine[q] = t /\ stage[q] = "held"
    \/ record[t] /\ file[t]

Reclaiming(p) == pst[p] = "ENTERING" /\ rmS[p] = None /\ rmT[p] = None
Settling(p) == Reclaiming(p) /\ scanS[p] = {} /\ scanT[p] = {}

\* ---- Entering

\* FS-LOCK:WAIT on <out>/obj; the scan covers every stage directory and every
\* tree but its own, as they are now: under the lock nothing new appears.
Enter(p) ==
    /\ pst[p] = "OUT"
    /\ obj = None
    /\ obj' = p
    /\ pst' = [pst EXCEPT ![p] = "ENTERING"]
    /\ scanS' = [scanS EXCEPT ![p] = {q \in Procs : Present(q)}]
    /\ scanT' = [scanT EXCEPT ![p] =
                 {t \in Engines \ {engine[p]} : tree[t] # "none"}]
    /\ UNCHANGED <<engine, stage, tree, record, file, sib, liveS, liveT,
                   rmS, rmT>>

\* Open and FS-LOCK:TRY: held means its owner lives; obtained means it is
\* gone, and the lock is closed before the removal. One already removed with
\* its tree is skipped.
ProbeStage(p, q) ==
    /\ Reclaiming(p)
    /\ q \in scanS[p]
    /\ scanS' = [scanS EXCEPT ![p] = @ \ {q}]
    /\ IF stage[q] = "held"
       THEN /\ liveS' = [liveS EXCEPT ![p] = @ \cup {q}]
            /\ UNCHANGED rmS
       ELSE /\ rmS' = [rmS EXCEPT ![p] = IF Present(q) THEN q ELSE None]
            /\ UNCHANGED liveS
    /\ UNCHANGED <<pst, engine, obj, stage, tree, record, file, sib, scanT,
                   liveT, rmT>>

RemoveStage(p) ==
    /\ pst[p] = "ENTERING"
    /\ rmS[p] # None
    /\ stage' = [stage EXCEPT ![rmS[p]] = "gone"]
    /\ rmS' = [rmS EXCEPT ![p] = None]
    /\ UNCHANGED <<pst, engine, obj, tree, record, file, sib, scanS, scanT,
                   liveS, liveT, rmT>>

ProbeTree(p, t) ==
    /\ Reclaiming(p)
    /\ t \in scanT[p]
    /\ scanT' = [scanT EXCEPT ![p] = @ \ {t}]
    /\ IF tree[t] # "none" /\ ~Live(t)
       THEN /\ rmT' = [rmT EXCEPT ![p] = t]
            /\ UNCHANGED liveT
       ELSE /\ liveT' = [liveT EXCEPT ![p] =
                         IF tree[t] # "none" THEN @ \cup {t} ELSE @]
            /\ UNCHANGED rmT
    /\ UNCHANGED <<pst, engine, obj, stage, tree, record, file, sib, scanS,
                   liveS, rmS>>

\* FS:REMOVE-TREE takes the tree apart one entry at a time, in no set order:
\* its record, a stage directory in it, or objects.
RemovePiece(p) ==
    LET t == rmT[p] IN
    /\ pst[p] = "ENTERING"
    /\ t # None
    /\ \/ /\ record[t]
          /\ record' = [record EXCEPT ![t] = FALSE]
          /\ UNCHANGED stage
       \/ \E q \in Procs :
             /\ In(q, t)
             /\ stage' = [stage EXCEPT ![q] = "gone"]
             /\ UNCHANGED record
       \/ /\ tree[t] = "whole"
          /\ UNCHANGED <<record, stage>>
    /\ tree' = [tree EXCEPT ![t] = "partial"]
    /\ UNCHANGED <<pst, engine, obj, file, sib, scanS, scanT, liveS, liveT,
                   rmS, rmT>>

RemoveTreeEnd(p) ==
    LET t == rmT[p] IN
    /\ pst[p] = "ENTERING"
    /\ t # None
    /\ ~record[t]
    /\ \A q \in Procs : ~In(q, t)
    /\ tree' = [tree EXCEPT ![t] = "none"]
    /\ rmT' = [rmT EXCEPT ![p] = None]
    /\ UNCHANGED <<pst, engine, obj, stage, record, file, sib, scanS, scanT,
                   liveS, liveT, rmS>>

\* ---- Settling: its own tree, half-removed or not, is kept

MakeTree(p) ==
    /\ Settling(p)
    /\ tree[engine[p]] = "none"
    /\ tree' = [tree EXCEPT ![engine[p]] = "whole"]
    /\ UNCHANGED <<pst, engine, obj, stage, record, file, sib, scanS, scanT,
                   liveS, liveT, rmS, rmT>>

WriteRecord(p) ==
    /\ Settling(p)
    /\ stage[p] = "held"
    /\ ~record[engine[p]]
    /\ record' = [record EXCEPT ![engine[p]] = TRUE]
    /\ UNCHANGED <<pst, engine, obj, stage, tree, file, sib, scanS, scanT,
                   liveS, liveT, rmS, rmT>>

\* FS:MKTEMP-DIR-IN.
MakeStage(p) ==
    /\ Settling(p)
    /\ tree[engine[p]] # "none"
    /\ stage[p] = "none"
    /\ stage' = [stage EXCEPT ![p] = "made"]
    /\ UNCHANGED <<pst, engine, obj, tree, record, file, sib, scanS, scanT,
                   liveS, liveT, rmS, rmT>>

\* Open and lock it, held for life.
LockStage(p) ==
    /\ Settling(p)
    /\ stage[p] = "made"
    /\ stage' = [stage EXCEPT ![p] = "held"]
    /\ UNCHANGED <<pst, engine, obj, tree, record, file, sib, scanS, scanT,
                   liveS, liveT, rmS, rmT>>

\* Close the obj descriptor, dropping that lock.
Release(p) ==
    /\ Settling(p)
    /\ stage[p] = "held"
    /\ record[engine[p]]
    /\ obj' = None
    /\ pst' = [pst EXCEPT ![p] = "IN"]
    /\ liveS' = [liveS EXCEPT ![p] = {}]
    /\ liveT' = [liveT EXCEPT ![p] = {}]
    /\ UNCHANGED <<engine, stage, tree, record, file, sib, scanS, scanT,
                   rmS, rmT>>

\* ---- Building: STAGE-CACHED into its stage directory, PUBLISH-CACHED
\* renaming into its tree; InHasHome gives it both.

Stage(p) ==
    /\ pst[p] = "IN"
    /\ ~sib[p]
    /\ sib' = [sib EXCEPT ![p] = TRUE]
    /\ UNCHANGED <<pst, engine, obj, stage, tree, record, file, scanS, scanT,
                   liveS, liveT, rmS, rmT>>

Publish(p) ==
    /\ pst[p] = "IN"
    /\ sib[p]
    /\ sib' = [sib EXCEPT ![p] = FALSE]
    /\ UNCHANGED <<pst, engine, obj, stage, tree, record, file, scanS, scanT,
                   liveS, liveT, rmS, rmT>>

\* ---- Outside events

\* The kernel drops its locks: obj if held, and its stage directory's, which
\* becomes LEFT with any sibling in it. Nothing runs at exit; a removal it
\* was making stops where it is.
End(p) ==
    /\ pst[p] # "ENDED"
    /\ pst' = [pst EXCEPT ![p] = "ENDED"]
    /\ obj' = IF obj = p THEN None ELSE obj
    /\ stage' = [stage EXCEPT ![p] = IF @ \in {"made", "held"} THEN "left" ELSE @]
    /\ sib' = [sib EXCEPT ![p] = FALSE]
    /\ scanS' = [scanS EXCEPT ![p] = {}]
    /\ scanT' = [scanT EXCEPT ![p] = {}]
    /\ liveS' = [liveS EXCEPT ![p] = {}]
    /\ liveT' = [liveT EXCEPT ![p] = {}]
    /\ rmS' = [rmS EXCEPT ![p] = None]
    /\ rmT' = [rmT EXCEPT ![p] = None]
    /\ UNCHANGED <<engine, tree, record, file>>

\* The hb file with stamp e is deleted or replaced.
EngineGone(e) ==
    /\ file[e]
    /\ file' = [file EXCEPT ![e] = FALSE]
    /\ UNCHANGED <<pst, engine, obj, stage, tree, record, sib, scanS, scanT,
                   liveS, liveT, rmS, rmT>>

\* Every process has ended; this step keeps TLC from calling it a deadlock.
Done ==
    /\ \A p \in Procs : pst[p] = "ENDED"
    /\ UNCHANGED vars

\* A process's own steps but Enter and End.
Own(p) ==
    \/ \E q \in Procs : ProbeStage(p, q)
    \/ RemoveStage(p)
    \/ \E t \in Engines : ProbeTree(p, t)
    \/ RemovePiece(p) \/ RemoveTreeEnd(p)
    \/ MakeTree(p) \/ WriteRecord(p) \/ MakeStage(p) \/ LockStage(p)
    \/ Release(p)
    \/ Stage(p) \/ Publish(p)

Next ==
    \/ \E p \in Procs : Enter(p) \/ Own(p) \/ End(p)
    \/ \E e \in Engines : EngineGone(e)
    \/ Done

\* Safety only: no fairness.
Spec == Init /\ [][Next]_vars

\* ---- Properties

TypeOK ==
    /\ pst \in [Procs -> ProcStates]
    /\ engine \in [Procs -> Engines]
    /\ obj \in Procs \cup {None}
    /\ stage \in [Procs -> StageStates]
    /\ tree \in [Engines -> TreeStates]
    /\ record \in [Engines -> BOOLEAN]
    /\ file \in [Engines -> BOOLEAN]
    /\ sib \in [Procs -> BOOLEAN]
    /\ scanS \in [Procs -> SUBSET Procs]
    /\ scanT \in [Procs -> SUBSET Engines]
    /\ liveS \in [Procs -> SUBSET Procs]
    /\ liveT \in [Procs -> SUBSET Engines]
    /\ rmS \in [Procs -> Procs \cup {None}]
    /\ rmT \in [Procs -> Engines \cup {None}]

\* A stage directory is removed only once its process has ended: never one
\* HELD, nor one made and not yet locked.
NoLiveStageRemoved ==
    \A q \in Procs : stage[q] = "gone" => pst[q] = "ENDED"

InHasHome ==
    \A p \in Procs : pst[p] = "IN" =>
        /\ tree[engine[p]] # "none"
        /\ stage[p] = "held"

\* Checked in the states from its LockStage to its Release, which changes
\* nothing else. Every stage directory of another process still present was
\* found held at its probe: none found unlocked remains, and none appeared.
\* Every tree but its own still present was found live at its probe, and
\* still holds what made it live or what is left of it: a stage directory,
\* HELD or LEFT once its process ended since, or a record, whose hb file may
\* have gone since. What lapses after a probe is the next entering's.
Ready(p) == pst[p] = "ENTERING" /\ stage[p] = "held"
AfterEnter ==
    \A p \in Procs : Ready(p) =>
        /\ \A q \in Procs \ {p} : Present(q) => q \in liveS[p]
        /\ \A t \in Engines \ {engine[p]} : tree[t] # "none" =>
              /\ t \in liveT[p]
              /\ record[t] \/ \E q \in Procs : In(q, t)

\* Only Enter waits: an entering or IN process always has a step of its own.
OneWait ==
    \A p \in Procs : pst[p] \in {"ENTERING", "IN"} => ENABLED Own(p)

=============================================================================
