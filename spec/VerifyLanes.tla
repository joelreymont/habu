---------------------------- MODULE VerifyLanes ----------------------------
(* A batch wave's lanes (tools/check-verify-core.f): VERIFY-BATCH-WAVE-ADD *)
(* adds lanes; VERIFY-BATCH-WAVE-RUN starts each lane with subjects on a   *)
(* TASK:NEW task of its own, in order, then joins and frees every started  *)
(* one, in order. A start may throw: TASK:NEW throws before a task exists, *)
(* or TASK:ACTIVATE-WITH throws and the start kills and frees the task it  *)
(* made, so the lane is not started; RUN then joins the lanes started      *)
(* before it and rethrows. A started lane's child ends at any time; the    *)
(* task then returns. JOIN waits for the task to end, so a join step is    *)
(* enabled only once its lane has ended. Only the calling task starts,     *)
(* joins and frees; each step below is one step of it or of one child.     *)
(* Bounds: Lanes lanes.                                                    *)
EXTENDS Naturals

CONSTANTS Lanes

ASSUME Lanes \in Nat \ {0}

L == 1..Lanes

(* lane: each lane's state, "idle" for one with no subjects, which RUN    *)
(* does not start. task: its task, "none" before TASK:NEW or after a      *)
(* failed start gave it back, "live" while the lane's task field holds    *)
(* it, "freed" once its join freed it. frees: the TASK:FREEs of the task  *)
(* made for each lane. run: RUN's state; at: the lane it starts or joins  *)
(* next; failing: a start threw, so JOINING ends FAILED.                   *)
VARIABLES lane, task, frees, run, at, failing

vars == <<lane, task, frees, run, at, failing>>

TypeOK ==
    /\ lane \in [L -> {"added", "idle", "running", "ended", "joined"}]
    /\ task \in [L -> {"none", "live", "freed"}]
    /\ frees \in [L -> 0..2]
    /\ run \in {"starting", "joining", "done", "failed"}
    /\ at \in 1..(Lanes + 1)
    /\ failing \in BOOLEAN

Init ==
    /\ lane \in [L -> {"added", "idle"}]
    /\ task = [i \in L |-> "none"]
    /\ frees = [i \in L |-> 0]
    /\ run = "starting"
    /\ at = 1
    /\ failing = FALSE

(* ---- RUN                                                                *)

Start ==
    /\ run = "starting"
    /\ at <= Lanes
    /\ lane[at] = "added"
    /\ lane' = [lane EXCEPT ![at] = "running"]
    /\ task' = [task EXCEPT ![at] = "live"]
    /\ at' = at + 1
    /\ UNCHANGED <<frees, run, failing>>

Skip ==
    /\ run = "starting"
    /\ at <= Lanes
    /\ lane[at] = "idle"
    /\ at' = at + 1
    /\ UNCHANGED <<lane, task, frees, run, failing>>

(* TASK:NEW threw: no task was made.                                       *)
NewFails ==
    /\ run = "starting"
    /\ at <= Lanes
    /\ lane[at] = "added"
    /\ run' = "joining"
    /\ at' = 1
    /\ failing' = TRUE
    /\ UNCHANGED <<lane, task, frees>>

(* TASK:ACTIVATE-WITH threw: the start kills and frees the task it made.   *)
ActivateFails ==
    /\ run = "starting"
    /\ at <= Lanes
    /\ lane[at] = "added"
    /\ frees' = [frees EXCEPT ![at] = @ + 1]
    /\ run' = "joining"
    /\ at' = 1
    /\ failing' = TRUE
    /\ UNCHANGED <<lane, task>>

Started ==
    /\ run = "starting"
    /\ at = Lanes + 1
    /\ run' = "joining"
    /\ at' = 1
    /\ UNCHANGED <<lane, task, frees, failing>>

Join ==
    /\ run = "joining"
    /\ at <= Lanes
    /\ task[at] = "live"
    /\ lane[at] = "ended"
    /\ lane' = [lane EXCEPT ![at] = "joined"]
    /\ task' = [task EXCEPT ![at] = "freed"]
    /\ frees' = [frees EXCEPT ![at] = @ + 1]
    /\ at' = at + 1
    /\ UNCHANGED <<run, failing>>

Pass ==
    /\ run = "joining"
    /\ at <= Lanes
    /\ task[at] # "live"
    /\ at' = at + 1
    /\ UNCHANGED <<lane, task, frees, run, failing>>

Joined ==
    /\ run = "joining"
    /\ at = Lanes + 1
    /\ run' = IF failing THEN "failed" ELSE "done"
    /\ UNCHANGED <<lane, task, frees, at, failing>>

Run == Start \/ Skip \/ NewFails \/ ActivateFails \/ Started \/ Join
       \/ Pass \/ Joined

(* ---- A lane's child                                                     *)

Ends(i) ==
    /\ lane[i] = "running"
    /\ lane' = [lane EXCEPT ![i] = "ended"]
    /\ UNCHANGED <<task, frees, run, at, failing>>

(* RUN has returned or thrown: TLC reads no deadlock here.                 *)
Over ==
    /\ run \in {"done", "failed"}
    /\ UNCHANGED vars

Next == Run \/ Over \/ \E i \in L : Ends(i)

(* RUN's own steps are weakly fair, as is each child's end; a failed       *)
(* start is not.                                                           *)
Fairness ==
    /\ WF_vars(Start \/ Skip \/ Started \/ Join \/ Pass \/ Joined)
    /\ \A i \in L : WF_vars(Ends(i))

Spec == Init /\ [][Next]_vars /\ Fairness

-----------------------------------------------------------------------------
(* Properties *)

(* RUN returns or throws only when every started lane is joined and its    *)
(* task freed.                                                             *)
EndsJoined ==
    run \in {"done", "failed"}
        => \A i \in L : lane[i] \in {"added", "idle", "joined"}
                        /\ task[i] # "live"

(* A run that returns has started and joined every lane with subjects.    *)
Collected == run = "done" => \A i \in L : lane[i] \in {"idle", "joined"}

FreedOnce == \A i \in L : frees[i] <= 1

(* RUN ends when every child ends.                                         *)
RunEnds == <>(run \in {"done", "failed"})
=============================================================================
