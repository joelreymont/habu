---- MODULE ClearanceFollows ----
\* Follows: every step of Clearance that moves the machine, a MOVE
\* (clearance.f) or a step that changes the stage, is one line of STAGES
\* (ClearanceTable, which src/lib/browser/clearance-test.f keeps equal to the
\* code's table), and every line's step moves as the line says: a line's
\* step is the one that senses its cue in its state, and a line to SETTLED
\* moves to done once the deciding request's last hop's lines are held, else
\* to decided (SETTLED); only TICK's line, the box line that moves, may
\* instead throw and keep its state. No step but a MOVE changes the stage.
EXTENDS Clearance
T == INSTANCE ClearanceTable

\* Every line's states are STAGES states or SETTLED, and its input a cue
\* the model senses: a line the code's table gains with any other is one
\* the model never steps.
ASSUME \A l \in T!Lines :
           /\ l[1] \in Stages
           /\ l[2] \in Cues
           /\ l[3] \in Stages \cup {"SETTLED"}

\* A step that decides names its request; any other, which no SETTLED line
\* may be, answers no stage.
To(l) ==
    CASE l[3] # "SETTLED" -> l[3]
      [] request' \in Navs -> Settled(reqs', request')
      [] OTHER -> None
\* MOVE stores the cue before the line's action runs, so an action that
\* throws leaves the stage unstored and ends the run. A line whose action
\* always throws keeps its state; the box line that moves, TICK's, is the
\* one whose action may either move or throw.
Line(l) ==
    /\ stage = l[1]
    /\ \/ stage' = To(l)
       \/ l[2] = "box" /\ l[3] # l[1] /\ pc' = "thrown" /\ UNCHANGED stage
Walks(l) == stage = l[1] /\ cue' = l[2]
Follows ==
    [][ /\ (stage' # stage \/ cue' # None) =>
               \E l \in T!Lines : Walks(l) /\ Line(l)
        /\ \A l \in T!Lines : Walks(l) => Line(l) ]_vars
====
