---- MODULE DoesFrameFollows ----
(* Follows: every step of DoesFrame that moves the frame is one line of    *)
(* DOES-FRAME (DoesFrameTable, which a test keeps equal to the code's      *)
(* table) and every line's step moves as the line says. A line's step is   *)
(* the one that sends its input, taken in its state.                       *)
EXTENDS DoesFrame
T == INSTANCE DoesFrameTable
Sends(i) ==
    CASE i = "start"    -> Begin
      [] i = "head"     -> HeadDone
      [] i = "clause"   -> ClauseDone
      [] i = "publish"  -> Publish
      [] i = "commit"   -> Commit
      [] i = "withheld" -> SettleWithheld
      [] i = "fail"     -> SettleFail
      [] OTHER          -> FALSE
Walks(l) == frame = l[1] /\ Sends(l[2])
Line(l) == frame = l[1] /\ frame' = l[3]
Follows ==
    [][ /\ frame' # frame => \E l \in T!Lines : Line(l) /\ Walks(l)
        /\ \A l \in T!Lines : Walks(l) => Line(l) ]_vars
====
