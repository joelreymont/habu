---- MODULE CopyExchangeFollows ----
(* Follows: every step of CopyExchange that moves the copy is one line of  *)
(* COPY-EXCHANGE (CopyExchangeTable, which a test keeps equal to the       *)
(* code's table) and every line's step moves as the line says. TURNS runs  *)
(* the machine again from copying after the body's turn; no line does.     *)
EXTENDS CopyExchange
T == INSTANCE CopyExchangeTable
Walks(l) ==
    CASE l = <<"starting", "wanted", "copying">> -> Wanted
      [] l = <<"starting", "failed", "finishing">> -> StartFailed
      [] l = <<"starting", "other", "refusing">> -> Other
      [] l = <<"starting", "lost", "closed">> -> StartLost
      [] l = <<"copying", "ready", "turn">> -> Ready
      [] l = <<"copying", "done", "finishing">> -> CopyDone
      [] l = <<"copying", "threw", "settling">> -> Threw
      [] l = <<"copying", "lost", "closed">> -> CopyLost
      [] l = <<"refusing", "cleared", "rejected">> -> Refused
      [] l = <<"refusing", "lost", "closed">> -> RefuseLost
      [] l = <<"finishing", "ok", "done">> -> Ok
      [] l = <<"finishing", "failed", "rejected">> -> FinishFailed
      [] l = <<"finishing", "lost", "closed">> -> FinishLost
      [] l = <<"settling", "cleared", "rethrown">> -> Cleared
      [] l = <<"settling", "lost", "abandoned">> -> SettleLost
      [] OTHER -> FALSE
Line(l) == at = l[1] /\ at' = l[3]
Follows ==
    [][ /\ at' # at => \/ \E l \in T!Lines : Line(l) /\ Walks(l)
                       \/ Turn
        /\ \A l \in T!Lines : Walks(l) => Line(l) ]_vars
====
