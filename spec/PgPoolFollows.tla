---- MODULE PgPoolFollows ----
(* Follows: every step of PgPool that moves a borrower's state, but a     *)
(* borrow's start (Ask) and an end outside the table (HaltConnecting,      *)
(* SetupFailed, HaltResetting), is one line of BORROW-MACHINE              *)
(* (PgPoolTable, which a test keeps equal to the code's table), and every  *)
(* line's step moves as the line says.                                     *)
EXTENDS PgPool
T == INSTANCE PgPoolTable
Walks(b, l) ==
    CASE l = <<"asking", "idle", "holding">> -> \E c \in Conns : TakeIdle(b, c)
      [] l = <<"asking", "none", "connecting">> -> AskNone(b)
      [] l = <<"asking", "behind", "waiting">> -> AskBehind(b)
      [] l = <<"connecting", "connected", "setting-up">> -> Connected(b)
      [] l = <<"connecting", "full", "waiting">> -> Full(b)
      [] l = <<"connecting", "freed", "connecting">> -> Freed(b)
      [] l = <<"connecting", "crowded", "connecting">> -> Crowded(b)
      [] l = <<"connecting", "failed", "ended">> -> Failed(b)
      [] l = <<"setting-up", "ready", "holding">> -> SetUp(b)
      [] l = <<"waiting", "handed", "resetting">> -> Handed(b)
      [] l = <<"waiting", "vacated", "connecting">> -> Vacated(b)
      [] l = <<"waiting", "due", "waiting">> -> HeadDue(b)
      [] l = <<"waiting", "halted", "ended">> -> QuitQueue(b)
      [] l = <<"holding", "clean", "ended">> -> ReturnClean(b)
      [] l = <<"resetting", "ready", "holding">> -> ResetReady(b)
      [] l = <<"resetting", "failed", "asking">> -> ResetFailed(b)
      [] l = <<"holding", "dirty", "ended">> -> ReturnDirty(b)
      [] l = <<"holding", "broken", "ended">> -> ReturnBroken(b)
      [] OTHER -> FALSE
Line(b, l) == bst[b] = l[1] /\ bst'[b] = l[3]
Start(b) == bst[b] \in {"out", "ended"} /\ bst'[b] = "asking"
Follows ==
    [][\A b \in Borrowers :
          /\ (bst'[b] # bst[b] /\ bst'[b] # "out" /\ ~Start(b))
                => \E l \in T!Lines : Line(b, l) /\ Walks(b, l)
          /\ \A l \in T!Lines : Walks(b, l) => Line(b, l)]_vars
====
