---- MODULE PgPoolFollows ----
(* Follows: every step of PgPool that moves a borrower's state, but a     *)
(* borrow's start (Ask) and an end outside the table (HaltConnecting,      *)
(* HaltResetting), is                                                       *)
(* one line of BORROW-MACHINE (PgPoolTable, which a test keeps equal to    *)
(* the code's table), and every line's step moves as the line says.        *)
EXTENDS PgPool
T == INSTANCE PgPoolTable
Walks(b, l) ==
    CASE l = <<"asking", "idle", "resetting">> ->
              \E c \in Conns : TakeIdle(b, c)
      [] l = <<"asking", "none", "connecting">> -> AskNone(b)
      [] l = <<"asking", "behind", "waiting">> -> AskBehind(b)
      [] l = <<"asking", "closed", "ended">> -> AskClosed(b)
      [] l = <<"connecting", "connected", "holding">> -> Connected(b)
      [] l = <<"connecting", "full", "waiting">> -> Full(b)
      [] l = <<"connecting", "failed", "ended">> -> Failed(b)
      [] l = <<"waiting", "handed", "resetting">> -> Handed(b)
      [] l = <<"waiting", "vacated", "connecting">> -> Vacated(b)
      [] l = <<"waiting", "closed", "ended">> -> WaitClosed(b)
      [] l = <<"waiting", "halted", "ended">> -> QuitQueue(b)
      [] l = <<"holding", "clean", "ended">> -> ReturnClean(b)
      [] l = <<"resetting", "ready", "holding">> -> ResetReady(b)
      [] l = <<"resetting", "failed", "connecting">> -> ResetFailed(b)
      [] l = <<"holding", "dirty", "ended">> -> ReturnDirty(b)
      [] l = <<"holding", "broken", "ended">> -> ReturnBroken(b)
      [] OTHER -> FALSE
Line(b, l) == bst[b] = l[1] /\ bst'[b] = l[3]
Follows ==
    [][\A b \in Borrowers :
          /\ (bst'[b] # bst[b] /\ bst'[b] \notin {"asking", "out"})
                => \E l \in T!Lines : Line(b, l) /\ Walks(b, l)
          /\ \A l \in T!Lines : Walks(b, l) => Line(b, l)]_vars
====
