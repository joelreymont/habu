---- MODULE PgPipeFollows ----
(* Follows: every step of PgPipe that moves the drain, or reads an answer, *)
(* is one line of DRAIN-PIPE (PgPipeTable, which a test keeps equal to the *)
(* code's table) and every line's step moves as the line says. A NEXT-HEAD *)
(* line's step moves to reading while a send is unanswered and to          *)
(* syncing after the last. An OUT-OF-STEP line is named here by no step,   *)
(* so a read that runs one breaks Follows. Flight, which starts the next   *)
(* flight's drain at reading, is no line.                                  *)
EXTENDS PgPipe
T == INSTANCE PgPipeTable
Walks(l) ==
    CASE l = <<"reading", "kept", "reading">> -> Keep
      [] l = <<"reading", "aborted", "skipping">> -> Abort
      [] l = <<"reading", "ended", "NEXT-HEAD">> -> Store
      [] l = <<"skipping", "ended", "NEXT-HEAD">> -> Skip
      [] l = <<"syncing", "kept", "failing">> -> SyncKept
      [] l = <<"syncing", "sync", "synced">> -> Synced
      [] l = <<"failing", "ended", "failing">> -> FailEnd
      [] l = <<"failing", "sync", "synced">> -> SyncFailed
      [] OTHER -> FALSE
Moves(t) ==
    CASE t # "NEXT-HEAD" -> drain' = t
      [] head' < n -> drain' = "reading"
      [] OTHER -> drain' = "syncing"
Line(l) ==
    /\ wire # <<>>
    /\ drain = l[1] /\ Ev(Head(wire)) = l[2] /\ Moves(l[3])
Follows ==
    [][ /\ ((drain' # drain /\ ~Flight) \/ Read) =>
               \E l \in T!Lines : Line(l) /\ Walks(l)
        /\ \A l \in T!Lines : Walks(l) => Line(l) ]_vars
====
