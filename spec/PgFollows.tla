---- MODULE PgFollows ----
(* Follows: every step of Pg that moves the exchange, or runs a line, is   *)
(* one line of EXCHANGE (PgTable, which a test keeps equal to the code's   *)
(* table) and every line's step moves as the line says. No other step      *)
(* moves it; a line not named here is an OUT-OF-TURN line, which no step  *)
(* runs.                                                                   *)
EXTENDS Pg
T == INSTANCE PgTable
Closes(s) == at = s /\ (Close \/ WaitLost)
Walks(l) ==
    CASE l = <<"closed", "open", "starting">> -> Open
      [] l = <<"closed", "close", "closed">> -> Unopened
      [] l = <<"starting", "poll", "connecting">> -> FirstPoll
      [] l = <<"starting", "close", "closed">> -> Closes("starting")
      [] l = <<"connecting", "connected", "idle">> -> Connected
      [] l = <<"connecting", "close", "closed">> -> Closes("connecting")
      [] l = <<"idle", "send", "pending">> -> Send
      [] l = <<"idle", "close", "closed">> -> Closes("idle") \/ Dropped
      [] l = <<"pending", "unsent", "idle">> -> Unsent
      [] l = <<"pending", "copy", "copying">> -> CopyBegins
      [] l = <<"pending", "done", "idle">> -> at = "pending" /\ Answered
      [] l = <<"pending", "close", "closed">> -> Closes("pending")
      [] l = <<"copying", "done", "idle">> -> at = "copying" /\ Answered
      [] l = <<"copying", "close", "closed">> -> Closes("copying")
      [] OTHER -> FALSE
Line(l) == at = l[1] /\ at' = l[3]
Follows ==
    [][ /\ (at' # at \/ Unopened) => \E l \in T!Lines : Line(l) /\ Walks(l)
        /\ \A l \in T!Lines : Walks(l) => Line(l) ]_vars
====
