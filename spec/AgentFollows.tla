---- MODULE AgentFollows ----
\* Follows: every step of Agent that runs a TURNING line is one line of
\* AgentTable; CloseFollows: every step that runs a SETTLING line is one line
\* of AgentCloseTable (each of which a test keeps equal to the code's table).
\* Each line's step moves as the line says, a line to GOING to limited once
\* the spend after it is at the limit, else to asking; a TURNING line's step
\* is the one that sensed the line's input, a SETTLING line's the one between
\* its two states, which no other line joins. So no two lines tie to the same
\* step, and a line deleted from a table fails its property. No other step
\* moves an agent's stage or settle state but one that changes its life: a
\* worker made, set up and refused, reset by the lead's WORKED line, or an
\* agent ended, unwound or freed.
EXTENDS Agent
T == INSTANCE AgentTable
C == INSTANCE AgentCloseTable

\* The lines Walks and Closes step: a line the code's table gains fails here
\* until the model steps it, as one it loses fails Follows or CloseFollows.
Walked ==
    {<<"asking", "plain", "running">>, <<"asking", "worker", "working">>,
     <<"asking", "ungiven", "limited">>, <<"asking", "unknown", "GOING">>,
     <<"asking", "message", "GOING">>, <<"asking", "cut", "GOING">>,
     <<"asking", "free", "failed">>, <<"asking", "failed", "failed">>,
     <<"running", "more", "GOING">>, <<"running", "finished", "done">>,
     <<"running", "halted", "stopped">>, <<"running", "failed", "failed">>,
     <<"working", "more", "GOING">>, <<"working", "failed", "failed">>}
Settled ==
    {<<"marking", "clear", "closed">>, <<"marking", "marked", "awaiting">>,
     <<"awaiting", "cancelled", "closed">>, <<"awaiting", "faulted", "faulted">>}
ASSUME T!Lines \subseteq Walked /\ C!Lines \subseteq Settled

Walks(a, l) ==
    CASE l = <<"asking", "plain", "running">> -> Plain(a)
      [] l = <<"asking", "worker", "working">> -> Worker(a)
      [] l = <<"asking", "ungiven", "limited">> -> Ungiven(a)
      [] l = <<"asking", "unknown", "GOING">> -> Unknown(a)
      [] l = <<"asking", "message", "GOING">> -> Message(a)
      [] l = <<"asking", "cut", "GOING">> -> Cut(a)
      [] l = <<"asking", "free", "failed">> -> Free(a)
      [] l = <<"asking", "failed", "failed">> -> Fault(a)
      [] l = <<"running", "more", "GOING">> -> RanMore(a)
      [] l = <<"running", "finished", "done">> -> Finished(a)
      [] l = <<"running", "halted", "stopped">> -> Stopped(a)
      [] l = <<"running", "failed", "failed">> -> RanFailed(a)
      [] l = <<"working", "more", "GOING">> -> a = L /\ WorkedMore
      [] l = <<"working", "failed", "failed">> -> a = L /\ WorkedFailed
      [] OTHER -> FALSE

Closes(a, l) ==
    CASE l = <<"marking", "clear", "closed">> -> Clear(a)
      [] l = <<"marking", "marked", "awaiting">> -> Marked(a)
      [] l = <<"awaiting", "cancelled", "closed">> -> Cancelled(a)
      [] l = <<"awaiting", "faulted", "faulted">> -> Faulted(a)
      [] OTHER -> FALSE

Line(a, l) ==
    /\ stage[a] = l[1]
    /\ sensed'[a] = l[2]
    /\ stage'[a] = IF l[3] = "GOING" THEN Going(a, own', workers') ELSE l[3]

CloseLine(a, l) == sst[a] = l[1] /\ sst'[a] = l[3]

Turned(a) ==
    Asked(a) \/ Running(a) \/ (a = L /\ (WorkedMore \/ WorkedFailed))

Lived(a) == life'[a] # life[a]

Follows ==
    [][\A a \in Agents :
          /\ Turned(a) => \E l \in T!Lines : Line(a, l) /\ Walks(a, l)
          /\ \A l \in T!Lines : Walks(a, l) => Line(a, l)
          /\ (stage'[a] # stage[a] /\ ~Lived(a)) => Turned(a)]_vars

CloseFollows ==
    [][\A a \in Agents :
          /\ Settles(a) => \E l \in C!Lines : CloseLine(a, l) /\ Closes(a, l)
          /\ \A l \in C!Lines : Closes(a, l) => CloseLine(a, l)
          /\ (sst'[a] # sst[a] /\ ~Lived(a)) => Settles(a)]_vars
====
