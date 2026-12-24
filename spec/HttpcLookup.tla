----------------------------- MODULE HttpcLookup -----------------------------
\* HTTPC's name lookup (src/lib/net/httpc.f): one SEND at a time makes the
\* lookups in order, each a heap query with an eventfd and a task of its own
\* (ASK src/lib/net/httpc.f:680). The task runs getaddrinfo, then a CAS from
\* asked to answered; past it, it writes the eventfd and returns, else, the
\* SEND having left, it frees the list and closes the eventfd, reaps ORPHANS
\* and pushes its query there (LOOKUP-RUN src/lib/net/httpc.f:658,
\* ORPHAN src/lib/net/httpc.f:652). SEND waits on the eventfd until it is
\* written or the deadline passes, then makes the CAS from asked to left; one
\* that meets answered releases the task with KILL and gives back the task,
\* the eventfd and the query, the list going to the conn
\* (RESOLVE src/lib/net/httpc.f:724, TAKE src/lib/net/httpc.f:707). Each
\* RESOLVE first reaps ORPHANS: it takes the stack whole, then KILLs and
\* frees each task and query on it (REAP src/lib/net/httpc.f:636); a later
\* SEND's RESOLVE is Reap with no lookup after it.
\*
\* KILL is modelled as a wait for the task's end, which comes with no
\* getaddrinfo left (KillPast). Its halt is served only at a PAUSE
\* (PAUSE src/lib/task.f:1499), which the body does not reach where a KILL
\* overlaps it, in its write or after its push. Left out: SENDs on other
\* conns and tasks, each another taker and pusher of ORPHANS as the lookup
\* tasks here are; a host that is an address, which RESOLVE answers after
\* its REAP on the SEND's own task with no lookup task, as the bare Reap
\* here (NUMERIC src/lib/net/httpc.f:714); a task that cannot start, which
\* gives back what ASK made on the SEND's own task and answers failed
\* (START src/lib/net/httpc.f:669); and the CAS loops of the stack, each one
\* atomic exchange or push here.
EXTENDS Naturals

\* N: the lookups the SENDs make.
CONSTANTS N

ASSUME N \in Nat \ {0}

Lookups == 1..N
Takers == {0} \cup Lookups              \* 0 the SEND, l the task of lookup l

\* stage: the query's CAS cell. tpc: where lookup l's task is. task: its
\* record. rec, efd, list: the query, its eventfd and getaddrinfo's list,
\* "conn" once TAKE put it in the conn. written: the task wrote the
\* eventfd. way: whether TAKE or the task's orphan path gave the query
\* back. orphans: ORPHANS. taken: the queries a REAP took from it, per
\* taker. pc, cur: the SEND's place and its lookup, 0 for none; made: the
\* lookups made. bad: the faults a step made: "use" a query touched once
\* freed, "double" a resource given back twice, "write" an eventfd written
\* once closed, "twice" a query given back by both ways.
VARIABLES stage, tpc, task, rc, rec, efd, list, written, way, orphans,
          taken, pc, cur, made, bad

vars == <<stage, tpc, task, rc, rec, efd, list, written, way, orphans,
          taken, pc, cur, made, bad>>

TypeOK ==
    /\ stage \in [Lookups -> {"none", "asked", "answered", "left"}]
    /\ tpc \in [Lookups -> {"none", "resolving", "answered", "writing",
                            "orphaned", "reaping", "returned"}]
    /\ task \in [Lookups -> {"none", "running", "ended", "released", "freed"}]
    /\ rc \in [Lookups -> {"none", "ok", "fail"}]
    /\ rec \in [Lookups -> {"none", "held", "freed"}]
    /\ efd \in [Lookups -> {"none", "open", "closed"}]
    /\ list \in [Lookups -> {"none", "held", "conn", "freed"}]
    /\ written \in [Lookups -> BOOLEAN]
    /\ way \in [Lookups -> {"none", "take", "orphan"}]
    /\ orphans \subseteq Lookups
    /\ taken \in [Takers -> SUBSET Lookups]
    /\ pc \in {"idle", "reaping", "waiting", "deciding", "releasing"}
    /\ cur \in {0} \cup Lookups
    /\ made \in 0..N
    /\ bad \subseteq {"use", "double", "write", "twice"}

Init ==
    /\ stage = [l \in Lookups |-> "none"]
    /\ tpc = [l \in Lookups |-> "none"]
    /\ task = [l \in Lookups |-> "none"]
    /\ rc = [l \in Lookups |-> "none"]
    /\ rec = [l \in Lookups |-> "none"]
    /\ efd = [l \in Lookups |-> "none"]
    /\ list = [l \in Lookups |-> "none"]
    /\ written = [l \in Lookups |-> FALSE]
    /\ way = [l \in Lookups |-> "none"]
    /\ orphans = {}
    /\ taken = [t \in Takers |-> {}]
    /\ pc = "idle"
    /\ cur = 0
    /\ made = 0
    /\ bad = {}

\* The faults a step that touches query l, or gives back X of it, makes.
Touch(l) == IF rec[l] = "held" THEN {} ELSE {"use"}
Again(x) == IF x \in {"freed", "closed"} THEN {"double"} ELSE {}

\* ---- The SEND

\* RESOLVE's REAP takes ORPHANS whole; a bare reap is a later SEND's.
Reap ==
    /\ pc = "idle"
    /\ made < N \/ orphans # {}
    /\ pc' = "reaping"
    /\ taken' = [taken EXCEPT ![0] = orphans]
    /\ orphans' = {}
    /\ UNCHANGED <<stage, tpc, task, rc, rec, efd, list, written, way, cur,
                   made, bad>>

\* REAP-ONE reads the task from the query, and its KILL returns once the
\* task has ended; one of a task already given back is a query reaped twice.
Kill(t, m) ==
    /\ m \in taken[t]
    /\ task[m] \in {"ended", "freed"}
    /\ bad' = bad \cup Touch(m) \cup Again(task[m])
    /\ IF task[m] = "ended"
          THEN /\ task' = [task EXCEPT ![m] = "released"]
               /\ UNCHANGED taken
          ELSE /\ taken' = [taken EXCEPT ![t] = @ \ {m}]
               /\ UNCHANGED task
    /\ UNCHANGED <<stage, tpc, rc, rec, efd, list, written, way, orphans,
                   pc, cur, made>>

\* FREE of the released task, then of the query.
Free(t, m) ==
    /\ m \in taken[t]
    /\ task[m] = "released"
    /\ task' = [task EXCEPT ![m] = "freed"]
    /\ rec' = [rec EXCEPT ![m] = "freed"]
    /\ bad' = bad \cup Again(rec[m])
    /\ taken' = [taken EXCEPT ![t] = @ \ {m}]
    /\ UNCHANGED <<stage, tpc, rc, efd, list, written, way, orphans, pc, cur,
                   made>>

\* ASK's query, eventfd and running task, once the reap is done; a bare
\* reap goes back to idle.
Start ==
    /\ pc = "reaping" /\ taken[0] = {}
    /\ IF made < N
          THEN LET l == made + 1 IN
               /\ stage' = [stage EXCEPT ![l] = "asked"]
               /\ tpc' = [tpc EXCEPT ![l] = "resolving"]
               /\ task' = [task EXCEPT ![l] = "running"]
               /\ rec' = [rec EXCEPT ![l] = "held"]
               /\ efd' = [efd EXCEPT ![l] = "open"]
               /\ pc' = "waiting" /\ cur' = l /\ made' = l
          ELSE /\ pc' = "idle"
               /\ UNCHANGED <<stage, tpc, task, rec, efd, cur, made>>
    /\ UNCHANGED <<rc, list, written, way, orphans, taken, bad>>

\* The poll finds the eventfd written.
Ready ==
    /\ pc = "waiting" /\ written[cur]
    /\ pc' = "deciding"
    /\ UNCHANGED <<stage, tpc, task, rc, rec, efd, list, written, way,
                   orphans, taken, cur, made, bad>>

\* The poll ends at the deadline, whatever the task does.
Timeout ==
    /\ pc = "waiting"
    /\ pc' = "deciding"
    /\ UNCHANGED <<stage, tpc, task, rc, rec, efd, list, written, way,
                   orphans, taken, cur, made, bad>>

\* SEND's CAS meets asked: it leaves the query to the task and touches it
\* no more.
Leave ==
    /\ pc = "deciding" /\ stage[cur] = "asked"
    /\ stage' = [stage EXCEPT ![cur] = "left"]
    /\ bad' = bad \cup Touch(cur)
    /\ pc' = "idle" /\ cur' = 0
    /\ UNCHANGED <<tpc, task, rc, rec, efd, list, written, way, orphans,
                   taken, made>>

\* SEND's CAS meets answered: the query is SEND's.
Meet ==
    /\ pc = "deciding" /\ stage[cur] = "answered"
    /\ bad' = bad \cup Touch(cur)
    /\ pc' = "releasing"
    /\ UNCHANGED <<stage, tpc, task, rc, rec, efd, list, written, way,
                   orphans, taken, cur, made>>

\* TAKE: the KILL returns once the task has ended; FREE, close, the list to
\* the conn, the query freed.
Take ==
    /\ pc = "releasing" /\ task[cur] = "ended"
    /\ task' = [task EXCEPT ![cur] = "freed"]
    /\ efd' = [efd EXCEPT ![cur] = "closed"]
    /\ list' = [list EXCEPT ![cur] = IF rc[cur] = "ok" THEN "conn" ELSE @]
    /\ rec' = [rec EXCEPT ![cur] = "freed"]
    /\ way' = [way EXCEPT ![cur] = "take"]
    /\ bad' = bad \cup Touch(cur) \cup Again(efd[cur])
              \cup (IF way[cur] # "none" THEN {"twice"} ELSE {})
    /\ pc' = "idle" /\ cur' = 0
    /\ UNCHANGED <<stage, tpc, rc, written, orphans, taken, made>>

\* The conn's UNLIST, after DIAL or at UNSENT.
Unlist(l) ==
    /\ list[l] = "conn"
    /\ list' = [list EXCEPT ![l] = "freed"]
    /\ UNCHANGED <<stage, tpc, task, rc, rec, efd, written, way, orphans,
                   taken, pc, cur, made, bad>>

\* ---- Lookup l's task

\* getaddrinfo returns, its rc stored in the query.
Answer(l) ==
    /\ tpc[l] = "resolving"
    /\ \E r \in {"ok", "fail"} :
          /\ rc' = [rc EXCEPT ![l] = r]
          /\ list' = [list EXCEPT ![l] = IF r = "ok" THEN "held" ELSE @]
    /\ tpc' = [tpc EXCEPT ![l] = "answered"]
    /\ bad' = bad \cup Touch(l)
    /\ UNCHANGED <<stage, task, rec, efd, written, way, orphans, taken, pc,
                   cur, made>>

\* The task's CAS. Past one that meets asked, the write reads the eventfd
\* from the query, which SEND frees only once it has released the task.
Cas(l) ==
    /\ tpc[l] = "answered"
    /\ bad' = bad \cup Touch(l)
    /\ IF stage[l] = "asked"
          THEN /\ stage' = [stage EXCEPT ![l] = "answered"]
               /\ tpc' = [tpc EXCEPT ![l] = "writing"]
               /\ UNCHANGED way
          ELSE /\ tpc' = [tpc EXCEPT ![l] = "orphaned"]
               /\ way' = [way EXCEPT ![l] = "orphan"]
               /\ UNCHANGED stage
    /\ UNCHANGED <<task, rc, rec, efd, list, written, orphans, taken, pc,
                   cur, made>>

Write(l) ==
    /\ tpc[l] = "writing"
    /\ written' = [written EXCEPT ![l] = TRUE]
    /\ bad' = bad \cup Touch(l)
              \cup (IF efd[l] = "open" THEN {} ELSE {"write"})
    /\ tpc' = [tpc EXCEPT ![l] = "returned"]
    /\ UNCHANGED <<stage, task, rc, rec, efd, list, way, orphans, taken, pc,
                   cur, made>>

\* ORPHAN: the list freed, the eventfd closed, then ORPHANS taken whole.
Orphan(l) ==
    /\ tpc[l] = "orphaned"
    /\ list' = [list EXCEPT ![l] = IF @ = "held" THEN "freed" ELSE @]
    /\ efd' = [efd EXCEPT ![l] = "closed"]
    /\ bad' = bad \cup Touch(l) \cup Again(efd[l])
    /\ taken' = [taken EXCEPT ![l] = orphans]
    /\ orphans' = {}
    /\ tpc' = [tpc EXCEPT ![l] = "reaping"]
    /\ UNCHANGED <<stage, task, rc, rec, written, way, pc, cur, made>>

\* Its last shared step: the query pushed on ORPHANS.
Push(l) ==
    /\ tpc[l] = "reaping" /\ taken[l] = {}
    /\ orphans' = orphans \cup {l}
    /\ bad' = bad \cup Touch(l)
    /\ tpc' = [tpc EXCEPT ![l] = "returned"]
    /\ UNCHANGED <<stage, task, rc, rec, efd, list, written, way, taken, pc,
                   cur, made>>

\* The body has returned; the thread ends and the KILL may return.
End(l) ==
    /\ tpc[l] = "returned" /\ task[l] = "running"
    /\ task' = [task EXCEPT ![l] = "ended"]
    /\ UNCHANGED <<stage, tpc, rc, rec, efd, list, written, way, orphans,
                   taken, pc, cur, made, bad>>

\* Every lookup made and everything given back: nothing more happens.
Done ==
    /\ pc = "idle" /\ made = N /\ orphans = {}
    /\ \A l \in Lookups : task[l] = "freed" /\ list[l] \in {"none", "freed"}
    /\ UNCHANGED vars

Next ==
    \/ Reap \/ Start \/ Ready \/ Timeout \/ Leave \/ Meet \/ Take
    \/ \E t \in Takers, m \in Lookups : Kill(t, m) \/ Free(t, m)
    \/ \E l \in Lookups :
          Unlist(l) \/ Answer(l) \/ Cas(l) \/ Write(l) \/ Orphan(l)
          \/ Push(l) \/ End(l)
    \/ Done

\* A written eventfd wakes the poll, the deadline passes, and every task
\* past getaddrinfo and the SEND go on; a later SEND reaps.
Fair ==
    /\ WF_vars(Reap) /\ WF_vars(Start) /\ WF_vars(Ready) /\ WF_vars(Timeout)
    /\ WF_vars(Leave) /\ WF_vars(Meet) /\ WF_vars(Take)
    /\ \A t \in Takers, m \in Lookups : WF_vars(Kill(t, m) \/ Free(t, m))
    /\ \A l \in Lookups :
          /\ WF_vars(Unlist(l)) /\ WF_vars(Cas(l)) /\ WF_vars(Write(l))
          /\ WF_vars(Orphan(l)) /\ WF_vars(Push(l)) /\ WF_vars(End(l))

\* And getaddrinfo returns.
Fairness == Fair /\ \A l \in Lookups : WF_vars(Answer(l))

Spec == Init /\ [][Next]_vars /\ Fairness

\* getaddrinfo may never return.
BoundedSpec == Init /\ [][Next]_vars /\ Fair

\* No query is touched once given up, nothing is given back twice, no
\* eventfd is written once closed, and no query goes back both ways.
Safe == bad = {}

\* A KILL waits only on a task past its last shared step: one that pushed
\* its query, or one SEND's CAS found answered, whose write never blocks.
KillPast ==
    /\ \A t \in Takers : \A m \in taken[t] : tpc[m] = "returned"
    /\ pc = "releasing" => tpc[cur] \in {"writing", "returned"}

\* RESOLVE ends by its deadline whatever getaddrinfo does: under BoundedSpec,
\* a SEND in its REAP, its wait or its TAKE comes back to idle.
Bounded == pc # "idle" ~> pc = "idle"

\* Under fairness every query, task, eventfd and list goes back.
GivenBack ==
    <>[](\A l \in Lookups :
            /\ rec[l] = "freed" /\ task[l] = "freed" /\ efd[l] = "closed"
            /\ list[l] \in {"none", "freed"})

==============================================================================
