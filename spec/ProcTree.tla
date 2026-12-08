------------------------------- MODULE ProcTree -------------------------------
(* The walk that freezes a process tree before KILL-TREE kills it          *)
(* (src/lib/process-tree.f SETTLE), on Linux. Each process of the tree has *)
(* one thread. It runs, spawns, sleeps in a spawn, or sleeps in a call     *)
(* that makes no process; a stop sent to it waits for the end of the call  *)
(* it is in, and a spawn in progress still makes its child. A stranger may *)
(* resume a process, which drops its pending stop, Resumes times in all. A *)
(* check reads the members one at a time and sends a stop to each that has *)
(* none; a listing reads the processes one at a time in any order, and     *)
(* joins and stops whoever's parent is a member. It ends once it has read  *)
(* every process born before it began; one born since it may miss. Each    *)
(* check, listing and wait on a held member spends a step of the walk's    *)
(* Budget, and a check that finds threads stopping spends none; a walk     *)
(* that has spent it is cut off before its next step. Groups, a member's   *)
(* death and the kill itself are left out.                                 *)
EXTENDS Naturals

CONSTANTS Procs, Root, Resumes, Budget

ASSUME Root \in Procs /\ Resumes \in Nat /\ Budget \in Nat \ {0}

Phases == {"freezing", "sweeping", "holding", "listing", "confirming",
           "frozen", "overrun"}
Checks == {"freezing", "holding", "confirming"}
Lists == {"sweeping", "listing"}
Freezes == {"settled", "stopping", "held", "awake"}
None == "none"

(* run: "unborn", "free" in its own code, "spawning", "blocked" asleep in  *)
(* a spawn, "asleep" in a call that makes no process, "stopped". parent: a born process's. pend: a     *)
(* stop sent and not yet taken. left: resumes to come. phase: the walk's.  *)
(* members: who has joined. todo: whom this check or listing has yet to    *)
(* read. worst: the least settled freeze this check has read. grown: this  *)
(* listing added a member. resumed: a process was resumed since the last   *)
(* confirming began. spent: the steps of Budget the walk has spent.        *)
VARIABLES run, parent, pend, left, phase, members, todo, worst, grown,
          resumed, spent

procs == <<run, parent, pend, left>>
walk == <<phase, members, todo, worst, grown, spent>>
vars == <<run, parent, pend, left, phase, members, todo, worst, grown,
          resumed, spent>>

Born == {p \in Procs : run[p] # "unborn"}

TypeOK ==
    /\ run \in [Procs -> {"unborn", "free", "spawning", "blocked", "asleep",
                          "stopped"}]
    /\ parent \in [Procs -> Procs \cup {None}]
    /\ pend \in [Procs -> BOOLEAN]
    /\ left \in 0..Resumes
    /\ phase \in Phases
    /\ members \subseteq Procs
    /\ todo \subseteq Procs
    /\ worst \in Freezes
    /\ grown \in BOOLEAN
    /\ resumed \in BOOLEAN
    /\ spent \in 0..Budget

(* The walk begins with the named process joined and its stop sent.        *)
Init ==
    /\ run \in [Procs -> {"unborn", "free", "spawning", "blocked", "asleep"}]
    /\ \A p \in Procs : (run[p] # "unborn") <=> (p = Root)
    /\ parent = [p \in Procs |-> None]
    /\ pend = [p \in Procs |-> p = Root]
    /\ left = Resumes
    /\ phase = "freezing"
    /\ members = {Root}
    /\ todo = {Root}
    /\ worst = "settled"
    /\ grown = FALSE
    /\ resumed = FALSE
    /\ spent = 0

(* ---- The processes                                                      *)

(* A process with a stop pending takes it before its own code runs.        *)
Back(p) == IF pend[p] THEN "stopped" ELSE "free"

Enter(p) ==
    /\ run[p] = "free" /\ ~pend[p]
    /\ \E c \in {"spawning", "blocked", "asleep"} : run' = [run EXCEPT ![p] = c]
    /\ UNCHANGED <<parent, pend, left, walk, resumed>>

Spawned(p) ==
    /\ run[p] \in {"spawning", "blocked"}
    /\ \E c \in Procs :
         /\ run[c] = "unborn"
         /\ run' = [run EXCEPT ![p] = Back(p), ![c] = "free"]
         /\ parent' = [parent EXCEPT ![c] = p]
    /\ pend' = [pend EXCEPT ![p] = FALSE]
    /\ UNCHANGED <<left, walk, resumed>>

(* A call that ends and leaves no child; a spawn may fail.                 *)
Return(p) ==
    /\ run[p] \in {"spawning", "blocked", "asleep"}
    /\ run' = [run EXCEPT ![p] = Back(p)]
    /\ pend' = [pend EXCEPT ![p] = FALSE]
    /\ UNCHANGED <<parent, left, walk, resumed>>

TakeStop(p) ==
    /\ run[p] = "free" /\ pend[p]
    /\ run' = [run EXCEPT ![p] = "stopped"]
    /\ pend' = [pend EXCEPT ![p] = FALSE]
    /\ UNCHANGED <<parent, left, walk, resumed>>

Resume(p) ==
    /\ left > 0 /\ run[p] # "unborn"
    /\ left' = left - 1
    /\ run' = [run EXCEPT ![p] = IF @ = "stopped" THEN "free" ELSE @]
    /\ pend' = [pend EXCEPT ![p] = FALSE]
    /\ resumed' = TRUE
    /\ UNCHANGED <<parent, walk>>

(* ---- The walk                                                           *)

(* What a read of p may answer: the /proc file that names the call of a    *)
(* thread asleep may be closed to the walker.                              *)
Reads(p) ==
    IF run[p] = "stopped" THEN {"settled"}
    ELSE IF ~pend[p] THEN {"awake"}
    ELSE IF run[p] = "asleep" THEN {"settled", "held"}
    ELSE IF run[p] = "blocked" THEN {"held"}
    ELSE {"stopping"}

Rank(f) == CASE f = "settled" -> 0 [] f = "stopping" -> 1
             [] f = "held" -> 2 [] f = "awake" -> 3

Worse(f, g) == IF Rank(f) >= Rank(g) THEN f ELSE g

CheckOne ==
    /\ phase \in Checks
    /\ \E p \in todo, f \in Freezes :
         /\ f \in Reads(p)
         /\ worst' = Worse(worst, f)
         /\ pend' = IF f = "awake" THEN [pend EXCEPT ![p] = TRUE] ELSE pend
         /\ todo' = todo \ {p}
    /\ UNCHANGED <<run, parent, left, phase, members, grown, resumed, spent>>

(* The phase begins, and a check or listing with it.                       *)
Go(next) ==
    /\ phase' = next
    /\ todo' = IF next \in Checks THEN members
               ELSE IF next \in Lists THEN Born ELSE {}
    /\ worst' = "settled"
    /\ grown' = FALSE
    /\ resumed' = IF next = "confirming" THEN FALSE ELSE resumed
    /\ UNCHANGED <<run, parent, pend, left, members>>

(* spent after n more steps of the budget.                                 *)
Counted(n) == IF spent + n >= Budget THEN Budget ELSE spent + n

(* The phase a walk that has spent s goes to next: SETTLE tests the budget *)
(* before every step.                                                      *)
After(next, s) == IF next # "frozen" /\ s = Budget THEN "overrun" ELSE next

(* A held member in holding is slept on: the check and the wait.           *)
Checked ==
    /\ phase \in Checks /\ todo = {}
    /\ LET next == CASE worst = "settled" ->
                           (IF phase = "confirming" THEN "frozen" ELSE "listing")
                      [] worst = "stopping" ->
                           (IF phase = "holding" THEN "holding" ELSE "freezing")
                      [] worst = "held" ->
                           (IF phase = "holding" THEN "holding" ELSE "sweeping")
                      [] worst = "awake" -> "freezing"
           s == IF worst = "stopping" THEN spent
                ELSE Counted(IF worst = "held" /\ phase = "holding" THEN 2 ELSE 1)
       IN  spent' = s /\ Go(After(next, s))

(* A process born since the listing began is read too, or is not.          *)
Join(p) ==
    /\ members' = members \cup {p}
    /\ pend' = [pend EXCEPT ![p] = run[p] # "stopped"]
    /\ grown' = TRUE

ListOne ==
    /\ phase \in Lists
    /\ \E p \in Born :
         /\ p \in todo \/ p \notin members
         /\ todo' = todo \ {p}
         /\ IF p \notin members /\ parent[p] \in members
            THEN Join(p)
            ELSE /\ p \in todo
                 /\ UNCHANGED <<members, pend, grown>>
    /\ UNCHANGED <<run, parent, left, phase, worst, resumed, spent>>

Listed ==
    /\ phase \in Lists /\ todo = {}
    /\ LET next == IF grown THEN "freezing"
                   ELSE IF phase = "sweeping" THEN "holding" ELSE "confirming"
       IN  spent' = Counted(1) /\ Go(After(next, Counted(1)))

Walk == CheckOne \/ Checked \/ ListOne \/ Listed

Ended ==
    /\ phase \in {"frozen", "overrun"}
    /\ UNCHANGED vars

Next ==
    \/ \E p \in Procs : Enter(p) \/ Spawned(p) \/ Return(p) \/ TakeStop(p)
                        \/ Resume(p)
    \/ Walk
    \/ Ended

(* A running spawn ends and every stop is taken; a call asleep may never   *)
(* end, as the budget's end is what ends the walk then. A process owes no  *)
(* call, and a stranger no resume.                                         *)
Fairness ==
    /\ WF_vars(Walk)
    /\ \A p \in Procs :
         /\ WF_vars(run[p] = "spawning" /\ (Spawned(p) \/ Return(p)))
         /\ WF_vars(TakeStop(p))

Spec == Init /\ [][Next]_vars /\ Fairness

(* ---- Properties                                                         *)

CannotSpawn(p) == run[p] = "stopped" \/ (run[p] = "asleep" /\ pend[p])

Whole ==
    (phase = "frozen" /\ ~resumed) =>
        Born = members /\ \A p \in members : CannotSpawn(p)

Ends == <>(phase \in {"frozen", "overrun"})

===============================================================================
