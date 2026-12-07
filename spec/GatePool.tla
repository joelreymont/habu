------------------------------ MODULE GatePool ------------------------------
\* The gate pool (test/gate-pool.f): children its caller starts with no limit on
\* how many run, each a process with its scratch directory, its output pipes
\* and its exit watch, and a drain (GT-POOL-DRAIN) waiting for every one.
\*
\* A child moves STARTING (GT-POOL-START: scratch made, then the spawn and the
\* reaper) -> LIVE -> EXITED (a step sees the exit watch) -> DRAINING
\* (GT-POOL-FINISH reads the output) -> RETIRED (GT-POOL-REAP: scratch
\* removed, red recorded). A start the host rejects retires the child red at
\* once, its tree killed first when the process already runs, with no wait and
\* no retry. Output still open after the exit is held by something the child
\* left behind: DRAINING -> KILLING, whose tree kill ends it, then DRAINING
\* reads to EOF.
\* When the run ends early (GT-POOL-THROW) or a step answers a caught signal
\* (GT-POOL-SIGNAL-DIE), every child not retired -> KILLING, and
\* GT-POOL-KILL-ALL kills each tree and removes its scratch; such a child is never reaped.
\*
\* The pool moves RUNNING -> DRAINING (the caller's last drain) -> DONE0 or
\* DONE1 (red children: the caller exits 1), or through ENDING, the kill of
\* every child, to SIGNALLED or THROWN. The caller starts every child before
\* its last drain, one START at a time. Child steps other than a START's run
\* inside GT-POOL-STEP, which answers a pending signal first; the model lets
\* them run while the pool is RUNNING too, which covers a drain between groups
\* and a caller's own GT-POOL-STEP. A signal arrives at any time and a step may
\* throw at any time; a SIGKILL of the pool is left out, as the code leaves its
\* children to their reapers.
EXTENDS Naturals

\* N children: three let one child retire red, one be held open after its exit
\* and one still run when a signal or a throw ends the run.
CONSTANT N
Children == 1..N

ChildStates == {"unstarted", "starting", "live", "exited", "draining",
              "killing", "killed", "retired"}
PoolStates == {"running", "draining", "ending", "done0", "done1",
               "signalled", "thrown"}
Final == {"done0", "done1", "signalled", "thrown"}

\* child: each child's state. proc: its process, "none" before the spawn,
\* "ended" once it exited or was killed. left: something the process left
\* behind holds its output open. scratch: its scratch directory. retires: how
\* often it was retired. red: retired red. pool: the pool's state; cause:
\* what ends an ENDING pool. sig: a caught signal no step has answered.
VARIABLES child, proc, left, scratch, retires, red, pool, cause, sig
vars == <<child, proc, left, scratch, retires, red, pool, cause, sig>>

Init ==
    /\ child = [c \in Children |-> "unstarted"]
    /\ proc = [c \in Children |-> "none"]
    /\ left = [c \in Children |-> FALSE]
    /\ scratch = [c \in Children |-> "none"]
    /\ retires = [c \in Children |-> 0]
    /\ red = [c \in Children |-> FALSE]
    /\ pool = "running"
    /\ cause = "none"
    /\ sig = FALSE

\* The child's tree has ended: its process and whatever it left behind.
TreeEnded(c) == proc[c] # "running" /\ ~left[c]

Live == pool \in {"running", "draining"}

\* The child steps of a STEP, which a pending signal stops; a START's steps run
\* with one pending, and the next STEP answers it.
Stepping == Live /\ ~sig

Move(c, from, to) ==
    /\ child[c] = from
    /\ child' = [child EXCEPT ![c] = to]

Retire(c) ==
    /\ scratch' = [scratch EXCEPT ![c] = "removed"]
    /\ retires' = [retires EXCEPT ![c] = @ + 1]

\* ---- The caller

Start(c) ==
    /\ pool = "running"
    /\ \A s \in Children : child[s] # "starting"
    /\ Move(c, "unstarted", "starting")
    /\ scratch' = [scratch EXCEPT ![c] = "made"]
    /\ UNCHANGED <<proc, left, retires, red, pool, cause, sig>>

CallDrain ==
    /\ pool = "running"
    /\ \A c \in Children : child[c] \notin {"unstarted", "starting"}
    /\ pool' = "draining"
    /\ UNCHANGED <<child, proc, left, scratch, retires, red, cause, sig>>

\* The last drain returns once every child has retired; the caller then exits 1
\* for a red one.
Return ==
    /\ pool = "draining"
    /\ \A c \in Children : child[c] = "retired"
    /\ pool' = IF \E c \in Children : red[c] THEN "done1" ELSE "done0"
    /\ UNCHANGED <<child, proc, left, scratch, retires, red, cause, sig>>

\* ---- A child's process

Exit(c) ==
    /\ proc[c] = "running"
    /\ proc' = [proc EXCEPT ![c] = "ended"]
    /\ \E l \in BOOLEAN : left' = [left EXCEPT ![c] = l]
    /\ UNCHANGED <<child, scratch, retires, red, pool, cause, sig>>

\* What the process left behind ends on its own, or never does.
LeftEnds(c) ==
    /\ proc[c] = "ended"
    /\ left[c]
    /\ left' = [left EXCEPT ![c] = FALSE]
    /\ UNCHANGED <<child, proc, scratch, retires, red, pool, cause, sig>>

\* ---- The pool's child steps

Spawn(c) ==
    /\ Live
    /\ child[c] = "starting"
    /\ proc[c] = "none"
    /\ proc' = [proc EXCEPT ![c] = "running"]
    /\ UNCHANGED <<child, left, scratch, retires, red, pool, cause, sig>>

StartFail(c) ==
    /\ Live
    /\ proc[c] = "none"
    /\ Move(c, "starting", "retired")
    /\ Retire(c)
    /\ red' = [red EXCEPT ![c] = TRUE]
    /\ UNCHANGED <<proc, left, pool, cause, sig>>

\* GT-POOL-START-RED: a start rejected once the process runs (its watch,
\* its reaper's fork) kills the tree, then retires the child red.
StartKill(c) ==
    /\ Live
    /\ proc[c] # "none"
    /\ Move(c, "starting", "retired")
    /\ Retire(c)
    /\ proc' = [proc EXCEPT ![c] = "ended"]
    /\ left' = [left EXCEPT ![c] = FALSE]
    /\ red' = [red EXCEPT ![c] = TRUE]
    /\ UNCHANGED <<pool, cause, sig>>

Armed(c) ==
    /\ Live
    /\ proc[c] # "none"
    /\ Move(c, "starting", "live")
    /\ UNCHANGED <<proc, left, scratch, retires, red, pool, cause, sig>>

Seen(c) ==
    /\ Stepping
    /\ proc[c] = "ended"
    /\ Move(c, "live", "exited")
    /\ UNCHANGED <<proc, left, scratch, retires, red, pool, cause, sig>>

Finish(c) ==
    /\ Stepping
    /\ Move(c, "exited", "draining")
    /\ UNCHANGED <<proc, left, scratch, retires, red, pool, cause, sig>>

Held(c) ==
    /\ Stepping
    /\ left[c]
    /\ Move(c, "draining", "killing")
    /\ UNCHANGED <<proc, left, scratch, retires, red, pool, cause, sig>>

\* Output at EOF: GT-POOL-REAP retires the child, red or not.
Reap(c) ==
    /\ Stepping
    /\ ~left[c]
    /\ Move(c, "draining", "retired")
    /\ Retire(c)
    /\ \E b \in BOOLEAN : red' = [red EXCEPT ![c] = b]
    /\ UNCHANGED <<proc, left, pool, cause, sig>>

\* GT-POOL-KILL-TREE: a held child goes back to draining; in an ending pool
\* GT-POOL-KILL-ALL also removes its scratch, and the child is never reaped.
Kill(c) ==
    /\ child[c] = "killing"
    /\ \/ Stepping
       \/ pool = "ending"
    /\ proc' = [proc EXCEPT ![c] = IF @ = "running" THEN "ended" ELSE @]
    /\ left' = [left EXCEPT ![c] = FALSE]
    /\ IF pool = "ending"
       THEN /\ child' = [child EXCEPT ![c] = "killed"]
            /\ scratch' = [scratch EXCEPT ![c] = "removed"]
       ELSE /\ child' = [child EXCEPT ![c] = "draining"]
            /\ UNCHANGED scratch
    /\ UNCHANGED <<retires, red, pool, cause, sig>>

\* ---- Ending the run

Signal ==
    /\ Live
    /\ ~sig
    /\ sig' = TRUE
    /\ UNCHANGED <<child, proc, left, scratch, retires, red, pool, cause>>

Stop(why) ==
    /\ pool' = "ending"
    /\ cause' = why
    /\ child' = [c \in Children |->
                 IF child[c] \in {"starting", "live", "exited", "draining"}
                 THEN "killing" ELSE child[c]]
    /\ UNCHANGED <<proc, left, scratch, retires, red>>

\* GT-POOL-STEP answers the signal before any child step.
Answer ==
    /\ Live
    /\ sig
    /\ Stop("signal")
    /\ sig' = FALSE

\* Any step, or a START, throws: GT-POOL-THROW.
Throw ==
    /\ Live
    /\ Stop("throw")
    /\ UNCHANGED sig

Die ==
    /\ pool = "ending"
    /\ \A c \in Children : child[c] # "killing"
    /\ pool' = IF cause = "signal" THEN "signalled" ELSE "thrown"
    /\ UNCHANGED <<child, proc, left, scratch, retires, red, cause, sig>>

\* The run is over; this step keeps TLC from calling it a deadlock.
Done ==
    /\ pool \in Final
    /\ UNCHANGED vars

ChildStep(c) ==
    \/ Spawn(c) \/ StartFail(c) \/ StartKill(c) \/ Armed(c) \/ Seen(c)
    \/ Finish(c) \/ Held(c) \/ Reap(c) \/ Kill(c)

Next ==
    \/ \E c \in Children : Start(c) \/ Exit(c) \/ LeftEnds(c) \/ ChildStep(c)
    \/ CallDrain \/ Return \/ Signal \/ Answer \/ Throw \/ Die \/ Done

\* The pool's own steps are fair, and so is each child's process ending, the
\* hypothesis of DrainEnds; what a child left behind may never end, and the
\* caller, a signal and a throw need not come.
Spec ==
    /\ Init
    /\ [][Next]_vars
    /\ \A c \in Children : WF_vars(ChildStep(c)) /\ WF_vars(Exit(c))
    /\ WF_vars(Return) /\ WF_vars(Answer) /\ WF_vars(Die)

\* ---- Properties

TypeOK ==
    /\ child \in [Children -> ChildStates]
    /\ proc \in [Children -> {"none", "running", "ended"}]
    /\ left \in [Children -> BOOLEAN]
    /\ scratch \in [Children -> {"none", "made", "removed"}]
    /\ retires \in [Children -> Nat]
    /\ red \in [Children -> BOOLEAN]
    /\ pool \in PoolStates
    /\ cause \in {"none", "signal", "throw"}
    /\ sig \in BOOLEAN

RetiredOnce == \A c \in Children : retires[c] <= 1

ScratchAfterTree ==
    \A c \in Children : scratch[c] = "removed" => TreeEnded(c)

DrainReturns ==
    /\ pool \in {"done0", "done1"} => \A c \in Children : child[c] = "retired"
    /\ pool = "done1" <=> (pool \in {"done0", "done1"} /\ \E c \in Children : red[c])

SignalEndsTrees ==
    pool = "signalled" => \A c \in Children : TreeEnded(c)

DrainEnds == pool = "draining" ~> pool \in Final

=============================================================================
