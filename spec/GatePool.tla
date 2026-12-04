------------------------------ MODULE GatePool ------------------------------
\* The gate pool (test/gate-pool.f): rows its caller starts with no limit on
\* how many run, each a process with its scratch directory, its output pipes
\* and its exit watch, and GT-POOL-DRAIN waiting for every one.
\*
\* A row moves STARTING (GT-POOL-START: scratch made, then the spawn and the
\* reaper) -> LIVE -> EXITED (a step sees the exit watch) -> DRAINING
\* (GT-POOL-FINISH reads the output) -> RETIRED (GT-POOL-REAP: scratch
\* removed, red recorded). A start the host rejects retires the row red at
\* once, its tree killed first when the process already runs, with no wait and
\* no retry. Output still open after the exit is held by something the row
\* left behind: DRAINING -> KILLING, whose tree kill ends it, then DRAINING
\* reads to EOF.
\* When the run ends early (GT-POOL-THROW) or a step answers a caught signal
\* (GT-POOL-SIGNAL-DIE), every row not retired -> KILLING, and GT-POOL-KILL-ALL
\* kills each tree and removes its scratch; such a row is never reaped.
\*
\* The pool moves RUNNING -> DRAINING (the caller's GT-POOL-DRAIN) -> DONE0
\* or DONE1 (red rows: exit 1), or through ENDING, the kill of every row, to
\* SIGNALLED or THROWN. The caller starts every row before it drains, one
\* START at a time. Row steps other than a START's run inside GT-POOL-STEP,
\* which answers a pending signal first; the model lets them run while the
\* pool is RUNNING too, which covers GT-POOL-DRAIN-SOFT between groups and a
\* caller's own GT-POOL-STEP. A signal arrives at any time and a step may
\* throw at any time; a SIGKILL of the pool is left out, as the code leaves
\* its rows to their reapers.
EXTENDS Naturals

\* N rows: three let one row retire red, one be held open after its exit and
\* one still run when a signal or a throw ends the run.
CONSTANT N
Rows == 1..N

RowStates == {"unstarted", "starting", "live", "exited", "draining",
              "killing", "killed", "retired"}
PoolStates == {"running", "draining", "ending", "done0", "done1",
               "signalled", "thrown"}
Final == {"done0", "done1", "signalled", "thrown"}

\* row: each row's state. proc: its process, "none" before the spawn,
\* "ended" once it exited or was killed. left: something the process left
\* behind holds its output open. scratch: its scratch directory. retires: how
\* often it was retired. red: retired red. pool: the pool's state; cause:
\* what ends an ENDING pool. sig: a caught signal no step has answered.
VARIABLES row, proc, left, scratch, retires, red, pool, cause, sig
vars == <<row, proc, left, scratch, retires, red, pool, cause, sig>>

Init ==
    /\ row = [r \in Rows |-> "unstarted"]
    /\ proc = [r \in Rows |-> "none"]
    /\ left = [r \in Rows |-> FALSE]
    /\ scratch = [r \in Rows |-> "none"]
    /\ retires = [r \in Rows |-> 0]
    /\ red = [r \in Rows |-> FALSE]
    /\ pool = "running"
    /\ cause = "none"
    /\ sig = FALSE

\* The row's tree has ended: its process and whatever it left behind.
TreeEnded(r) == proc[r] # "running" /\ ~left[r]

Live == pool \in {"running", "draining"}

\* The row steps of a STEP, which a pending signal stops; a START's steps run
\* with one pending, and the next STEP answers it.
Stepping == Live /\ ~sig

Move(r, from, to) ==
    /\ row[r] = from
    /\ row' = [row EXCEPT ![r] = to]

Retire(r) ==
    /\ scratch' = [scratch EXCEPT ![r] = "removed"]
    /\ retires' = [retires EXCEPT ![r] = @ + 1]

\* ---- The caller

Start(r) ==
    /\ pool = "running"
    /\ \A s \in Rows : row[s] # "starting"
    /\ Move(r, "unstarted", "starting")
    /\ scratch' = [scratch EXCEPT ![r] = "made"]
    /\ UNCHANGED <<proc, left, retires, red, pool, cause, sig>>

CallDrain ==
    /\ pool = "running"
    /\ \A r \in Rows : row[r] \notin {"unstarted", "starting"}
    /\ pool' = "draining"
    /\ UNCHANGED <<row, proc, left, scratch, retires, red, cause, sig>>

\* GT-POOL-DRAIN returns once every row has retired, exit 1 for a red one.
Return ==
    /\ pool = "draining"
    /\ \A r \in Rows : row[r] = "retired"
    /\ pool' = IF \E r \in Rows : red[r] THEN "done1" ELSE "done0"
    /\ UNCHANGED <<row, proc, left, scratch, retires, red, cause, sig>>

\* ---- A row's process

Exit(r) ==
    /\ proc[r] = "running"
    /\ proc' = [proc EXCEPT ![r] = "ended"]
    /\ \E l \in BOOLEAN : left' = [left EXCEPT ![r] = l]
    /\ UNCHANGED <<row, scratch, retires, red, pool, cause, sig>>

\* What the process left behind ends on its own, or never does.
LeftEnds(r) ==
    /\ proc[r] = "ended"
    /\ left[r]
    /\ left' = [left EXCEPT ![r] = FALSE]
    /\ UNCHANGED <<row, proc, scratch, retires, red, pool, cause, sig>>

\* ---- The pool's row steps

Spawn(r) ==
    /\ Live
    /\ row[r] = "starting"
    /\ proc[r] = "none"
    /\ proc' = [proc EXCEPT ![r] = "running"]
    /\ UNCHANGED <<row, left, scratch, retires, red, pool, cause, sig>>

StartFail(r) ==
    /\ Live
    /\ proc[r] = "none"
    /\ Move(r, "starting", "retired")
    /\ Retire(r)
    /\ red' = [red EXCEPT ![r] = TRUE]
    /\ UNCHANGED <<proc, left, pool, cause, sig>>

\* GT-POOL-START-RED: a start rejected once the process runs (its watch,
\* its reaper's fork) kills the tree, then retires the row red.
StartKill(r) ==
    /\ Live
    /\ proc[r] # "none"
    /\ Move(r, "starting", "retired")
    /\ Retire(r)
    /\ proc' = [proc EXCEPT ![r] = "ended"]
    /\ left' = [left EXCEPT ![r] = FALSE]
    /\ red' = [red EXCEPT ![r] = TRUE]
    /\ UNCHANGED <<pool, cause, sig>>

Armed(r) ==
    /\ Live
    /\ proc[r] # "none"
    /\ Move(r, "starting", "live")
    /\ UNCHANGED <<proc, left, scratch, retires, red, pool, cause, sig>>

Seen(r) ==
    /\ Stepping
    /\ proc[r] = "ended"
    /\ Move(r, "live", "exited")
    /\ UNCHANGED <<proc, left, scratch, retires, red, pool, cause, sig>>

Finish(r) ==
    /\ Stepping
    /\ Move(r, "exited", "draining")
    /\ UNCHANGED <<proc, left, scratch, retires, red, pool, cause, sig>>

Held(r) ==
    /\ Stepping
    /\ left[r]
    /\ Move(r, "draining", "killing")
    /\ UNCHANGED <<proc, left, scratch, retires, red, pool, cause, sig>>

\* Output at EOF: GT-POOL-REAP retires the row, red or not.
Reap(r) ==
    /\ Stepping
    /\ ~left[r]
    /\ Move(r, "draining", "retired")
    /\ Retire(r)
    /\ \E b \in BOOLEAN : red' = [red EXCEPT ![r] = b]
    /\ UNCHANGED <<proc, left, pool, cause, sig>>

\* GT-POOL-KILL-TREE: a held row goes back to draining; in an ending pool
\* GT-POOL-KILL-ALL also removes its scratch, and the row is never reaped.
Kill(r) ==
    /\ row[r] = "killing"
    /\ \/ Stepping
       \/ pool = "ending"
    /\ proc' = [proc EXCEPT ![r] = IF @ = "running" THEN "ended" ELSE @]
    /\ left' = [left EXCEPT ![r] = FALSE]
    /\ IF pool = "ending"
       THEN /\ row' = [row EXCEPT ![r] = "killed"]
            /\ scratch' = [scratch EXCEPT ![r] = "removed"]
       ELSE /\ row' = [row EXCEPT ![r] = "draining"]
            /\ UNCHANGED scratch
    /\ UNCHANGED <<retires, red, pool, cause, sig>>

\* ---- Ending the run

Signal ==
    /\ Live
    /\ ~sig
    /\ sig' = TRUE
    /\ UNCHANGED <<row, proc, left, scratch, retires, red, pool, cause>>

Stop(why) ==
    /\ pool' = "ending"
    /\ cause' = why
    /\ row' = [r \in Rows |->
                 IF row[r] \in {"starting", "live", "exited", "draining"}
                 THEN "killing" ELSE row[r]]
    /\ UNCHANGED <<proc, left, scratch, retires, red>>

\* GT-POOL-STEP answers the signal before any row step.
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
    /\ \A r \in Rows : row[r] # "killing"
    /\ pool' = IF cause = "signal" THEN "signalled" ELSE "thrown"
    /\ UNCHANGED <<row, proc, left, scratch, retires, red, cause, sig>>

\* The run is over; this step keeps TLC from calling it a deadlock.
Done ==
    /\ pool \in Final
    /\ UNCHANGED vars

RowStep(r) ==
    \/ Spawn(r) \/ StartFail(r) \/ StartKill(r) \/ Armed(r) \/ Seen(r)
    \/ Finish(r) \/ Held(r) \/ Reap(r) \/ Kill(r)

Next ==
    \/ \E r \in Rows : Start(r) \/ Exit(r) \/ LeftEnds(r) \/ RowStep(r)
    \/ CallDrain \/ Return \/ Signal \/ Answer \/ Throw \/ Die \/ Done

\* The pool's own steps are fair, and so is each row's process ending, the
\* hypothesis of DrainEnds; what a row left behind may never end, and the
\* caller, a signal and a throw need not come.
Spec ==
    /\ Init
    /\ [][Next]_vars
    /\ \A r \in Rows : WF_vars(RowStep(r)) /\ WF_vars(Exit(r))
    /\ WF_vars(Return) /\ WF_vars(Answer) /\ WF_vars(Die)

\* ---- Properties

TypeOK ==
    /\ row \in [Rows -> RowStates]
    /\ proc \in [Rows -> {"none", "running", "ended"}]
    /\ left \in [Rows -> BOOLEAN]
    /\ scratch \in [Rows -> {"none", "made", "removed"}]
    /\ retires \in [Rows -> Nat]
    /\ red \in [Rows -> BOOLEAN]
    /\ pool \in PoolStates
    /\ cause \in {"none", "signal", "throw"}
    /\ sig \in BOOLEAN

RetiredOnce == \A r \in Rows : retires[r] <= 1

ScratchAfterTree ==
    \A r \in Rows : scratch[r] = "removed" => TreeEnded(r)

DrainReturns ==
    /\ pool \in {"done0", "done1"} => \A r \in Rows : row[r] = "retired"
    /\ pool = "done1" <=> (pool \in {"done0", "done1"} /\ \E r \in Rows : red[r])

SignalEndsTrees ==
    pool = "signalled" => \A r \in Rows : TreeEnded(r)

DrainEnds == pool = "draining" ~> pool \in Final

=============================================================================
