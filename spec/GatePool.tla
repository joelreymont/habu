------------------------------ MODULE GatePool ------------------------------
\* The gate pool (test/gate-pool.f): children its caller starts with no limit on
\* how many run, each a test's process with a task of its own (GT-POOL-RUN), and
\* a drain (GT-POOL-DRAIN) waiting for every one. A child's task makes its
\* scratch, starts its reaper and its process, waits for the exit, ends what the
\* process left behind, reaps it and removes the scratch. Main starts tasks,
\* joins the done ones, prints every line and ends the run.
\*
\* A child moves STARTING (GT-POOL-START gave it a task) -> LIVE (its exit watch
\* is open) -> EXITED (the task saw the exit and stamped end-at) -> STOPPED
\* (PROCESS:REAPER-STOP ended the rest of its group, then PROCESS:WAIT reaped
\* it) -> RETIRED (scratch removed, red recorded). A start the host rejects
\* retires the child red, its tree ended first when the process already runs,
\* with no wait and no retry. The code's phase `ended` is EXITED, STOPPED and
\* ENDING, and the last part of a start rejected or a task's throw once the
\* reaper runs, which StartFail, StartKill and Fault take whole.
\*
\* When main throws (GT-POOL-THROW), joins a task that faulted or answers a
\* caught signal (GT-POOL-SIGNAL-DIE), GT-POOL-KILL-ALL closes the end pipe and
\* joins every task, printing the phase lines while it waits for one. A LIVE
\* child's task sees the pipe closed: LIVE -> ENDING -> KILLED, its tree ended
\* and its scratch removed. A task's own throw makes its child KILLED too. A
\* KILLED child is never reported.
\*
\* The pool moves RUNNING -> DRAINING (the caller's last drain) -> DONE0 or
\* DONE1 (red children: the caller exits 1), or through ENDING, the join of
\* every task, to SIGNALLED or THROWN. Main's steps other than a START's run
\* inside GT-POOL-STEP; the model lets them run while the pool is RUNNING too,
\* which covers a drain between groups and a caller's own GT-POOL-STEP. Main is
\* one thread: it takes no other step between a beat's Collect and its Print.
\* The end pipe is the one thing of main's that a task's step reads.
\*
\* Left out: a SIGKILL of the pool, as the code leaves its children to their
\* reapers; a reaper that exits non-zero; what a process that left its reaper's
\* group started, as the code kills that process alone; a stalled reader of the
\* pool's output, each line main prints being part of one step; a start after
\* GT-POOL-KILL-ALL and before GT-POOL-RESET, which no caller makes; and a signal
\* answered after the last drain (GT-POOL-SIGNAL-CHECK), when every task is
\* joined.
EXTENDS Naturals

\* N children: two let one exit, retire or fault while the other still runs.
CONSTANT N
Children == 1..N

ChildStates == {"unstarted", "starting", "live", "exited", "stopped",
                "ending", "retired", "killed"}
PoolStates == {"running", "draining", "ending", "done0", "done1",
               "signalled", "thrown"}
Final == {"done0", "done1", "signalled", "thrown"}

\* child: each child's state. task: its task, "done" once GT-POOL-RUN returned,
\* "joined" once main joined and freed it. proc: its process, "ended" an
\* unreaped zombie. left: something the process left behind still runs in its
\* reaper's group. scratch: its scratch and socket directories. gone: end-at is
\* set; it matters only for a child that was live. fault: its task threw. red:
\* retired red. retires: the reports printed for it.
\* end: the end pipe's write end, GT-POOL-END-WR, is closed. beat: where main is
\* in GT-POOL-WAIT-LINES; beatSet: the children the beat collected; readBad:
\* those whose pid was already reaped, so perhaps another process's, when their
\* CPU time was read; lie: a WAIT line gave such a time, or came after its child's
\* report. pool: the pool's state; cause: what ends an ENDING pool.
\* sig: a caught signal no step has answered.
VARIABLES child, task, proc, left, scratch, gone, fault, red, retires,
          end, beat, beatSet, readBad, lie, pool, cause, sig

childVars == <<child, task, proc, left, scratch, gone, fault, red, retires>>
beatVars == <<beat, beatSet, readBad, lie>>
poolVars == <<end, pool, cause, sig>>
vars == <<child, task, proc, left, scratch, gone, fault, red, retires,
          end, beat, beatSet, readBad, lie, pool, cause, sig>>

Init ==
    /\ child = [c \in Children |-> "unstarted"]
    /\ task = [c \in Children |-> "none"]
    /\ proc = [c \in Children |-> "none"]
    /\ left = [c \in Children |-> FALSE]
    /\ scratch = [c \in Children |-> "none"]
    /\ gone = [c \in Children |-> FALSE]
    /\ fault = [c \in Children |-> FALSE]
    /\ red = [c \in Children |-> FALSE]
    /\ retires = [c \in Children |-> 0]
    /\ end = FALSE
    /\ beat = "idle"
    /\ beatSet = {}
    /\ readBad = {}
    /\ lie = FALSE
    /\ pool = "running"
    /\ cause = "none"
    /\ sig = FALSE

\* The child's tree has ended: its process and whatever it left behind.
TreeEnded(c) == proc[c] # "running" /\ ~left[c]

Live == pool \in {"running", "draining"}

AllJoined == \A c \in Children : task[c] \in {"none", "joined"}

Move(c, from, to) ==
    /\ child[c] = from
    /\ child' = [child EXCEPT ![c] = to]

\* ---- The environment

Exit(c) ==
    /\ proc[c] = "running"
    /\ proc' = [proc EXCEPT ![c] = "ended"]
    /\ \E l \in BOOLEAN : left' = [left EXCEPT ![c] = l]
    /\ UNCHANGED <<child, task, scratch, gone, fault, red, retires>>
    /\ UNCHANGED <<beatVars, poolVars>>

\* What the process left behind ends on its own, or never does.
LeftEnds(c) ==
    /\ proc[c] = "ended"
    /\ left[c]
    /\ left' = [left EXCEPT ![c] = FALSE]
    /\ UNCHANGED <<child, task, proc, scratch, gone, fault, red, retires>>
    /\ UNCHANGED <<beatVars, poolVars>>

\* A signal GT-POOL-CATCH-SIGNALS catches arrives.
Signal ==
    /\ Live
    /\ ~sig
    /\ sig' = TRUE
    /\ UNCHANGED <<childVars, beatVars, end, pool, cause>>

\* ---- A child's task: GT-POOL-RUN

\* What every end of a tree does: the stamp of end-at, PROCESS:REAPER-STOP and a
\* SIGKILL of the process, all before PROCESS:WAIT reaps one that was spawned.
EndTree(c) ==
    /\ gone' = [gone EXCEPT ![c] = TRUE]
    /\ left' = [left EXCEPT ![c] = FALSE]
    /\ proc' = [proc EXCEPT ![c] = IF @ = "none" THEN @ ELSE "reaped"]

\* The task removes the directories it made and returns.
Finish(c) ==
    /\ scratch' = [scratch EXCEPT ![c] = IF @ = "made" THEN "removed" ELSE @]
    /\ task' = [task EXCEPT ![c] = "done"]

\* GT-POOL-CHILD-SOCK! and GT-POOL-CHILD-TMP!.
Make(c) ==
    /\ child[c] = "starting"
    /\ scratch[c] = "none"
    /\ scratch' = [scratch EXCEPT ![c] = "made"]
    /\ UNCHANGED <<child, task, proc, left, gone, fault, red, retires>>
    /\ UNCHANGED <<beatVars, poolVars>>

\* FS:CREATE-NEW of a capture, PROCESS:REAPER-START or PROCESS:SPAWN rejected.
StartFail(c) ==
    /\ proc[c] = "none"
    /\ Move(c, "starting", "retired")
    /\ Finish(c)
    /\ red' = [red EXCEPT ![c] = TRUE]
    /\ UNCHANGED <<proc, left, gone, fault, retires>>
    /\ UNCHANGED <<beatVars, poolVars>>

\* PROCESS:SPAWN, the captures and the reaper made.
Spawn(c) ==
    /\ child[c] = "starting"
    /\ scratch[c] = "made"
    /\ proc[c] = "none"
    /\ proc' = [proc EXCEPT ![c] = "running"]
    /\ UNCHANGED <<child, task, left, scratch, gone, fault, red, retires>>
    /\ UNCHANGED <<beatVars, poolVars>>

\* proc-watch-open answers a watch, and the task stores the phase live. macOS's
\* ESRCH, a process already gone, is Armed then Seen with no step between.
Armed(c) ==
    /\ proc[c] # "none"
    /\ Move(c, "starting", "live")
    /\ UNCHANGED <<task, proc, left, scratch, gone, fault, red, retires>>
    /\ UNCHANGED <<beatVars, poolVars>>

\* proc-watch-open rejected once the process runs: PROCESS:REAPER-STOP ends the
\* tree, and the child retires red.
StartKill(c) ==
    /\ proc[c] # "none"
    /\ Move(c, "starting", "retired")
    /\ EndTree(c)
    /\ Finish(c)
    /\ red' = [red EXCEPT ![c] = TRUE]
    /\ UNCHANGED <<fault, retires>>
    /\ UNCHANGED <<beatVars, poolVars>>

\* PROCESS:POLL-RESTART answers the watch ready: the task stamps end-at.
Seen(c) ==
    /\ proc[c] = "ended"
    /\ Move(c, "live", "exited")
    /\ gone' = [gone EXCEPT ![c] = TRUE]
    /\ UNCHANGED <<task, proc, left, scratch, fault, red, retires>>
    /\ UNCHANGED <<beatVars, poolVars>>

\* PROCESS:REAPER-STOP ends what is left in the group, then PROCESS:WAIT.
Reaped(c) ==
    /\ Move(c, "exited", "stopped")
    /\ left' = [left EXCEPT ![c] = FALSE]
    /\ proc' = [proc EXCEPT ![c] = "reaped"]
    /\ UNCHANGED <<task, scratch, gone, fault, red, retires>>
    /\ UNCHANGED <<beatVars, poolVars>>

\* GT-POOL-RECORD?, then GT-POOL-DIRS-REMOVE: the child is red or not.
Retire(c) ==
    /\ Move(c, "stopped", "retired")
    /\ Finish(c)
    /\ \E b \in BOOLEAN : red' = [red EXCEPT ![c] = b]
    /\ UNCHANGED <<proc, left, gone, fault, retires>>
    /\ UNCHANGED <<beatVars, poolVars>>

\* PROCESS:POLL-RESTART answers GT-POOL-END-RD ready: the task stamps end-at.
EndSeen(c) ==
    /\ end
    /\ Move(c, "live", "ending")
    /\ gone' = [gone EXCEPT ![c] = TRUE]
    /\ UNCHANGED <<task, proc, left, scratch, fault, red, retires>>
    /\ UNCHANGED <<beatVars, poolVars>>

\* GT-POOL-ASK-END, its grace over, then PROCESS:REAPER-STOP, which ends the
\* tree, PROCESS:WAIT and the directories' removal.
EndKill(c) ==
    /\ Move(c, "ending", "killed")
    /\ EndTree(c)
    /\ Finish(c)
    /\ UNCHANGED <<fault, red, retires>>
    /\ UNCHANGED <<beatVars, poolVars>>

\* The catch in GT-POOL-RUN: any step's throw that is not a host rejection.
Fault(c) ==
    /\ child[c] \in {"starting", "live", "exited", "stopped", "ending"}
    /\ child' = [child EXCEPT ![c] = "killed"]
    /\ EndTree(c)
    /\ Finish(c)
    /\ fault' = [fault EXCEPT ![c] = TRUE]
    /\ UNCHANGED <<red, retires>>
    /\ UNCHANGED <<beatVars, poolVars>>

\* ---- Main: starting and joining

\* GT-POOL-START: TASK:NEW and TASK:ACTIVATE-WITH.
Start(c) ==
    /\ pool = "running"
    /\ beat = "idle"
    /\ Move(c, "unstarted", "starting")
    /\ task' = [task EXCEPT ![c] = "running"]
    /\ UNCHANGED <<proc, left, scratch, gone, fault, red, retires>>
    /\ UNCHANGED <<beatVars, poolVars>>

\* GT-POOL-START when the host rejects the task, E-TASK-THREAD: main reports the
\* child red at once.
TaskReject(c) ==
    /\ pool = "running"
    /\ beat = "idle"
    /\ Move(c, "unstarted", "retired")
    /\ red' = [red EXCEPT ![c] = TRUE]
    /\ retires' = [retires EXCEPT ![c] = @ + 1]
    /\ UNCHANGED <<task, proc, left, scratch, gone, fault>>
    /\ UNCHANGED <<beatVars, poolVars>>

\* GT-POOL-KILL-ALL's first step, closing GT-POOL-END-WR; its joins are Join.
Stop(why) ==
    /\ pool' = "ending"
    /\ cause' = why
    /\ end' = TRUE

\* GT-POOL-JOIN, from GT-POOL-JOIN-DONE or GT-POOL-KILL-ALL: TASK:JOIN and
\* TASK:FREE, then a retired child's report. A fault goes to GT-POOL-THROW,
\* unless the pool is already ending, which only prints it.
Join(c) ==
    /\ pool \in {"running", "draining", "ending"}
    /\ beat = "idle"
    /\ task[c] = "done"
    /\ task' = [task EXCEPT ![c] = "joined"]
    /\ retires' = [retires EXCEPT ![c] =
                   IF child[c] = "retired" THEN @ + 1 ELSE @]
    /\ IF fault[c] /\ Live
       THEN Stop("throw")
       ELSE UNCHANGED <<end, pool, cause>>
    /\ UNCHANGED <<child, proc, left, scratch, gone, fault, red>>
    /\ UNCHANGED <<beatVars, sig>>

\* The caller's last GT-POOL-DRAIN.
CallDrain ==
    /\ pool = "running"
    /\ beat = "idle"
    /\ \A c \in Children : child[c] # "unstarted"
    /\ pool' = "draining"
    /\ UNCHANGED <<childVars, beatVars, end, cause, sig>>

\* GT-POOL-DRAIN returns once no child is live; the caller then exits 1 for a
\* red one, GT-POOL-RED#.
Return ==
    /\ pool = "draining"
    /\ beat = "idle"
    /\ \A c \in Children : child[c] = "retired"
    /\ AllJoined
    /\ pool' = IF \E c \in Children : red[c] THEN "done1" ELSE "done0"
    /\ UNCHANGED <<childVars, beatVars, end, cause, sig>>

\* ---- Main: the beat, GT-POOL-WAIT-LINES or GT-POOL-LIVE-REPORT

\* The children whose phase is live, with their pids.
Collect ==
    /\ Live
    /\ beat = "idle"
    /\ beat' = "collected"
    /\ beatSet' = {c \in Children : child[c] = "live"}
    /\ UNCHANGED <<childVars, readBad, lie, poolVars>>

\* PROC-TREE:CPU-NS-EACH, one reading for them all.
Read ==
    /\ beat = "collected"
    /\ beat' = "read"
    /\ readBad' = {c \in beatSet : proc[c] = "reaped"}
    /\ UNCHANGED <<childVars, beatSet, lie, poolVars>>

\* The children GT-POOL-PHASE-WAITS names, by their phase as it prints: those
\* starting and those ended. GT-POOL-LIVE-REPORT calls it before its Collect and
\* GT-POOL-END-WAIT while the pool is ending. It changes nothing modelled, so it
\* is no step: NoLie judges it in every state.
PhaseLines == {c \in Children :
                  child[c] \in {"starting", "exited", "stopped", "ending"}}

\* A WAIT line for each collected child whose end-at is still 0.
Print ==
    /\ beat = "read"
    /\ beat' = "idle"
    /\ lie' = (\/ lie
               \/ \E c \in beatSet :
                      ~gone[c] /\ (c \in readBad \/ retires[c] > 0))
    /\ beatSet' = {}
    /\ readBad' = {}
    /\ UNCHANGED <<childVars, poolVars>>

\* ---- Main: ending the run

\* SIGNAL:WAIT in GT-POOL-STEP answers a signal: GT-POOL-SIGNAL-DIE.
Answer ==
    /\ Live
    /\ beat = "idle"
    /\ sig
    /\ Stop("signal")
    /\ sig' = FALSE
    /\ UNCHANGED <<childVars, beatVars>>

\* Main's own throw, in a GT-POOL-STEP or a GT-POOL-START: GT-POOL-THROW.
Throw ==
    /\ Live
    /\ beat = "idle"
    /\ Stop("throw")
    /\ UNCHANGED <<childVars, beatVars, sig>>

\* GT-POOL-KILL-ALL has joined every task: SIGNAL:DIE-OF or the rethrow.
Die ==
    /\ pool = "ending"
    /\ AllJoined
    /\ pool' = IF cause = "signal" THEN "signalled" ELSE "thrown"
    /\ UNCHANGED <<childVars, beatVars, end, cause, sig>>

\* The run is over; this step keeps TLC from calling it a deadlock.
Done ==
    /\ pool \in Final
    /\ UNCHANGED vars

\* ---- The machine

\* A task's steps but Fault, which need not come: were it among these, whose
\* fairness the specs assume, a fault could stand for the step that is due.
TaskStep(c) ==
    \/ Make(c) \/ StartFail(c) \/ Spawn(c) \/ Armed(c) \/ StartKill(c)
    \/ Seen(c) \/ Reaped(c) \/ Retire(c) \/ EndSeen(c) \/ EndKill(c)

MainStep ==
    \/ \E c \in Children : Start(c) \/ TaskReject(c) \/ Join(c)
    \/ CallDrain \/ Return \/ Collect \/ Read \/ Print
    \/ Answer \/ Throw \/ Die

Next ==
    \/ \E c \in Children : Exit(c) \/ LeftEnds(c) \/ TaskStep(c) \/ Fault(c)
    \/ MainStep \/ Signal \/ Done

\* Each task's steps are fair, and so is each child's process ending, the
\* hypothesis of both liveness properties; what a child left behind may never
\* end.
TaskFair == \A c \in Children : WF_vars(TaskStep(c)) /\ WF_vars(Exit(c))

\* Main's steps are fair; the caller, a signal and a throw need not come. Join,
\* Return and Answer are strongly fair because a beat disables them while it
\* runs: every GT-POOL-STEP answers a signal and joins the done tasks before its
\* one beat, and GT-POOL-DRAIN looks for a live child before every step, so
\* beats cannot hold them off for ever.
MainFair ==
    /\ \A c \in Children : SF_vars(Join(c))
    /\ SF_vars(Return) /\ SF_vars(Answer)
    /\ WF_vars(Read) /\ WF_vars(Print) /\ WF_vars(Die)

Spec == Init /\ [][Next]_vars /\ TaskFair /\ MainFair

\* Main may stop for good.
AloneSpec == Init /\ [][Next]_vars /\ TaskFair

\* ---- Properties

TypeOK ==
    /\ child \in [Children -> ChildStates]
    /\ task \in [Children -> {"none", "running", "done", "joined"}]
    /\ proc \in [Children -> {"none", "running", "ended", "reaped"}]
    /\ left \in [Children -> BOOLEAN]
    /\ scratch \in [Children -> {"none", "made", "removed"}]
    /\ gone \in [Children -> BOOLEAN]
    /\ fault \in [Children -> BOOLEAN]
    /\ red \in [Children -> BOOLEAN]
    /\ retires \in [Children -> Nat]
    /\ end \in BOOLEAN
    /\ beat \in {"idle", "collected", "read"}
    /\ beatSet \in SUBSET Children
    /\ readBad \in SUBSET Children
    /\ lie \in BOOLEAN
    /\ pool \in PoolStates
    /\ cause \in {"none", "signal", "throw"}
    /\ sig \in BOOLEAN

RetiredOnce == \A c \in Children : retires[c] <= 1

ScratchAfterTree ==
    \A c \in Children : scratch[c] = "removed" => TreeEnded(c)

NoLie == ~lie /\ \A c \in PhaseLines : retires[c] = 0

DrainReturns ==
    /\ pool \in {"done0", "done1"} =>
           AllJoined /\ \A c \in Children : child[c] = "retired"
    /\ pool = "done1" <=> (pool \in {"done0", "done1"} /\ \E c \in Children : red[c])

EndsTrees ==
    pool \in {"signalled", "thrown"} =>
        \A c \in Children : TreeEnded(c) /\ scratch[c] # "made"

DrainEnds == pool = "draining" ~> pool \in Final

ExitRetires ==
    \A c \in Children :
        (child[c] = "live" /\ proc[c] = "ended")
            ~> child[c] \in {"retired", "killed"}

=============================================================================
