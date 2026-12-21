--------------------------- MODULE DbCommitWake ---------------------------
\* DB's commit wake (src/lib/db.f MARK, COMMIT-WAKE, COMMITTED?,
\* WAKE-ON-COMMIT) and the idle wait of a worker that parks on it, Zen's
\* native worker (Zen's src/jobs/native-reader.f LOOP-MACHINE). Another
\* task's write commits, then its
\* COMMIT-WAKE runs MARK: an atomic-cas sets the waker's mark 0 -> 1 and,
\* on that change only, posts one hint to the worker's park (Habu
\* TASK:WAKE, TASK:WAIT-MS). The worker's other notifiers (chains, turns, a
\* model call's starter, the render pool, curl's transfer loop) post hints
\* too, and a wait inside a turn (a model call's, a chain's, a render's) may
\* take any hint. TASK:HALT posts one. The park holds at most one hint
\* (Habu's spec/TaskPark.tla): a post while it holds one changes nothing,
\* and a wait that takes the hint clears it. TaskPark's take and clear are
\* one step here: a hint that comes between them, which the code drops,
\* is the same hint coming just before the take, since the worker reads
\* the mark and the halt only after the clear. The 250 ms deadline is
\* left out, so a wake lost here is a wait that never ends; UseMark FALSE is
\* the design without the mark, where every write posts a hint and a wake
\* begins a turn.
EXTENDS Naturals

CONSTANTS MaxCommits, MaxForeign, UseMark

VARIABLES
  pc,       \* the worker: turn (TURN-SENSE's start), inturn, check, waiting,
            \* wokecheck (check after a wake), stopped
  mark,     \* the waker's pending cell
  hint,     \* 1 while the worker's park holds a hint
  commits,  \* writes other tasks committed
  marking,  \* committed writes whose MARK has not run
  posting,  \* MARKs that set the mark and have not posted yet
  foreign,  \* hints the worker's other notifiers posted
  unseen,   \* a write committed after the worker's last turn began
  halted,   \* TASK:HALT came
  stale,    \* wakes whose check found no mark
  taken     \* marks an idle check took

vars == <<pc, mark, hint, commits, marking, posting, foreign, unseen, halted,
          stale, taken>>

States == {"turn", "inturn", "check", "waiting", "wokecheck", "stopped"}

TypeOK ==
  /\ pc \in States
  /\ mark \in {0, 1}
  /\ hint \in {0, 1}
  /\ commits \in 0..MaxCommits
  /\ marking \in 0..MaxCommits
  /\ posting \in 0..MaxCommits
  /\ foreign \in 0..MaxForeign
  /\ unseen \in BOOLEAN
  /\ halted \in BOOLEAN
  /\ stale \in 0..(MaxCommits + MaxForeign + 1)
  /\ taken \in 0..MaxCommits

Init ==
  /\ pc = "turn"
  /\ mark = 0
  /\ hint = 0
  /\ commits = 0
  /\ marking = 0
  /\ posting = 0
  /\ foreign = 0
  /\ unseen = FALSE
  /\ halted = FALSE
  /\ stale = 0
  /\ taken = 0

\* Another task's WRITE commits and releases its writer lock.
Commit ==
  /\ commits < MaxCommits
  /\ commits' = commits + 1
  /\ marking' = marking + 1
  /\ unseen' = TRUE
  /\ UNCHANGED <<pc, mark, hint, posting, foreign, halted, stale, taken>>

\* Its COMMIT-WAKE's MARK: the atomic-cas 0 -> 1, whose success alone posts.
Mark ==
  /\ marking > 0
  /\ marking' = marking - 1
  /\ IF ~UseMark THEN posting' = posting + 1 /\ UNCHANGED mark
     ELSE IF mark = 0 THEN mark' = 1 /\ posting' = posting + 1
     ELSE UNCHANGED <<mark, posting>>
  /\ UNCHANGED <<pc, hint, commits, foreign, unseen, halted, stale, taken>>

\* MARK's TASK:WAKE, after its atomic-cas.
Post ==
  /\ posting > 0
  /\ posting' = posting - 1
  /\ hint' = 1
  /\ UNCHANGED <<pc, mark, commits, marking, foreign, unseen, halted, stale,
                 taken>>

\* A chain, a turn, a model call's starter or the render pool posts.
Foreign ==
  /\ foreign < MaxForeign
  /\ foreign' = foreign + 1
  /\ hint' = 1
  /\ UNCHANGED <<pc, mark, commits, marking, posting, unseen, halted, stale,
                 taken>>

\* STOP-NATIVE's TASK:HALT, which wakes its target.
Halt ==
  /\ ~halted
  /\ halted' = TRUE
  /\ hint' = 1
  /\ UNCHANGED <<pc, mark, commits, marking, posting, foreign, unseen, stale,
                 taken>>

\* TURN-SENSE: halted, else the turn reads the store as it stands.
TurnBegin ==
  /\ pc = "turn"
  /\ IF halted THEN pc' = "stopped" /\ UNCHANGED unseen
     ELSE pc' = "inturn" /\ unseen' = FALSE
  /\ UNCHANGED <<mark, hint, commits, marking, posting, foreign, halted, stale,
                 taken>>

\* A wait inside the turn takes a hint.
InnerTake ==
  /\ pc = "inturn"
  /\ hint = 1
  /\ hint' = 0
  /\ UNCHANGED <<pc, mark, commits, marking, posting, foreign, unseen, halted,
                 stale, taken>>

\* TURN-SENSE's answer once the turn ran: halted when a halt came meanwhile,
\* else more goes round and idle checks the mark.
TurnHalt ==
  /\ pc = "inturn"
  /\ halted
  /\ pc' = "stopped"
  /\ UNCHANGED <<mark, hint, commits, marking, posting, foreign, unseen,
                 halted, stale, taken>>

TurnMore ==
  /\ pc = "inturn"
  /\ ~halted
  /\ pc' = "turn"
  /\ UNCHANGED <<mark, hint, commits, marking, posting, foreign, unseen,
                 halted, stale, taken>>

TurnIdle ==
  /\ pc = "inturn"
  /\ ~halted
  /\ pc' = "check"
  /\ UNCHANGED <<mark, hint, commits, marking, posting, foreign, unseen,
                 halted, stale, taken>>

\* CHECK-SENSE: COMMITTED? takes the mark 1 -> 0. Without the mark
\* (UseMark FALSE) a wake goes to a turn.
Check ==
  /\ pc \in {"check", "wokecheck"}
  /\ IF UseMark /\ mark = 1
       THEN /\ mark' = 0 /\ pc' = "turn" /\ taken' = taken + 1
            /\ UNCHANGED stale
     ELSE IF ~UseMark /\ pc = "wokecheck"
       THEN /\ pc' = "turn" /\ UNCHANGED <<mark, taken, stale>>
       ELSE /\ pc' = "waiting" /\ UNCHANGED <<mark, taken>>
            /\ stale' = IF pc = "wokecheck" THEN stale + 1 ELSE stale
  /\ UNCHANGED <<hint, commits, marking, posting, foreign, unseen, halted>>

\* WAIT-SENSE: a hint ends the wait; a halt stops the loop.
Wake ==
  /\ pc = "waiting"
  /\ hint = 1
  /\ hint' = 0
  /\ pc' = IF halted THEN "stopped" ELSE "wokecheck"
  /\ UNCHANGED <<mark, commits, marking, posting, foreign, unseen, halted,
                 stale, taken>>

Worker == TurnBegin \/ InnerTake \/ TurnHalt \/ TurnMore \/ TurnIdle \/ Check
          \/ Wake

Next == Worker \/ Commit \/ Mark \/ Post \/ Foreign \/ Halt

Spec == Init /\ [][Next]_vars /\ WF_vars(Worker) /\ WF_vars(Mark)
        /\ WF_vars(Post)

\* A wake whose check finds no mark took a hint that a foreign notifier
\* posted, or that a MARK posted for a mark an idle check had already taken:
\* the mark taken before its post landed or before the wait took it. Each
\* taken mark accounts for at most one such wake.
StaleBound == stale <= taken + foreign

\* Each mark an idle check took was set by its own write.
TakenBound == taken <= commits

\* Every committed write is read by a later turn, unless the worker stopped.
Seen == unseen ~> (~unseen \/ pc = "stopped")

HaltStops == halted ~> (pc = "stopped")
=============================================================================
