---------------------------- MODULE PgPoolReaper ----------------------------
\* The reaper of PG's pool (src/lib/pg-pool.f REAPER, pg-pool.f:534) with
\* the borrowers' takes from and give-backs to the idle list, and the pool's
\* close, which halts the reaper and closes what is still idle. PgPool.tla's
\* Expire stands for the reaper there; this module checks the reaper's own
\* promise: an idle connection past the bound is closed whether or not the
\* pool is used again, and a halt ends the reaper.
\*
\* Time is the aged flags: a connection ages once the bound has passed since
\* its give-back, so the idle list, oldest first, ages from its first. The
\* reaper's wait is WAIT-UNTIL on NEXT-DUE's deadline, the first's due time,
\* or none with the list empty. Its wake is TASK:WAKE, a counted hint
\* (task.f:1849-1850) posted while the reaper runs (TASK-WAKE, task.f:414-418),
\* which a later wait takes without blocking.
EXTENDS Naturals, Sequences

CONSTANT Conns

\* idle: the idle list, oldest first, each entry a connection and whether
\* the bound has passed since its give-back. asleep: POOL-REC-ASLEEP. due:
\* the reaper's wait has a deadline, NEXT-DUE's with a connection left idle.
\* reaper: reaping (from the loop's top to the facility's release), parking
\* (released, not yet in WAIT-UNTIL), waiting, halted; parking is the
\* header's reaping, split out because a wake posted there must be kept.
\* hints: the reaper's pending wakes. haltReq: POOL-CLOSE has halted it.
VARIABLES idle, asleep, due, reaper, hints, haltReq
vars == <<idle, asleep, due, reaper, hints, haltReq>>

IdleConns == {idle[i].conn : i \in 1..Len(idle)}
AgedIdle(c) == \E i \in 1..Len(idle) : idle[i].conn = c /\ idle[i].aged
Unaged(e) == ~e.aged

\* hints: at most one give-back's between two reaps, since only a reap sets
\* asleep and the wake before each reap takes a pending hint, and the halt's.
TypeOK ==
    /\ idle \in Seq([conn : Conns, aged : BOOLEAN])
    /\ asleep \in BOOLEAN
    /\ due \in BOOLEAN
    /\ reaper \in {"reaping", "parking", "waiting", "halted"}
    /\ hints \in 0..2
    /\ haltReq \in BOOLEAN

\* POOL-OPEN (pg-pool.f:853) starts the reaper reaping with nothing idle;
\* the record is calloc's, so asleep is false.
Init ==
    /\ idle = <<>>
    /\ asleep = FALSE
    /\ due = FALSE
    /\ reaper = "reaping"
    /\ hints = 0
    /\ haltReq = FALSE

\* TAKE-IDLE (pg-pool.f:555) pops the newest, POP-IDLE (pg-pool.f:350); one
\* ENDED? finds ended leaves the list the same way. POOL-CLOSE runs once no
\* borrow runs, so no take or give-back follows a halt.
Take ==
    /\ ~haltReq
    /\ idle # <<>>
    /\ idle' = SubSeq(idle, 1, Len(idle) - 1)
    /\ UNCHANGED <<asleep, due, reaper, hints, haltReq>>

\* GIVE-BACK (pg-pool.f:682) pushes c, PUSH-IDLE (pg-pool.f:353), and
\* WAKE-REAPER (pg-pool.f:674) clears asleep and posts a hint when it was set.
\* SERVE-IDLE's push puts back the newest it just popped and is no step.
Give(c) ==
    /\ ~haltReq
    /\ c \notin IdleConns
    /\ idle' = Append(idle, [conn |-> c, aged |-> FALSE])
    /\ asleep' = FALSE
    /\ hints' = IF asleep THEN hints + 1 ELSE hints
    /\ UNCHANGED <<due, reaper, haltReq>>

\* The bound passes since the oldest give-back not yet aged (AGED?,
\* pg-pool.f:494); a later give-back ages later.
Age ==
    \E i \in 1..Len(idle) :
        /\ ~idle[i].aged
        /\ IF i = 1 THEN TRUE ELSE idle[i - 1].aged
        /\ idle' = [idle EXCEPT ![i].aged = TRUE]
        /\ UNCHANGED <<asleep, due, reaper, hints, haltReq>>

\* REAPER's locked part (pg-pool.f:537-539): SHED (pg-pool.f:519) retires
\* each aged connection, asleep is set to the list's being empty, and
\* NEXT-DUE (pg-pool.f:526) gives a deadline unless it is. A halt requested
\* after the loop's top is served at the next top: HaltReq commutes with Reap
\* and Park, which neither read nor write haltReq or hints, so the guard
\* ~haltReq loses no behaviour.
Reap ==
    /\ reaper = "reaping"
    /\ ~haltReq
    /\ idle' = SelectSeq(idle, Unaged)
    /\ asleep' = (idle' = <<>>)
    /\ due' = (idle' # <<>>)
    /\ reaper' = "parking"
    /\ UNCHANGED <<hints, haltReq>>

\* UNLOCK to TASK:WAIT-UNTIL (pg-pool.f:539-540): a hint posted here stays
\* counted for the wait.
Park ==
    /\ reaper = "parking"
    /\ reaper' = "waiting"
    /\ UNCHANGED <<idle, asleep, due, hints, haltReq>>

\* WAIT-UNTIL returns (task.f:1875, TASK-STOP-UNTIL task.f:1778), taking a
\* hint when one is pending, else at the deadline. The first idle now is the
\* one NEXT-DUE timed or was given back after it, so its aging stands for
\* the deadline passed; a deadline passing earlier only leads to a reap that
\* drops nothing.
Wake ==
    /\ reaper = "waiting"
    /\ \/ hints > 0
       \/ due /\ IF idle = <<>> THEN TRUE ELSE Head(idle).aged
    /\ hints' = IF hints > 0 THEN hints - 1 ELSE 0
    /\ reaper' = "reaping"
    /\ UNCHANGED <<idle, asleep, due, haltReq>>

\* POOL-CLOSE (pg-pool.f:895) TASK:HALTs the reaper (task.f:1370), which
\* requests the halt and posts a hint.
HaltReq ==
    /\ ~haltReq
    /\ haltReq' = TRUE
    /\ hints' = hints + 1
    /\ UNCHANGED <<idle, asleep, due, reaper>>

\* The loop's top, 0 TASK:HALT-UNWIND (pg-pool.f:536, task.f:1326), ends the
\* reaper; LOCK's DEFER-ENTER holds a halt off under the facility and the
\* loop has no other halt point.
Halted ==
    /\ reaper = "reaping"
    /\ haltReq
    /\ reaper' = "halted"
    /\ UNCHANGED <<idle, asleep, due, hints, haltReq>>

\* POOL-CLOSE joins the reaper and closes the idle connections
\* (pg-pool.f:895-899).
CloseIdle ==
    /\ reaper = "halted"
    /\ idle # <<>>
    /\ idle' = <<>>
    /\ UNCHANGED <<asleep, due, reaper, hints, haltReq>>

Closed ==
    /\ reaper = "halted"
    /\ idle = <<>>
    /\ UNCHANGED vars

Next ==
    \/ Take \/ \E c \in Conns : Give(c)
    \/ Age \/ Reap \/ Park \/ Wake \/ HaltReq \/ Halted \/ CloseIdle
    \/ Closed

Spec ==
    /\ Init /\ [][Next]_vars
    /\ WF_vars(Reap) /\ WF_vars(Park) /\ WF_vars(Wake)
    /\ WF_vars(Halted) /\ WF_vars(Age) /\ WF_vars(CloseIdle)

\* An idle connection past the bound leaves the idle list, by the reaper or
\* by a take, however the pool is used.
IdleClosed == \A c \in Conns : AgedIdle(c) ~> (c \notin IdleConns)

\* A halt ends the reaper.
HaltEnds == haltReq ~> (reaper = "halted")
=============================================================================
