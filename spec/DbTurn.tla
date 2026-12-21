------------------------------- MODULE DbTurn -------------------------------
\* DB's in-process writer turn: one per DB:database (src/lib/db.f),
\* which WITH-STABLE-WRITER takes around its existing body, so
\* WRITE, UPDATE and both collector steps queue in the process and one task
\* at a time tries the cross-process flock (STABLE-LOCK, AWAIT-LOCK and
\* WAIT-LOCK, which blocks in the kernel's lock queue; not modelled). The
\* database holds a gate (a TASK:FACILITY taken only across field updates),
\* the task holding the turn and a FIFO of waiter records, each owned by its
\* waiting task's WITH-TURN call. Each step that takes the gate is one atomic
\* step here.
\*
\* WITH-TURN: the turn's holder fails at once with E-BUSY, which changes no
\* state here; on a free turn the arriver holds it; else it links its record
\* at the FIFO's tail and waits. The wait loop tests the halt, then its
\* record, before every wait:
\*
\*    begin  0 TASK:HALT-UNWIND  granted? if hold then  TASK:WAIT  again
\*
\* and a finally around the loop, under the gate, unlinks a record that was
\* not granted, or passes on a grant that raced the halt as a give back
\* does. Give back, the outer WITH-TURN's finally, pops the FIFO's head,
\* makes it the holder, marks its record granted and wakes it (TASK:WAKE);
\* an empty FIFO frees the turn. A holder that is halted gives back through
\* the same finally, so its halt is not a separate step.
\*
\* The park is TASK:WAIT/WAKE's (task.f's TASK-STOP and TASK-WAKE), which
\* holds at most one hint (spec/TaskPark.tla): a WAKE sets the hint of a task
\* that runs, changing nothing when it is set already, and sets nothing for
\* one that has ended; a WAIT takes the hint whoever set it, blocking while
\* there is none. So a hint set before the waiter parks is kept, not lost,
\* but two WAKEs before one WAIT leave one hint; a hint may be a stray
\* (another library's WAKE, a stale one) that wakes the loop with nothing
\* granted; and a WAIT elsewhere in a task that is not in the loop (before
\* it arrives, inside its body) may take the hint. A WAKE between a WAIT's
\* take of the count and its clear of the cell (PARK-TAKE) sets nothing, as
\* one just before the WAIT would; the loop reads its state only after the
\* clear, so it sees that WAKE's change and the WAKE stands for one before
\* the WAIT: a WAIT is one step here.
\* TASK:HALT marks the task and sets its hint; HALT-UNWIND serves the halt
\* where the loop calls it.
\*
\* Left out: the group (followers, outcome), which is not built; a second
\* arrival by one task, which a stray before its arrival stands for; and
\* HALT-UNWIND inside a callback or DEFER-ENTER, which the turn never is.
EXTENDS Naturals, Sequences

\* Tasks: the tasks that each arrive once. Halts: the TASK:HALTs sent.
\* Strays: the stray hints posted. WakeHead, Unlink and HeadFirst are TRUE
\* in the code; each FALSE is a control (see DbTurn-*.cfg).
CONSTANTS Tasks, Halts, Strays, WakeHead, Unlink, HeadFirst

None == "none"

\* pc: "idle" before WITH-TURN; "check", "park", "woke" in the wait loop;
\* "hold" holding the turn; "done" after give back; "out" after leaving the
\* loop by a halt (Leave).
\* wstate: the record's state, "none" for a task that never linked,
\* "queued", "granted", or "left" once the halt's finally ran.
VARIABLES pc, turn, fifo, wstate, ticket, next, hints, halted, halts,
          strays
vars == <<pc, turn, fifo, wstate, ticket, next, hints, halted, halts,
          strays>>

Waiting == {"check", "park", "woke"}
Holding == {"hold"}
Ended == {"done", "out"}

TypeOK ==
    /\ pc \in [Tasks -> {"idle"} \cup Waiting \cup Holding \cup Ended]
    /\ turn \in Tasks \cup {None}
    /\ fifo \in Seq(Tasks)
    /\ wstate \in [Tasks -> {"none", "queued", "granted", "left"}]
    /\ ticket \in [Tasks -> Nat]
    /\ next \in Nat
    /\ hints \in [Tasks -> 0..1]
    /\ halted \in [Tasks -> BOOLEAN]
    /\ halts \in 0..Halts
    /\ strays \in 0..Strays

Init ==
    /\ pc = [t \in Tasks |-> "idle"]
    /\ turn = None
    /\ fifo = <<>>
    /\ wstate = [t \in Tasks |-> "none"]
    /\ ticket = [t \in Tasks |-> 0]
    /\ next = 1
    /\ hints = [t \in Tasks |-> 0]
    /\ halted = [t \in Tasks |-> FALSE]
    /\ halts = Halts
    /\ strays = Strays

Drop(s, t) == SelectSeq(s, LAMBDA u : u # t)

\* Give back's grant, under the gate: the FIFO's head becomes the holder,
\* its record granted, and is woken; an empty FIFO frees the turn. HeadFirst
\* FALSE grants the tail; WakeHead FALSE wakes nobody. w is the record
\* states the grant writes into.
Grant(w) ==
    IF fifo = <<>>
    THEN /\ turn' = None /\ fifo' = <<>>
         /\ wstate' = w /\ UNCHANGED hints
    ELSE LET g == IF HeadFirst THEN Head(fifo) ELSE fifo[Len(fifo)]
         IN /\ turn' = g
            /\ fifo' = Drop(fifo, g)
            /\ wstate' = [w EXCEPT ![g] = "granted"]
            /\ hints' = IF WakeHead THEN [hints EXCEPT ![g] = 1] ELSE hints

\* WITH-TURN's entry, under the gate. A free turn's FIFO is empty
\* (FreeEmpty), so the arriver jumps no waiter. A waiter enters the loop at
\* its head, the halt test.
Arrive(t) ==
    /\ pc[t] = "idle"
    /\ IF turn = None
       THEN /\ turn' = t /\ pc' = [pc EXCEPT ![t] = "hold"]
            /\ UNCHANGED <<fifo, wstate, ticket, next>>
       ELSE /\ fifo' = Append(fifo, t)
            /\ wstate' = [wstate EXCEPT ![t] = "queued"]
            /\ ticket' = [ticket EXCEPT ![t] = next]
            /\ next' = next + 1
            /\ pc' = [pc EXCEPT ![t] = "woke"]
            /\ UNCHANGED turn
    /\ UNCHANGED <<hints, halted, halts, strays>>

\* The loop reads its record: granted, it holds the turn; else it parks.
Check(t) ==
    /\ pc[t] = "check"
    /\ pc' = [pc EXCEPT ![t] = IF wstate[t] = "granted" THEN "hold" ELSE "park"]
    /\ UNCHANGED <<turn, fifo, wstate, ticket, next, hints, halted, halts,
                   strays>>

\* TASK:WAIT takes the hint, blocking while there is none; the loop goes
\* back to its head.
Park(t) ==
    /\ pc[t] = "park" /\ hints[t] > 0
    /\ hints' = [hints EXCEPT ![t] = 0]
    /\ pc' = [pc EXCEPT ![t] = "woke"]
    /\ UNCHANGED <<turn, fifo, wstate, ticket, next, halted, halts, strays>>

\* The loop's finally, under the gate: it passes on a grant that raced the
\* halt, or unlinks the record (Unlink FALSE leaves it linked), and the task
\* leaves the turn, its record left.
Leave(t) ==
    /\ pc' = [pc EXCEPT ![t] = "out"]
    /\ IF wstate[t] = "granted"
       THEN Grant([wstate EXCEPT ![t] = "left"])
       ELSE /\ fifo' = IF Unlink THEN Drop(fifo, t) ELSE fifo
            /\ wstate' = [wstate EXCEPT ![t] = "left"]
            /\ UNCHANGED <<turn, hints>>
    /\ UNCHANGED <<ticket, next, halted, halts, strays>>

\* The loop's head, 0 TASK:HALT-UNWIND: no halt goes on to the check; a halt
\* throws into the finally.
Woke(t) ==
    /\ pc[t] = "woke"
    /\ IF ~halted[t]
       THEN /\ pc' = [pc EXCEPT ![t] = "check"]
            /\ UNCHANGED <<turn, fifo, wstate, ticket, next, hints, halted,
                           halts, strays>>
       ELSE Leave(t)

\* The outer WITH-TURN's finally, after its body or a halt's unwind.
GiveBack(t) ==
    /\ pc[t] = "hold"
    /\ pc' = [pc EXCEPT ![t] = "done"]
    /\ Grant(wstate)
    /\ UNCHANGED <<ticket, next, halted, halts, strays>>

\* TASK:HALT of a task that runs: mark it and set its hint.
Halt(t) ==
    /\ halts > 0 /\ pc[t] \notin Ended
    /\ halts' = halts - 1
    /\ halted' = [halted EXCEPT ![t] = TRUE]
    /\ hints' = [hints EXCEPT ![t] = 1]
    /\ UNCHANGED <<pc, turn, fifo, wstate, ticket, next, strays>>

\* A stray WAKE: another library's, or one left from an earlier wait.
Stray(t) ==
    /\ strays > 0 /\ pc[t] \notin Ended
    /\ strays' = strays - 1
    /\ hints' = [hints EXCEPT ![t] = 1]
    /\ UNCHANGED <<pc, turn, fifo, wstate, ticket, next, halted, halts>>

\* A WAIT outside the loop, before arrival or in the body, takes the hint.
Elsewhere(t) ==
    /\ pc[t] \in {"idle"} \cup Holding /\ hints[t] > 0
    /\ hints' = [hints EXCEPT ![t] = 0]
    /\ UNCHANGED <<pc, turn, fifo, wstate, ticket, next, halted, halts,
                   strays>>

\* The task's own steps once it has arrived: weakly fair in LiveSpec.
Step(t) == Check(t) \/ Park(t) \/ Woke(t) \/ GiveBack(t)

Next == \E t \in Tasks :
            \/ Arrive(t) \/ Step(t)
            \/ Halt(t) \/ Stray(t) \/ Elsewhere(t)

Spec == Init /\ [][Next]_vars
LiveSpec == Spec /\ \A t \in Tasks : WF_vars(Step(t))

\* At most one task holds the turn, and it is the database's holder.
OneHolder == \A t \in Tasks : pc[t] \in Holding => turn = t

\* A free turn has no waiter.
FreeEmpty == turn = None => fifo = <<>>

\* Grants among waiters go in the order they linked: no waiter is granted
\* while one linked before it still waits. Waiters that left by halt drop
\* out, as their record is "left".
FifoOrder == \A t, u \in Tasks :
                 wstate[t] = "granted" /\ wstate[u] = "queued"
                     => ticket[u] > ticket[t]

\* No waiter is both granted and unlinked: one that left the loop by halt
\* never holds the turn once its finally has run.
NoGrantedLeft == \A t \in Tasks : wstate[t] = "left" => turn # t

\* Every linked record is a task still in its wait loop, not yet granted.
NoLinkedLeft == \A i \in 1..Len(fifo) :
                    pc[fifo[i]] \in Waiting /\ wstate[fifo[i]] = "queued"

\* A halted waiter parks only with a hint, which wakes it to serve its halt.
HaltWakes == \A t \in Tasks : pc[t] = "park" /\ halted[t] => hints[t] > 0

\* Every arrival that waits holds the turn or leaves by halt.
Served == \A t \in Tasks : pc[t] \in Waiting ~> pc[t] \in Holding \cup Ended
=============================================================================
