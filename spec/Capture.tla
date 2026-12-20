------------------------------- MODULE Capture --------------------------------
(* One capture (src/lib/process.f) of one child's output pipe, with one    *)
(* process the child started that may hold the pipe's write end: none, one *)
(* in the child's tree, which KILL-TREE reaches, or one outside it, which  *)
(* it does not. The child writes up to Writes bytes and exits; the holder  *)
(* writes at any time, for ever if it likes, and may end on its own. The   *)
(* pipe holds Cap bytes. RUNNING reads ready bytes, closes the pipe at end *)
(* of file, and goes DRAINING once the exit watch is heard; the deadline   *)
(* may pass at any time, and then the tree is killed, every descriptor     *)
(* closed and the child reaped. DRAINING closes the watch, polls for a     *)
(* hang-up (no writer left), takes the pipe's queued count, kills the tree *)
(* when the pipe was not hung up, reads exactly the counted bytes, closes  *)
(* every descriptor and reaps the child: ENDED. A byte is "c", the         *)
(* child's, or "h", the holder's. stderr behaves as stdout, and stdin, the *)
(* stop, the cancel descriptors and the tick act only through Fail; they   *)
(* are left out.                                                           *)
EXTENDS Naturals, Sequences

CONSTANTS Writes, Cap

ASSUME Writes \in Nat /\ Cap \in Nat \ {0}

Fds == {"pipe", "watch"}
Steps == {"poll", "count", "kill", "read"}

(* phase: the capture's state; step: where DRAINING is. child: "live",     *)
(* "exited" unreaped, "reaped". kind, alive: the holder and whether it     *)
(* runs. pipe: the bytes in the pipe, oldest first. wrote, got: the        *)
(* child's bytes written and in the answer. open, closes: each descriptor  *)
(* open and its closes. reaps: the child's reaps. late: the deadline has   *)
(* passed; timed: the capture ended on it. failed: it ended on a throw.    *)
(* held: the poll found a writer; left: counted bytes not yet read.        *)
VARIABLES phase, step, child, kind, alive, pipe, wrote, got, open, closes,
          reaps, late, timed, failed, held, left

vars == <<phase, step, child, kind, alive, pipe, wrote, got, open, closes,
          reaps, late, timed, failed, held, left>>

TypeOK ==
    /\ phase \in {"running", "draining", "ended"}
    /\ step \in Steps
    /\ child \in {"live", "exited", "reaped"}
    /\ kind \in {"none", "tree", "outside"}
    /\ alive \in BOOLEAN
    /\ pipe \in Seq({"c", "h"}) /\ Len(pipe) <= Cap
    /\ wrote \in 0..Writes /\ got \in 0..Writes
    /\ open \in [Fds -> BOOLEAN]
    /\ closes \in [Fds -> 0..2]
    /\ reaps \in 0..2
    /\ late \in BOOLEAN /\ timed \in BOOLEAN
    /\ failed \in BOOLEAN
    /\ held \in BOOLEAN
    /\ left \in 0..Cap

Init ==
    /\ phase = "running"
    /\ step = "poll"
    /\ child = "live"
    /\ kind \in {"none", "tree", "outside"}
    /\ alive = (kind # "none")
    /\ pipe = <<>>
    /\ wrote = 0 /\ got = 0
    /\ open = [f \in Fds |-> TRUE]
    /\ closes = [f \in Fds |-> 0]
    /\ reaps = 0
    /\ late = FALSE /\ timed = FALSE
    /\ failed = FALSE
    /\ held = FALSE
    /\ left = 0

Writer == child = "live" \/ alive

Close(f) ==
    /\ open' = [open EXCEPT ![f] = FALSE]
    /\ closes' = [closes EXCEPT ![f] = @ + 1]

(* CLOSE-ALL-CAPTURE-FDS: a closed cell holds -1, which CLOSE-CELL skips.  *)
CloseAll ==
    /\ open' = [f \in Fds |-> FALSE]
    /\ closes' = [f \in Fds |-> IF open[f] THEN closes[f] + 1 ELSE closes[f]]

(* KILL-TREE: the exited child's group still names a holder in its tree.   *)
KillTree ==
    alive' = IF kind = "tree" THEN FALSE ELSE alive

Take ==
    /\ pipe' = Tail(pipe)
    /\ got' = IF Head(pipe) = "c" THEN got + 1 ELSE got

(* ---- The child, the holder and the clock                                *)

ChildWrite ==
    /\ child = "live" /\ wrote < Writes
    /\ open["pipe"] /\ Len(pipe) < Cap
    /\ pipe' = Append(pipe, "c")
    /\ wrote' = wrote + 1
    /\ UNCHANGED <<phase, step, child, kind, alive, got, open, closes, reaps,
                   late, timed, failed, held, left>>

ChildExit ==
    /\ child = "live"
    /\ child' = "exited"
    /\ UNCHANGED <<phase, step, kind, alive, pipe, wrote, got, open, closes,
                   reaps, late, timed, failed, held, left>>

(* A write to a pipe whose read end is closed fails and lands nowhere.     *)
HolderWrite ==
    /\ alive /\ open["pipe"] /\ Len(pipe) < Cap
    /\ pipe' = Append(pipe, "h")
    /\ UNCHANGED <<phase, step, child, kind, alive, wrote, got, open, closes,
                   reaps, late, timed, failed, held, left>>

HolderEnd ==
    /\ alive
    /\ alive' = FALSE
    /\ UNCHANGED <<phase, step, child, kind, pipe, wrote, got, open, closes,
                   reaps, late, timed, failed, held, left>>

Late ==
    /\ ~late
    /\ late' = TRUE
    /\ UNCHANGED <<phase, step, child, kind, alive, pipe, wrote, got, open,
                   closes, reaps, timed, failed, held, left>>

(* ---- RUNNING                                                            *)

Read ==
    /\ phase = "running" /\ open["pipe"] /\ pipe # <<>>
    /\ Take
    /\ UNCHANGED <<phase, step, child, kind, alive, wrote, open, closes,
                   reaps, late, timed, failed, held, left>>

Eof ==
    /\ phase = "running" /\ open["pipe"] /\ pipe = <<>> /\ ~Writer
    /\ Close("pipe")
    /\ UNCHANGED <<phase, step, child, kind, alive, pipe, wrote, got, reaps,
                   late, timed, failed, held, left>>

Heard ==
    /\ phase = "running" /\ child = "exited"
    /\ phase' = "draining"
    /\ UNCHANGED <<step, child, kind, alive, pipe, wrote, got, open, closes,
                   reaps, late, timed, failed, held, left>>

(* A child that exits after the poll ran out is killed and reaped all the  *)
(* same.                                                                   *)
Deadline ==
    /\ phase = "running" /\ late
    /\ KillTree
    /\ CloseAll
    /\ child' = "reaped"
    /\ reaps' = reaps + 1
    /\ timed' = TRUE
    /\ phase' = "ended"
    /\ UNCHANGED <<step, kind, pipe, wrote, got, late, failed, held, left>>

(* ---- DRAINING                                                           *)

Poll ==
    /\ phase = "draining" /\ step = "poll"
    /\ Close("watch")
    /\ held' = (open["pipe"] /\ Writer)
    /\ step' = "count"
    /\ UNCHANGED <<phase, child, kind, alive, pipe, wrote, got, reaps, late,
                   timed, failed, left>>

Count ==
    /\ phase = "draining" /\ step = "count"
    /\ left' = IF open["pipe"] THEN Len(pipe) ELSE 0
    /\ step' = "kill"
    /\ UNCHANGED <<phase, child, kind, alive, pipe, wrote, got, open, closes,
                   reaps, late, timed, failed, held>>

Kill ==
    /\ phase = "draining" /\ step = "kill"
    /\ IF held THEN KillTree ELSE UNCHANGED alive
    /\ step' = "read"
    /\ UNCHANGED <<phase, child, kind, pipe, wrote, got, open, closes, reaps,
                   late, timed, failed, held, left>>

ReadCounted ==
    /\ phase = "draining" /\ step = "read" /\ left > 0
    /\ Take
    /\ left' = left - 1
    /\ UNCHANGED <<phase, step, child, kind, alive, wrote, open, closes,
                   reaps, late, timed, failed, held>>

Finish ==
    /\ phase = "draining" /\ step = "read" /\ left = 0
    /\ CloseAll
    /\ child' = "reaped"
    /\ reaps' = reaps + 1
    /\ phase' = "ended"
    /\ UNCHANGED <<step, kind, alive, pipe, wrote, got, late, timed, failed,
                   held, left>>

(* A throw: a stop or cancellation heard, a tick's throw, a read, poll or  *)
(* count that fails, or a byte past a span; a TASK:HALT seen in the tick,  *)
(* the stop or the deadline look takes the same step (HALT-ENDS).          *)
(* END-CAPTURE kills the tree, reaps the child and closes every            *)
(* descriptor, in either phase.                                            *)
Fail ==
    /\ phase \in {"running", "draining"}
    /\ KillTree /\ CloseAll
    /\ child' = "reaped" /\ reaps' = reaps + 1
    /\ failed' = TRUE /\ phase' = "ended"
    /\ UNCHANGED <<step, kind, pipe, wrote, got, late, timed, held, left>>

Ended ==
    /\ phase = "ended"
    /\ UNCHANGED vars

Capture == Read \/ Eof \/ Heard \/ Deadline \/ Poll \/ Count \/ Kill
           \/ ReadCounted \/ Finish \/ Fail

Next ==
    \/ ChildWrite \/ ChildExit \/ HolderWrite \/ HolderEnd \/ Late
    \/ Capture
    \/ Ended

(* Each of the capture's steps but Fail is weakly fair, as each turn of    *)
(* the code hears the watch whatever it reads; a throw, the child, the     *)
(* holder and the clock owe nothing.                                       *)
Fairness ==
    /\ WF_vars(Read) /\ WF_vars(Eof) /\ WF_vars(Heard) /\ WF_vars(Deadline)
    /\ WF_vars(Poll) /\ WF_vars(Count) /\ WF_vars(Kill)
    /\ WF_vars(ReadCounted) /\ WF_vars(Finish)

Spec == Init /\ [][Next]_vars /\ Fairness

(* ---- Properties                                                         *)

(* What the child wrote before its exit is in the answer.                  *)
AnswerWhole == (phase = "ended" /\ ~timed /\ ~failed) => got = wrote

(* A counted read never waits: its bytes are in the pipe.                  *)
CountedThere == (phase = "draining" /\ step = "read") => Len(pipe) >= left

ReapedOnce == reaps <= 1

ClosedOnce == \A f \in Fds : closes[f] <= 1

NoneOpen == phase = "ended" => (\A f \in Fds : ~open[f]) /\ child = "reaped"

(* The capture ends once the child exits, whatever the holder does.        *)
EndsOnExit == (child = "exited") ~> (phase = "ended")

===============================================================================
