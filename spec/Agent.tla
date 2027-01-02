-------------------------------- MODULE Agent --------------------------------
\* AGENT's run (src/lib/net/agent.f): a lead's turns as its TURNING table
\* runs them (TURNING src/lib/net/agent.f:810), the workers it calls, one at
\* a time, and the settling of each agent's MODEL call by
\* SETTLING src/lib/net/agent.f:914 as FREED src/lib/net/agent.f:938 runs it
\* on every exit, under one halt of the run's task at any point where the
\* run waits.
\*
\* Each action named after a line of TURNING or SETTLING is that line: its
\* sense's answer, its action and its move; a line to GOING moves to limited
\* once the spend after the turn is at the limit, else to asking
\* (GOING src/lib/net/agent.f:764). In asking, Send is START sending the
\* request (MODEL:CHAT's START, which clears the call's counts first,
\* START src/lib/net/model.f:7783-7788); each asking line is ASKED taking the
\* reply (MODEL:AWAIT), ASK's finally charging the call's counts
\* (CHARGED src/lib/net/agent.f:502, to the agent's own tally and its lead's
\* workers, LEAD-CHARGED src/lib/net/agent.f:488), the reply classified by
\* WHOLE src/lib/net/agent.f:664 or CUT-SENSED src/lib/net/agent.f:713, and
\* the line's action and move. A halt comes before AWAIT returns or after the
\* charge: one in the line's action, in a report or transcript word that
\* waits, unwinds with the reply charged and the call idle, as one after the
\* move does, so the model takes it after the move. A fault START throws
\* before the request leaves is the failed line at no cost.
\*
\* Spend is in units; a reply costs 0..MaxCost, what the call's counts
\* price (METERED src/lib/net/agent.f:464). A live whole reply costs at least
\* one unit: one whose usage counts no input token is refused E-RESPONSE
\* after ACCEPT-USAGE (USAGE-CHECK src/lib/net/model.f:4549; READ-CHAT's
\* USAGE-CHECK src/lib/net/model.f:5336), the failed line (CUT-SENSED).
\* A journal replay of a whole reply charges nothing:
\* JOURNAL-RESTORE src/lib/net/model.f:5486 reads a chat record by
\* PARSE-CHAT src/lib/net/model.f:5506, which reads no usage, so the counts
\* stay as START's CLEAR-COUNTS zeroed them; only a compaction record's
\* replay reads usage (COMPACT-PARSE src/lib/net/model.f:5520), and AGENT
\* calls no MODEL:COMPACT. Journal bounds those replays in a run. A cut
\* costs anything; one that costs nothing is free (CUT-SENSED), the failed
\* line, as only the limit bounds how often a cut is asked again. A cut
\* whose record failed (MODEL:RECORD-FAULT) is the failed line as any fault
\* is.
\*
\* A worker is opened (MADE src/lib/net/agent.f:954) by the lead's WORKED
\* (WORKER-CALLED src/lib/net/agent.f:1006) with what is left of the lead's
\* limit, set up (SET-UP src/lib/net/agent.f:991), run to its FINAL row
\* (RAN src/lib/net/agent.f:967), answered, then freed by WORKER-CALLED's
\* finally; its charges reach the lead's workers as it spends. MADE's throw
\* frees what it made and is the worked failed line; a setup refusal answers
\* the call, more; a throw of the setup, of the worker's run (its FAILED row)
\* or of the answer, of the worker's settling (CALL-FAULTED, or CLOSE's own
\* failure on a landed call), or of the lead's turn line after the free
\* (TURN-REPORTED src/lib/net/agent.f:1010) is the worked failed line, caught
\* by WORKER-SENSED src/lib/net/agent.f:1012.
\* The model's worker calls no worker of its own.
\*
\* A halt is no input of TURNING: it unwinds the task through every finally
\* (HALT-UNWIND src/lib/task.f:1514-1521, once per run), the worker's first,
\* as WORKER-CALLED's finally frees it, then the lead's, which RUN's caller
\* CLOSEs in a finally (RUN src/lib/net/agent.f:1123). A halt while
\* MODEL:CHAT waits runs ASK's finally, which charges the counts START
\* cleared, and leaves the call started (a SERVE with nothing to take),
\* landed E-CANCELLED (a take that gives a running transfer up) or landed
\* with its outcome (a take of a transfer that had ended),
\* SERVE src/lib/net/model.f:7825. SETTLING's MARKED is
\* MODEL:CANCEL src/lib/net/model.f:7763
\* (CANCEL-LOCKED src/lib/net/model.f:7588): an idle call is clear, a
\* started one marked, a landed one either; AWAITED lands a marked call
\* cancelled, or faulted by a cut record or put run again; CLOSE then frees
\* it. Once the unwind began, a cleanup that pauses yields instead of
\* unwinding again (TCB-HALT-DUE? src/lib/task.f:1517-1518), so settling
\* runs whole; before a halt a call is idle at settling, and clear's path
\* never pauses.
\*
\* Resting on the code, not modelled:
\* - MODEL:START never throws before CLEAR-COUNTS on an idle call: its
\*   TAKE-PREPARED src/lib/net/model.f:1259-1268 throws only on a started
\*   or landed call, so ASK's finally never charges the previous reply's
\*   counts again. Send clearing the counts is what keeps ChargedOnce.
\* - Ends holds only if the report and transcript words that
\*   UNGIVEN src/lib/net/agent.f:754,
\*   UNKNOWN-ANSWERED src/lib/net/agent.f:758,
\*   MESSAGE-TAKEN src/lib/net/agent.f:761 and
\*   CUT-REPORTED src/lib/net/agent.f:652 call return: a throw there leaves
\*   TURNING with no FINAL row, as no catch is around them, where the same
\*   throw in BODY-RAN src/lib/net/agent.f:744 or WORKED is the failed line;
\*   RUN's caller gets the same code either way, and the agent is still freed
\*   by its CLOSE. A throw in a FINAL row's action
\*   (DONE-ENDED src/lib/net/agent.f:788-805) comes once the row is reached,
\*   as Ends asks.
\* - A spent quota fails as any fault unless the caller installed QUOTA!
\*   (QUOTA! src/lib/net/agent.f:1112). ASK-QUOTA src/lib/net/agent.f:692
\*   retains the same request, and QUOTA-CHARGED src/lib/net/agent.f:675
\*   counts a billed refusal once. QuotaBilled is that intermediate reply
\*   while still below the limit, before any TURNING line; a billed refusal
\*   exhausting the limit is Fault, as ASK-QUOTA does not retry it. A quota
\*   wait (QUOTA-WAIT src/lib/net/model.f:7745) and any unbilled refusals
\*   in an opted-in run project to the idle state before Send: runtime
\*   CLEAR-COUNTS clears the unbilled attempt, while the abstract counts
\*   keep the last modeled charge until Send. The own and worker tallies
\*   count every billed attempt. Direct stop or a notice fault ends by the
\*   idle arm of Fault, without a fictitious Send; a task halt is Halt and
\*   Unwind from asking with an idle call. Ends assumes
\*   each such series of unbilled refusals ends (account restored, a billed
\*   or other failed reply, or stop/halt). It does not bound account waiting.
\* - Every wait ends: MODEL's own deadlines end a reply's, and a tool's body,
\*   setup and answer and the caller's words return or throw.
EXTENDS Naturals

\* Limit: the lead's spending limit, in units. MaxCost: the most one reply
\* costs. Journal: the whole replies a journal replays at no cost in a run.
\* FreeFails: a free cut is the failed line, as TURNING says; FALSE is the
\* mutant that asks again instead.
CONSTANTS Limit, MaxCost, Journal, FreeFails

ASSUME Limit \in Nat \ {0}
ASSUME MaxCost \in Nat \ {0}
ASSUME Journal \in Nat
ASSUME FreeFails \in BOOLEAN

L == "lead"
W == "worker"
Agents == {L, W}
Finals == {"done", "stopped", "limited", "failed"}
Inputs == {"plain", "worker", "ungiven", "unknown", "message", "cut", "free",
           "failed", "more", "finished", "halted"}
Stages == {"asking", "running", "working"} \cup Finals

\* stage: each agent's TURNING state. life: none before a worker is made,
\* run from MADE to the end of its turns, settle while FREED settles its
\* call, gone once freed. call: the MODEL call's state. sst: its SETTLING
\* state. own: the agent's own spend (AGENT-OWN); workers: the lead's
\* workers' (AGENT-WORKERS). counts: the modeled reply's price, reset by Send
\* and added by CHARGED; an ignored unbilled quota attempt does not model
\* its runtime count reset. wlim: the worker's limit, the lead's LEFT at MADE. joined:
\* the worker set up. wend: how the worker's part of WORKED ended, the
\* worked input once the worker is freed. halted: the task's one halt came.
\* replays: the journal's free whole replies so far. sensed, mine and wpaid
\* are ghosts: the input each agent's last TURNING line sensed, none before
\* its first and once the lead's WORKED line resets its worker; the costs of
\* the replies each agent's call took, and of every worker's reply.
VARIABLES stage, life, call, sst, own, workers, counts, wlim, joined, wend,
          halted, replays, sensed, mine, wpaid
vars == <<stage, life, call, sst, own, workers, counts, wlim, joined, wend,
          halted, replays, sensed, mine, wpaid>>

Whole == own[L] + workers

\* GOING's answer after a step that leaves the spend at o and w.
Going(a, o, w) ==
    IF (IF a = L THEN o[L] + w >= Limit ELSE o[W] >= wlim)
    THEN "limited" ELSE "asking"

TypeOK ==
    /\ stage \in [Agents -> Stages]
    /\ life \in [Agents -> {"none", "run", "settle", "gone"}]
    /\ call \in [Agents -> {"idle", "started", "landed"}]
    /\ sst \in [Agents -> {"marking", "awaiting", "closed", "faulted"}]
    /\ own \in [Agents -> 0 .. Limit + MaxCost]
    /\ workers \in 0 .. Limit + MaxCost
    /\ counts \in [Agents -> 0 .. MaxCost]
    /\ wlim \in 0 .. Limit
    /\ joined \in BOOLEAN
    /\ wend \in {"none", "more", "failed"}
    /\ halted \in BOOLEAN
    /\ replays \in 0 .. Journal
    /\ sensed \in [Agents -> Inputs \cup {"none"}]

Init ==
    /\ stage = [a \in Agents |-> "asking"]
    /\ life = [a \in Agents |-> IF a = L THEN "run" ELSE "none"]
    /\ call = [a \in Agents |-> "idle"]
    /\ sst = [a \in Agents |-> "marking"]
    /\ own = [a \in Agents |-> 0]
    /\ workers = 0
    /\ counts = [a \in Agents |-> 0]
    /\ wlim = 0
    /\ joined = FALSE
    /\ wend = "none"
    /\ halted = FALSE
    /\ replays = 0
    /\ sensed = [a \in Agents |-> "none"]
    /\ mine = [a \in Agents |-> 0]
    /\ wpaid = 0

Turning(a) == life[a] = "run" /\ ~halted

\* ---- asking ----

\* START: the request sent, the call's counts cleared first.
Send(a) ==
    /\ Turning(a) /\ stage[a] = "asking" /\ call[a] = "idle"
    /\ a = W => joined
    /\ call' = [call EXCEPT ![a] = "started"]
    /\ counts' = [counts EXCEPT ![a] = 0]
    /\ UNCHANGED <<stage, life, sst, own, workers, wlim, joined, wend, halted,
                   replays, sensed, mine, wpaid>>

\* The reply of cost c taken and charged, sensed as `in`, then the line's
\* move to `to`.
Reply(a, c, in, to) ==
    LET o == [own EXCEPT ![a] = @ + c]
        w == IF a = W THEN workers + c ELSE workers
    IN /\ Turning(a) /\ stage[a] = "asking" /\ call[a] = "started"
       /\ call' = [call EXCEPT ![a] = "idle"]
       /\ counts' = [counts EXCEPT ![a] = c]
       /\ own' = o
       /\ workers' = w
       /\ mine' = [mine EXCEPT ![a] = @ + c]
       /\ wpaid' = IF a = W THEN wpaid + c ELSE wpaid
       /\ sensed' = [sensed EXCEPT ![a] = in]
       /\ stage' = [stage EXCEPT ![a] = IF to = "GOING" THEN Going(a, o, w)
                                                       ELSE to]
       /\ UNCHANGED <<life, sst, wlim, joined, wend, halted>>

\* A whole reply's costs: a live one's, or a journal replay's while the
\* journal has one.
WholeCost == (1 .. MaxCost) \cup (IF replays < Journal THEN {0} ELSE {})
Replayed(c) == replays' = IF c = 0 THEN replays + 1 ELSE replays

Plain(a) == \E c \in WholeCost : Reply(a, c, "plain", "running") /\ Replayed(c)

Worker(a) ==
    \E c \in WholeCost :
        /\ a = L /\ Whole + c < Limit
        /\ Reply(a, c, "worker", "working") /\ Replayed(c)

Ungiven(a) ==
    \E c \in WholeCost :
        /\ a = L /\ Whole + c >= Limit
        /\ Reply(a, c, "ungiven", "limited") /\ Replayed(c)

Unknown(a) ==
    \E c \in WholeCost : Reply(a, c, "unknown", "GOING") /\ Replayed(c)

Message(a) ==
    \E c \in WholeCost : Reply(a, c, "message", "GOING") /\ Replayed(c)

Cut(a) ==
    \E c \in 1 .. MaxCost : Reply(a, c, "cut", "GOING") /\ UNCHANGED replays

Free(a) == Reply(a, 0, "free", IF FreeFails THEN "failed" ELSE "GOING")
           /\ UNCHANGED replays

\* Between sends, an idle quota wait can be stopped or its notice can fault.
\* Asking has no separate quota-wait state: this also admits other failures
\* before Send, with no change to the last modeled charge. Only a joined
\* worker can be asking in this sense.
IdleFault(a) ==
    /\ Turning(a) /\ stage[a] = "asking" /\ call[a] = "idle"
    /\ a = W => joined
    /\ stage' = [stage EXCEPT ![a] = "failed"]
    /\ sensed' = [sensed EXCEPT ![a] = "failed"]
    /\ UNCHANGED <<life, call, sst, own, workers, counts, wlim, joined,
                   wend, halted, replays, mine, wpaid>>

Fault(a) ==
    \/ IdleFault(a)
    \/ \E c \in 0 .. MaxCost :
           Reply(a, c, "failed", "failed") /\ UNCHANGED replays

\* A billed refusal in an opted-in run, with a subsequent send still within
\* the spending limit. No TURNING line runs until ASK-QUOTA returns or throws.
QuotaBilled(a) ==
    \E c \in 1 .. MaxCost :
        /\ Reply(a, c, sensed[a], "asking")
        /\ Going(a, own', workers') = "asking"
        /\ UNCHANGED replays

\* ---- running: BODY-RAN ----

Ran(a, in, to) ==
    /\ Turning(a) /\ stage[a] = "running"
    /\ stage' = [stage EXCEPT ![a] = IF to = "GOING" THEN Going(a, own, workers)
                                                    ELSE to]
    /\ sensed' = [sensed EXCEPT ![a] = in]
    /\ UNCHANGED <<life, call, sst, own, workers, counts, wlim, joined, wend,
                   halted, replays, mine, wpaid>>

RanMore(a) == Ran(a, "more", "GOING")
Finished(a) == Ran(a, "finished", "done")
Stopped(a) == Ran(a, "halted", "stopped")
RanFailed(a) == Ran(a, "failed", "failed")

\* ---- working: WORKED, the lead's, once its worker is freed ----

Worked(end, to) ==
    /\ Turning(L) /\ stage[L] = "working" /\ life[W] = "gone"
    /\ wend \in IF end = "failed" THEN {"more", "failed"} ELSE {end}
    /\ stage' = [a \in Agents |->
                    IF a = W THEN "asking"
                    ELSE IF to = "GOING" THEN Going(L, own, workers) ELSE to]
    /\ life' = [life EXCEPT ![W] = "none"]
    /\ call' = [call EXCEPT ![W] = "idle"]
    /\ sst' = [sst EXCEPT ![W] = "marking"]
    /\ own' = [own EXCEPT ![W] = 0]
    /\ counts' = [counts EXCEPT ![W] = 0]
    /\ mine' = [mine EXCEPT ![W] = 0]
    /\ wlim' = 0
    /\ joined' = FALSE
    /\ wend' = "none"
    /\ sensed' = [sensed EXCEPT ![L] = end, ![W] = "none"]
    /\ UNCHANGED <<workers, halted, replays, wpaid>>

WorkedMore == Worked("more", "GOING")
WorkedFailed == Worked("failed", "failed")

\* MADE: the worker opened with what is left of the lead's limit, or its
\* throw, which leaves nothing made.
Make ==
    /\ Turning(L) /\ stage[L] = "working" /\ life[W] = "none" /\ wend = "none"
    /\ \/ /\ life' = [life EXCEPT ![W] = "run"]
          /\ wlim' = Limit - Whole
          /\ UNCHANGED wend
       \/ /\ life' = [life EXCEPT ![W] = "gone"]
          /\ wend' = "failed"
          /\ UNCHANGED wlim
    /\ UNCHANGED <<stage, call, sst, own, workers, counts, joined, halted,
                   replays, sensed, mine, wpaid>>

\* SET-UP: the worker given its texts, tools and settings, or the call's
\* arguments refused (more, or failed when the refusal's answer throws) or
\* the setup thrown (failed), the worker freed.
SetUp ==
    /\ Turning(W) /\ ~joined /\ stage[W] = "asking"
    /\ \/ /\ joined' = TRUE
          /\ UNCHANGED <<life, sst, wend>>
       \/ /\ wend' \in {"more", "failed"}
          /\ life' = [life EXCEPT ![W] = "settle"]
          /\ sst' = [sst EXCEPT ![W] = "marking"]
          /\ UNCHANGED joined
    /\ UNCHANGED <<stage, call, own, workers, counts, wlim, halted, replays,
                   sensed, mine, wpaid>>

\* ---- ending: a FINAL row's action run, then the agent freed ----

\* The lead's RUN returns or throws and its caller CLOSEs it; a worker's
\* outcome is answered, which may throw, before WORKER-CALLED frees it.
Return(a) ==
    /\ Turning(a) /\ stage[a] \in Finals
    /\ a = W => joined
    /\ life' = [life EXCEPT ![a] = "settle"]
    /\ sst' = [sst EXCEPT ![a] = "marking"]
    /\ IF a = W
       THEN wend' \in IF stage[W] = "failed" THEN {"failed"}
                      ELSE {"more", "failed"}
       ELSE UNCHANGED wend
    /\ UNCHANGED <<stage, call, own, workers, counts, wlim, joined, halted,
                   replays, sensed, mine, wpaid>>

\* ---- the halt ----

Halt ==
    /\ ~halted /\ life[L] = "run"
    /\ halted' = TRUE
    /\ UNCHANGED <<stage, life, call, sst, own, workers, counts, wlim, joined,
                   wend, replays, sensed, mine, wpaid>>

\* The innermost agent still turning unwound: a call MODEL:CHAT waits on
\* is charged its counts by ASK's finally and left started or landed.
Unwind(a) ==
    LET x == IF call[a] = "started" THEN counts[a] ELSE 0
    IN /\ halted /\ life[a] = "run"
       /\ a = W \/ life[W] \in {"none", "gone"}
       /\ life' = [life EXCEPT ![a] = "settle"]
       /\ sst' = [sst EXCEPT ![a] = "marking"]
       /\ call' \in {[call EXCEPT ![a] = s] :
                        s \in IF call[a] = "started" THEN {"started", "landed"}
                              ELSE {call[a]}}
       /\ own' = [own EXCEPT ![a] = @ + x]
       /\ workers' = IF a = W THEN workers + x ELSE workers
       /\ UNCHANGED <<stage, counts, wlim, joined, wend, halted, replays,
                      sensed, mine, wpaid>>

\* ---- SETTLING ----

Settling(a) ==
    UNCHANGED <<stage, life, own, workers, counts, wlim, joined, wend, halted,
                replays, sensed, mine, wpaid>>

Clear(a) ==
    /\ life[a] = "settle" /\ sst[a] = "marking"
    /\ call[a] \in {"idle", "landed"}
    /\ sst' = [sst EXCEPT ![a] = "closed"]
    /\ UNCHANGED call /\ Settling(a)

Marked(a) ==
    /\ life[a] = "settle" /\ sst[a] = "marking"
    /\ call[a] \in {"started", "landed"}
    /\ sst' = [sst EXCEPT ![a] = "awaiting"]
    /\ UNCHANGED call /\ Settling(a)

Cancelled(a) ==
    /\ life[a] = "settle" /\ sst[a] = "awaiting"
    /\ call' = [call EXCEPT ![a] = "idle"]
    /\ sst' = [sst EXCEPT ![a] = "closed"]
    /\ Settling(a)

Faulted(a) ==
    /\ life[a] = "settle" /\ sst[a] = "awaiting"
    /\ call' = [call EXCEPT ![a] = "idle"]
    /\ sst' = [sst EXCEPT ![a] = "faulted"]
    /\ Settling(a)

\* The FINAL rows: MODEL:CLOSE, and the agent freed. A worker's faulted
\* settling, or CLOSE's own failure on a landed call, throws out of
\* WORKER-CALLED's finally.
Close(a) ==
    /\ life[a] = "settle" /\ sst[a] \in {"closed", "faulted"}
    /\ life' = [life EXCEPT ![a] = "gone"]
    /\ IF a = W
       THEN wend' \in IF sst[W] = "faulted" THEN {"failed"}
                      ELSE IF call[W] = "landed" THEN {wend, "failed"}
                      ELSE {wend}
       ELSE UNCHANGED wend
    /\ UNCHANGED <<stage, call, sst, own, workers, counts, wlim, joined,
                   halted, replays, sensed, mine, wpaid>>

\* The run over: nothing is left to step.
Over == life[L] = "gone" /\ UNCHANGED vars

Asked(a) ==
    Plain(a) \/ Worker(a) \/ Ungiven(a) \/ Unknown(a) \/ Message(a)
    \/ Cut(a) \/ Free(a) \/ Fault(a)

Running(a) == RanMore(a) \/ Finished(a) \/ Stopped(a) \/ RanFailed(a)

Settles(a) == Clear(a) \/ Marked(a) \/ Cancelled(a) \/ Faulted(a)

Next ==
    \/ Make \/ SetUp \/ WorkedMore \/ WorkedFailed \/ Halt \/ Over
    \/ \E a \in Agents :
          \/ Send(a) \/ QuotaBilled(a) \/ Asked(a) \/ Running(a) \/ Return(a)
          \/ Unwind(a) \/ Settles(a) \/ Close(a)

Spec == Init /\ [][Next]_vars /\ WF_vars(Next)

\* ---- properties ----

\* Every agent opened is freed, the lead last; unhalted, the lead's turns
\* reach a FINAL row.
Ends ==
    <>(/\ life[L] = "gone" /\ life[W] \in {"none", "gone"}
       /\ (halted \/ stage[L] \in Finals))

\* An agent asks only below the limit, a worker's own and the lead's whole.
NoRequestAtLimit ==
    \A a \in Agents :
        (life[a] = "run" /\ stage[a] = "asking")
            => /\ Whole < Limit
               /\ a = W => own[W] < wlim

\* Each reply's cost is charged once to its agent, and a worker's once to
\* its lead's workers, so the lead's own and its workers' spend is the cost
\* of every reply of the run.
ChargedOnce ==
    /\ \A a \in Agents : own[a] = mine[a]
    /\ workers = wpaid

\* A live worker runs inside its lead's working turn.
WorkerInside ==
    life[W] \in {"run", "settle"} => life[L] = "run" /\ stage[L] = "working"

\* MODEL:CLOSE never meets a started call.
CloseIdle ==
    \A a \in Agents :
        (life[a] = "settle" /\ sst[a] \in {"closed", "faulted"})
            => call[a] # "started"
=============================================================================
