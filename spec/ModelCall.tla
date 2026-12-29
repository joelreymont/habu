----------------------------- MODULE ModelCall -----------------------------
(* MODEL's call (src/lib/net/model.f: START, SERVE, AWAIT, CLOSE, CANCEL,  *)
(* REQUEST-STOP, REQUEST-LAST, ACCOUNT, the resend TIER-RESEND! turns on,  *)
(* the rest and resend RESEND-WAIT! turns on and the hold PACE! turns on), *)
(* over CURL's record and request machines (src/lib/net/curl.f: NEXT-ARM,  *)
(* NEXT-READY?, NEXT-TAKE, ABANDON, CLEANUP, OWNER-END, SERVICE-ONE) and   *)
(* TASK's halt and wait (src/lib/task.f: HALT, PAUSE, HALT-UNWIND,         *)
(* DEFER-ENTER, DEFER-LEAVE, WAIT, WAKE). One owner task owns every call,  *)
(* the CURL loop serves their records, and another task may CANCEL,        *)
(* REQUEST-STOP or REQUEST-LAST any call at any time. Whether the owner    *)
(* follows the header's caller rule (model.f: it CANCELs, then AWAITs, its *)
(* busy calls in a finally) is fixed at Init. Each step of the owner is    *)
(* one hold of the call's gate, or a step no other task can tell apart     *)
(* from one: another task's CANCEL or stop may come between any two.       *)
EXTENDS Naturals

CONSTANTS Calls, MaxChunks, MaxStarts, MaxRests, Paced, HoldKinds, EndWaits

ASSUME Paced \subseteq Calls /\ HoldKinds \subseteq {"new", "tier", "rest", "held"}

(* EndWaits: the owner may wait for a started call's transfer to end       *)
(* (EndWait), which costs states; a run with it FALSE never waits so.      *)
ASSUME EndWaits \in BOOLEAN

(* RestCancel: AWAIT CANCELs a resting or held call whose REST-PARK heard *)
(* a stop the hook threw for, and lets it land before it rethrows         *)
(* (RestStop). ModelCall-stopleave.cfg sets it FALSE, a mutant whose      *)
(* AWAIT rethrows at once, leaving the call started.                      *)
RestCancel == TRUE

(* Mutant switches: each is FALSE in every run but its mutant's, a        *)
(* ModelCall-m-*.cfg that sets it TRUE and must violate the one property  *)
(* it lists (spec/README.md, ModelCall). Each breaks the step it names.   *)
StartClosed == FALSE         \* Start: a closed call starts again
CleanupKeepsLc == FALSE      \* CleanupStep: a left call does not land
OwnerKeepsRecs == FALSE      \* OwnerEnd: OWNER-MARK abandons no record
StartNoPost == FALSE         \* TailAt: START posts no hint
HoldKeepsDue == FALSE        \* HoldStep: SEND-HELD keeps the call due
CloseStarted == FALSE        \* CloseBody: CLOSE frees a started call
QuitIgnoresRule == FALSE     \* Quit: the owner ends inside its rule
FaultKeepsCharge == FALSE    \* FaultAs: a dispatch fault keeps its charge
OwnerEndKeepsCharge == FALSE \* OwnerEnd: OWNER-END gives back no charge
PauseNoCut == FALSE          \* PauseAfter: a halt's PAUSE cuts no transfer
HoldIgnoresCancel == FALSE   \* HoldStep: a cancelled held call is sent
HoldIgnoresStop == FALSE     \* HoldStep: a stopped held call is sent
DispatchIgnoresStop == FALSE \* Dispatch: a stopped call claims a transfer
HoldIgnoresHalt == FALSE     \* HoldStep: a held call is sent under a halt
TimeoutRests == FALSE        \* Take: a silent call's failure rests
ThrowLeavesLanded == FALSE   \* TailAt: AWAIT leaves a thrown call landed
LeaveStopsAtEnd == FALSE     \* LeaveRun: no record is left once the owner ended
ArmKeepsHeld == FALSE        \* HeldAfterArm: a done record's read keeps its piece

(* Tiered is the calls whose sends may end E-TIER, which TIER-RESEND!      *)
(* sends again: every call, unless a run's configuration sets this         *)
(* definition. ModelCall-two.cfg runs two calls with no chunk, rest or     *)
(* hold and sets it to the first, so the second is the smaller: its one    *)
(* send starts, lands at once or claims a transfer, and is served,         *)
(* awaited, cancelled, stopped, halted and closed as the first's is, but   *)
(* is never sent again, while the first's tier resend takes and posts the  *)
(* hints the two share. The chunks, rests and holds of a call, and the     *)
(* tier resend of a second, are left to the one-call runs.                 *)
Tiered == Calls

ASSUME Tiered \subseteq Calls

(* Silent is the calls whose sends may end silent: the request was sent    *)
(* whole and the reply did not end within the send's bound, which lands    *)
(* the call E-TIMEOUT, outside RESENDS?'s class and never E-TIER           *)
(* (TRANSFER-FAULT). Every call, unless a run's configuration sets this    *)
(* definition: ModelCall-two.cfg, whose calls never rest, sets it empty.   *)
Silent == Calls

ASSUME Silent \subseteq Calls

(* tier is the call's TIER-MACHINE state, kept in its receipt; tierOut,    *)
(* whether its landed send ended E-TIER with TIER-SENSE's other conditions *)
(* holding (TIER-RESEND! on, a tier named, its record kept); at resuming,  *)
(* whether its outcome is still E-TIER, as it is from TIER-SENSE until     *)
(* TIER-STANDARD's hold stores another. A send that                        *)
(* ended E-TIER without them steps as one that did not. resend is the      *)
(* call's RESEND-MACHINE, kept in its receipt: step, its state, which      *)
(* RESEND-MOVE stores only once the transition's action has returned; out, *)
(* whether its landed send is in REST-OUT?'s class: its land machine's     *)
(* ending, chosen as it lands (Take, Dispatch), is failed, or unsent after *)
(* its key read failed, its fault is in RESENDS?'s class with RESEND-WAIT! *)
(* on, and its record is kept. It holds through the rest the send begins,  *)
(* as the receipt does, until the next send is claimed; rests, how many    *)
(* times this start has rested; timeout, whether its landed send ended     *)
(* E-TIMEOUT, until the next send is claimed. A send outside the class     *)
(* steps as out = FALSE. due, whether the call is resting or held:         *)
(* RECEIPT-DUE is not 0. Time is not modelled: a resting call may be       *)
(* found due, and a held one its window clear, at any SERVE or AWAIT, and  *)
(* a park while a call rests or is held may time out. A rest past its due  *)
(* whose call waits for another key (KEY-AWAITED?) is found early, its due *)
(* moved, and stays: an early RestStep. charged, whether the               *)
(* call's charge is out on its window (RECEIPT-CHARGE): a paced send takes *)
(* it as it is dispatched, and UNCHARGE gives it back at the reply's head  *)
(* (READ-HEAD) or at the end of the transfer (SETTLE-SENSE), and MODEL's   *)
(* OWNER-END at the owner's end; charged never shows one given back at a   *)
(* dispatch fault or at SEND-HELD's halt check.                            *)
(* What the caller sees of a call's start: ecan, whether its outcome is    *)
(* E-CANCELLED; said, the answer of the last CANCEL since START; crecs,    *)
(* how many records of the start's last send ACCOUNT has run to their end  *)
(* for an E-CANCELLED call, a halt-cut call's counted when its AWAIT or    *)
(* CLOSE runs what it owes (Owed), whether its recorder runs again or only *)
(* its put, the recorder having ended before the cut; sent, whether its    *)
(* last send is recorded (RECORDS?): its request was dispatched            *)
(* (LEDGER-DISPATCHED), or the recorder ran for an earlier send of the     *)
(* start, thrown or not (LEDGER-RECORDED), so a resend that never goes out *)
(* is recorded too; hcut, whether a halt cut its recorder or journal put;  *)
(* a cut recorder may have written the record before the cut, so the       *)
(* record may be written twice, which the recorder's key takes once; tcut, *)
(* whether a halt cut its transfer (HALT-CUT), so it landed E-CANCELLED.   *)
(* What the owner knows of a started call: quiet, whether it has SERVEd    *)
(* the call, that SERVE answering false, since the call's START, its own   *)
(* last park, its last AWAIT and its last SERVE that left its call landed; *)
(* begunIn, whether a send or a rest began inside the SERVE the owner is   *)
(* in.                                                                     *)
(* thrown, whether the stop's hook threw while the call rested or was     *)
(* held (RestStop): AWAIT, making the call idle, throws the hook's code   *)
(* instead of its stored outcome. START clears it.                        *)
VARIABLES
    lc, rest, cancelled, stopped, transport, span, starts,
    opc, hints, halted, deferred, unwound,
    rec, req, left, held, ends,
    wroteFreed, wokeEnded, rule, tier, tierOut, resend, due,
    ecan, said, crecs, sent, hcut, tcut, quiet, begunIn, charged, thrown

vars == <<lc, rest, cancelled, stopped, transport, span, starts,
          opc, hints, halted, deferred, unwound,
          rec, req, left, held, ends, wroteFreed, wokeEnded, rule,
          tier, tierOut, resend, due, ecan, said, crecs, sent, hcut, tcut,
          quiet, begunIn, charged, thrown>>

Lifecycles == {"idle", "started", "landed", "closed"}
Records == {"none", "claimed", "running", "cancel", "done",
            "abandoned", "leaving", "left"}
Requests == {"none", "waiting", "chunk", "response", "failed"}
Answered == {"chunk", "response", "failed"}
Tiers == {"preferred", "resuming", "standard", "done"}
Steps == {"sending", "begun", "resting", "resuming", "held", "done"}
Rests == [step : Steps, out : BOOLEAN, timeout : BOOLEAN, rests : 0..MaxRests]
Sending == [step |-> "sending", out |-> FALSE, timeout |-> FALSE, rests |-> 0]
(* MaxRests bounds the rests of one start as MaxStarts bounds the starts: *)
(* past it every send lands outside RESENDS?'s class.                      *)
CanRest(c) == resend[c].rests < MaxRests
(* BEGIN-REST and the move to begun. *)
Rested(c) ==
    [resend EXCEPT ![c].step = "begun", ![c].rests = @ + 1]
Settled(c) ==
    [resend EXCEPT ![c].step = "done", ![c].out = FALSE]
(* A landed send is to be sent again by the tier machine (TIER-OUT? at     *)
(* preferred, its outcome E-TIER at resuming, until TIER-STANDARD's hold,  *)
(* while the resend machine sends or holds) or by a rest (REST-OUT? while  *)
(* it sends, resumes or holds: a resend or a held send landed at once, or  *)
(* a resend rejected, its move on not yet stored). A landed call resting   *)
(* came only from LAND-CANCELLED, whose E-CANCELLED outcome                *)
(* CANCEL-LOCKED's own check marks (ecan), so RESEND-NEXT? answers false   *)
(* there.                                                                  *)
TierClass(c) == tier[c] \in {"preferred", "resuming"} /\ tierOut[c]
RestClass(c) ==
    resend[c].step \in {"sending", "resuming", "held"} /\ resend[c].out
(* Who runs a call's send: START, or SERVE's or AWAIT's RECEIVE-STARTED. *)
Froms == {"start", "serve", "await"}
(* Who began it: START (new), the tier machine (tier), a rest (rest), or   *)
(* SEND-HELD, building and pacing again a held send whose window cleared   *)
(* (held), which may be held again when HoldKinds holds held.              *)
Kinds == {"new", "tier", "rest", "held"}
(* Paced is the calls PACE! turns on: only their sends may be held.        *)
(* HoldKinds bounds which of their sends may be held, by who began it      *)
(* (Kinds): any other finds its window with room. MODEL puts no cap on     *)
(* holds, nor does the spec: each SERVE that holds a send again posts the  *)
(* owner's park (ServeEndAt), which keeps one hint however many arrive     *)
(* (TaskPark.tla).                                                         *)
CanHold(c, k) == c \in Paced /\ k \in HoldKinds
Takers == {"serve", "await"}
(* What follows ACCOUNT (PutDone): receive, TIER-STEP and SENT-SENSE of a  *)
(* received send; settle, the resend machine settling a send that never    *)
(* went out, after UNBEGUN-RECORD (LAND-STOPPED, CANCEL-RECORD or          *)
(* FAULT-RECORD) or a cut resend's record, the tier machine moving from    *)
(* resuming to done first after the two TIER-STANDARD runs; sense or       *)
(* resent, the step a send that landed unsent at once goes on to.          *)
Accounts == {"receive", "settle", "sense", "resent"}
(* The owner's places. A place naming a call is a step of that call's      *)
(* send: dispatch, SEND-BEGUN's dispatch of a send of a kind; landcut, a   *)
(* cut send SEND-AGAIN began, landed by END-RUN, LAND-CUT not yet run;     *)
(* resent, a rest's resend landed at once or its begin faulted, the move   *)
(* to sending not yet stored; sense, SENT-SENSE of a send landed at once;  *)
(* publish, BEGIN-REST chosen and not yet published; begun, DUE-SENSE of   *)
(* a rest just published; cut, LAND-STOPPED or a rejected RESEND,          *)
(* E-CANCELLED stored as the outcome under the gate, past the gate and     *)
(* before UNBEGUN-RECORD; standard, TIER-STANDARD's hold, the tier machine *)
(* resuming; account, ACCOUNT of a recorded send, then the                 *)
(* step its kind names (Accounts). serve: SERVE's RECEIVE-STARTED goes on  *)
(* to receive the call's read, which a REARM or a resend's ARM answered at *)
(* once. endwait: the owner waits for the call's transfer to end           *)
(* (EndWait).                                                              *)
Moves == {"landcut", "resent", "sense", "publish", "begun", "cut",
          "standard"}
Places == {<<"free">>, <<"parked">>, <<"halting">>, <<"unwinding">>,
           <<"finally">>, <<"ended">>}
          \cup ({"await", "serve", "endwait"} \X Calls)
          \cup ({"dispatch"} \X Calls \X Froms \X Kinds)
          \cup (Moves \X Calls \X Froms)
          \cup ({"abandon", "cleanup"} \X Calls \X Takers)
          \cup ({"account"} \X Calls \X Takers \X Accounts)

(* The owner is inside a step of c's send. *)
Acting(c) ==
    opc \in ({"dispatch"} \X {c} \X Froms \X Kinds)
            \cup (Moves \X {c} \X Froms)
            \cup ({"account"} \X {c} \X Takers \X Accounts)

TypeOK ==
    /\ lc \in [Calls -> Lifecycles]
    /\ rest \in [Calls -> {"reading", "dropping"}]
    /\ cancelled \in [Calls -> BOOLEAN]
    /\ stopped \in [Calls -> BOOLEAN]
    /\ transport \in [Calls -> BOOLEAN]
    /\ span \in [Calls -> {"live", "freed"}]
    /\ starts \in [Calls -> 0..MaxStarts]
    /\ opc \in Places
    /\ hints \in 0..1
    /\ halted \in BOOLEAN
    /\ deferred \in BOOLEAN
    /\ unwound \in BOOLEAN
    /\ rec \in [Calls -> Records]
    /\ req \in [Calls -> Requests]
    /\ left \in [Calls -> 0..MaxChunks]
    /\ held \in [Calls -> BOOLEAN]
    /\ ends \in [Calls -> {"ok", "fail", "silent"}]
    /\ wroteFreed \in BOOLEAN
    /\ wokeEnded \in BOOLEAN
    /\ rule \in BOOLEAN
    /\ tier \in [Calls -> Tiers]
    /\ tierOut \in [Calls -> BOOLEAN]
    /\ resend \in [Calls -> Rests]
    /\ due \in [Calls -> BOOLEAN]
    /\ ecan \in [Calls -> BOOLEAN]
    /\ said \in [Calls -> {"none", "yes", "no"}]
    /\ crecs \in [Calls -> 0..2]
    /\ sent \in [Calls -> BOOLEAN]
    /\ hcut \in [Calls -> BOOLEAN]
    /\ tcut \in [Calls -> BOOLEAN]
    /\ quiet \in [Calls -> BOOLEAN]
    /\ begunIn \in BOOLEAN
    /\ charged \in [Calls -> BOOLEAN]
    /\ thrown \in [Calls -> BOOLEAN]

Init ==
    /\ lc = [c \in Calls |-> "idle"]
    /\ rest = [c \in Calls |-> "reading"]
    /\ cancelled = [c \in Calls |-> FALSE]
    /\ stopped = [c \in Calls |-> FALSE]
    /\ transport = [c \in Calls |-> FALSE]
    /\ span = [c \in Calls |-> "live"]
    /\ starts = [c \in Calls |-> 0]
    /\ opc = <<"free">>
    /\ hints = 0
    /\ halted = FALSE
    /\ deferred = FALSE
    /\ unwound = FALSE
    /\ rec = [c \in Calls |-> "none"]
    /\ req = [c \in Calls |-> "none"]
    /\ left = [c \in Calls |-> 0]
    /\ held = [c \in Calls |-> FALSE]
    /\ ends = [c \in Calls |-> "ok"]
    /\ wroteFreed = FALSE
    /\ wokeEnded = FALSE
    /\ rule \in BOOLEAN
    /\ tier = [c \in Calls |-> "preferred"]
    /\ tierOut = [c \in Calls |-> FALSE]
    /\ resend = [c \in Calls |-> Sending]
    /\ due = [c \in Calls |-> FALSE]
    /\ ecan = [c \in Calls |-> FALSE]
    /\ said = [c \in Calls |-> "none"]
    /\ crecs = [c \in Calls |-> 0]
    /\ sent = [c \in Calls |-> FALSE]
    /\ hcut = [c \in Calls |-> FALSE]
    /\ tcut = [c \in Calls |-> FALSE]
    /\ quiet = [c \in Calls |-> FALSE]
    /\ begunIn = FALSE
    /\ charged = [c \in Calls |-> FALSE]
    /\ thrown = [c \in Calls |-> FALSE]

seen == <<ecan, said, crecs, sent, hcut, tcut>>

-----------------------------------------------------------------------------
(* Shared steps *)

(* TASK:WAKE of the owner by the loop. The owner's park holds at most one  *)
(* hint (TaskPark.tla): a post while it holds one changes nothing, and a   *)
(* wait that takes the hint clears it. TaskPark's take and clear are one   *)
(* step here: a hint that comes between them, which the code drops, is the *)
(* same hint coming just before the take, since the owner reads its calls  *)
(* and its halt only after the clear.                                      *)
(* A WAKE's or HALT's CAS and its post are one step too: while the post is *)
(* in flight a WAIT blocks and another WAKE or HALT changes nothing, as    *)
(* after it, and the poster goes on to post (TaskPark's Spec).             *)
Wake ==
    /\ hints' = 1
    /\ wokeEnded' = (wokeEnded \/ opc = <<"ended">>)

(* CURL:CANCEL: CANCEL-MARK moves only a claimed or running record. *)
Marked(c) == IF rec[c] \in {"claimed", "running"} THEN "cancel" ELSE rec[c]

CancelMark(c) == rec' = [rec EXCEPT ![c] = Marked(c)]

(* NEXT-ARM: a done record answers at once, on the owner's task: with the  *)
(* piece it holds, copied into the span as the read is armed, else with    *)
(* its end.                                                                *)
ArmFor(c, r) ==
    IF r = "done"
    THEN IF held[c] THEN "chunk"
         ELSE IF ends[c] = "ok" THEN "response" ELSE "failed"
    ELSE "waiting"

(* What a record holds once NEXT-ARM armed its read: a done one's piece is *)
(* copied out.                                                             *)
HeldAfterArm(c, r) == held[c] /\ (ArmKeepsHeld \/ r /= "done")

(* What a receive that throws leaves of the read and the record, as        *)
(* <<request, record>>.                                                    *)
(* Before the take (the request still answered):                           *)
(*   CALL-HANDLE: E-STATE, the call holds no handle.                       *)
(*   NEXT-READY?, NEXT-TAKE: E-STATE, no owned record or no armed read.    *)
(* After a chunk's take (the request taken, none armed):                   *)
(*   CHAT-CHUNK: E-STATE, the chat holds no decoder.                       *)
(*   CHAT-CHUNK, EMBED-CHUNK: a buffer's, span's or memory's fault while   *)
(*   it copies the chunk.                                                  *)
(*   NEXT-ARM in REARM or REARM-DROP: E-STATE, no owned streamed record or *)
(*   a read still armed; E-OPERAND, a span under one byte.                 *)
(*   CURL:CANCEL in DROP-REPLY: E-STATE, no record; when it                *)
(*   marked the record, REARM-DROP's NEXT-ARM may still throw.             *)
(* An end's take releases the record and has nothing after it that throws. *)
Throws(c) ==
    {<<req[c], rec[c]>>}
    \cup (IF req[c] = "chunk" THEN {<<"none", rec[c]>>} ELSE {})
    \cup (IF req[c] = "chunk" /\ rest[c] = "reading"
          THEN {<<"none", Marked(c)>>} ELSE {})

(* UNCHARGE: the call's charge goes back to its window. *)
Uncharged(c) == charged' = [charged EXCEPT ![c] = FALSE]

(* A receive that throws, caught by SERVE and AWAIT and landed by          *)
(* LAND-FAULT: KEEP-FAULT, then SETTLE, whose SETTLE-SENSE ends the       *)
(* transfer (END-TRANSFER), frees the handle (CURL:CLEANUP) and lands the  *)
(* call (END-RUN), E-CANCELLED if a CANCEL cut it (LAND-CUT). The record   *)
(* is the caller's, so CLEANUP's OWNED-INDEX finds it and ABANDON gives it *)
(* up: a DONE one is freed at once (LEAVE-DONE, REC-RELEASE) and the call  *)
(* lands; any other is marked LEAVING and the owner waits in ABANDON       *)
(* (CleanupStep) before the call lands.                                    *)
FaultAs(c, t) ==
    /\ transport' = [transport EXCEPT ![c] = FALSE]
    /\ IF FaultKeepsCharge THEN UNCHANGED charged ELSE Uncharged(c)
    /\ IF t[2] = "done"
       THEN /\ rec' = [rec EXCEPT ![c] = "none"]
            /\ req' = [req EXCEPT ![c] = "none"]
            /\ held' = [held EXCEPT ![c] = FALSE]
            /\ lc' = [lc EXCEPT ![c] = "landed"]
            /\ ecan' = [ecan EXCEPT ![c] = cancelled[c]]
       ELSE /\ rec' = [rec EXCEPT ![c] = "leaving"]
            /\ req' = [req EXCEPT ![c] = t[1]]
            /\ UNCHANGED <<held, lc, ecan>>
    /\ UNCHANGED <<rest, tierOut, resend>>

TakeFault(c) == \E t \in Throws(c) : FaultAs(c, t)

(* NEXT-TAKE of an answered request (STREAM-RESULT-TAKE), as SERVE and     *)
(* AWAIT do it: a chunk is fed and the next read armed at once, or it      *)
(* spoils the reply (DROP: CURL:CANCEL, rest dropping, re-arm), or it ends *)
(* a chat's response at a terminal event before the transfer's end         *)
(* (the same DROP, the reply kept); an end                                 *)
(* releases the record, ends the transfer (END-TRANSFER) and lands; or the *)
(* receive throws (TakeFault). END-RUN reads the cancel: a cut call lands  *)
(* E-CANCELLED (cut, or cut-failed after a failure the send met first,     *)
(* whose line it keeps). Only an end the provider sent to a send that      *)
(* named its tier (its tier machine preferred) may land E-TIER, and only   *)
(* when the call was not cut: whether it does is chosen here, and so are   *)
(* the land machine's ending, kept in the receipt (served, rejected or     *)
(* failed; E-TIER is                                                       *)
(* failed) and whether a failed send lands a fault RESEND-WAIT! rests. A   *)
(* silent end not cut lands failed E-TIMEOUT, which neither rests nor is   *)
(* E-TIER. A served or rejected                                            *)
(* send's journal put may fail; its fault becomes the outcome, which       *)
(* REST-OUT? does not rest and TIER-OUT? does not send again (t => e =     *)
(* "failed").                                                             *)
Take(c, throws) ==
    \/ /\ req[c] = "chunk"
       /\ Uncharged(c)
       /\ \/ /\ req' = [req EXCEPT ![c] = ArmFor(c, rec[c])]
             /\ held' = [held EXCEPT ![c] = HeldAfterArm(c, rec[c])]
             /\ UNCHANGED <<rec, rest>>
          \/ /\ rest[c] = "reading"
             /\ rest' = [rest EXCEPT ![c] = "dropping"]
             /\ CancelMark(c)
             /\ req' = [req EXCEPT ![c] = ArmFor(c, rec'[c])]
             /\ held' = [held EXCEPT ![c] = HeldAfterArm(c, rec'[c])]
       /\ UNCHANGED <<lc, transport, tierOut, resend, ecan>>
    \/ /\ req[c] \in {"response", "failed"}
       /\ Uncharged(c)
       /\ rec' = [rec EXCEPT ![c] = "none"]
       /\ req' = [req EXCEPT ![c] = "none"]
       /\ transport' = [transport EXCEPT ![c] = FALSE]
       /\ lc' = [lc EXCEPT ![c] = "landed"]
       /\ ecan' = [ecan EXCEPT ![c] = cancelled[c]]
       /\ LET timeout == ends[c] = "silent" /\ ~cancelled[c] IN
          \E t \in IF \/ cancelled[c] \/ c \notin Tiered \/ timeout
                      \/ tier[c] /= "preferred"
                   THEN {FALSE} ELSE BOOLEAN,
             e \in IF cancelled[c] THEN {"cut", "cut-failed"}
                   ELSE IF timeout THEN {"failed"}
                   ELSE {"served", "rejected", "failed"} :
          \E o \in IF e = "failed" /\ CanRest(c) /\ (TimeoutRests \/ ~timeout)
                   THEN BOOLEAN ELSE {FALSE} :
             /\ t => e = "failed"
             /\ ~(t /\ o)
             /\ tierOut' = [tierOut EXCEPT ![c] = t]
             /\ resend' = [resend EXCEPT ![c].out = o,
                                          ![c].timeout = timeout]
       /\ UNCHANGED <<rest, held>>
    \/ throws /\ TakeFault(c)

(* CANCEL-LOCKED under the gate (model.f): a started call is cut. A landed *)
(* call is marked when its send, not yet sensed, is marked already         *)
(* (UNSENSED?: sending, or resuming or held for a resend or a held send    *)
(* landed at once) or is to be sent again (RESEND-NEXT?), or when its      *)
(* outcome is E-CANCELLED; any                                             *)
(* other has its mark cleared. A mark is kept until the send is sensed, so *)
(* the call lands E-CANCELLED. The mark is CANCEL's answer.                *)
CancelBody(c) ==
    IF lc[c] = "started"
    THEN /\ cancelled' = [cancelled EXCEPT ![c] = TRUE]
         /\ IF transport[c]
            THEN /\ transport' = [transport EXCEPT ![c] = FALSE]
                 /\ CancelMark(c)
            ELSE UNCHANGED <<transport, rec>>
    ELSE /\ cancelled' = [cancelled EXCEPT ![c] =
                /\ lc[c] = "landed"
                /\ \/ ecan[c]
                   \/ /\ resend[c].step \in {"sending", "resuming", "held"}
                      /\ cancelled[c]
                   \/ /\ resend[c].step \in {"sending", "held"}
                      /\ TierClass(c)
                   \/ RestClass(c)]
         /\ UNCHANGED <<transport, rec>>

(* CANCEL's answer: the mark CANCEL-LOCKED left. *)
Answer(c) == said' = [said EXCEPT ![c] = IF cancelled'[c] THEN "yes" ELSE "no"]

(* The owner's AT-EXIT cleanups: CURL's OWNER-END (curl.f), whose          *)
(* OWNER-MARK abandons every record that is not FREE, and MODEL's          *)
(* OWNER-END (model.f), which gives back every charge out. One step is     *)
(* enough, whichever runs first: no owner step this spec models runs       *)
(* between the two, and MODEL's touches nothing that CURL's or a loop step *)
(* reads or writes, so a loop step between them commutes with it.          *)
OwnerEnd ==
    /\ rec' = IF OwnerKeepsRecs THEN rec ELSE [c \in Calls |-> IF rec[c] = "none" THEN "none" ELSE "abandoned"]
    /\ charged' = IF OwnerEndKeepsCharge THEN charged ELSE [c \in Calls |-> FALSE]
    /\ opc' = <<"ended">>

(* Where the unwind starts: the rule's finally, else the cleanups. *)
Unwind == IF rule THEN <<"finally">> ELSE <<"unwinding">>

(* Where an AWAIT returns to. *)
Back ==
    IF unwound THEN Unwind ELSE IF deferred THEN <<"halting">> ELSE <<"free">>

(* TASK:HALT-DUE?, HALT-UNWIND's test: a halt whose unwind has not begun  *)
(* (TCB-HALT-PENDING? reads TCB.STOP), outside every DEFER-ENTER.         *)
Pending == halted /\ ~unwound /\ ~deferred

(* The end of SERVE's RECEIVE-STARTED (model.f) after DEFER-LEAVE,         *)
(* ACCOUNT, TIER-STEP and RESEND-STEP: 0 TASK:HALT-UNWIND starts the       *)
(* unwind on a pending halt. SERVE answers false when the call, now l,     *)
(* is still started, which the owner keeps (quiet), and then, when a send  *)
(* or a rest of it began inside this SERVE (b), posts the owner's park     *)
(* (WAKE-STARTER). h is the hints this step's waits left.                  *)
ServeEndAt(c, l, h, b) ==
    /\ quiet' = IF l = "started" THEN [quiet EXCEPT ![c] = TRUE]
                                 ELSE [d \in Calls |-> FALSE]
    /\ hints' = IF l = "started" /\ b THEN 1 ELSE h
    /\ begunIn' = FALSE
    /\ IF Pending
       THEN /\ unwound' = TRUE
            /\ opc' = Unwind
       ELSE /\ opc' = <<"free">>
            /\ UNCHANGED unwound

ServeEnd(c, l) == ServeEndAt(c, l, hints, begunIn)

(* How START, SERVE or AWAIT goes on once the call's machines have moved,  *)
(* the call now l, h and b as in ServeEndAt: START posts the owner's park  *)
(* (WAKE-STARTER), since its journal lookup may have taken another call's  *)
(* hint, and returns; SERVE's arm ends (ServeEnd); AWAIT's starts the      *)
(* unwind on a pending halt, else receives a started call again or makes a *)
(* landed one idle and returns.                                            *)
TailAt(c, f, l, h, b) ==
    IF f = "await" /\ ~Pending /\ l = "landed"
    THEN /\ lc' = [lc EXCEPT ![c] = IF ThrowLeavesLanded /\ thrown[c] THEN "landed" ELSE "idle"]
         /\ opc' = Back
         /\ hints' = h
         /\ UNCHANGED <<unwound, quiet, begunIn>>
    ELSE /\ lc' = [lc EXCEPT ![c] = l]
         /\ IF f = "start"
            THEN /\ opc' = <<"free">>
                 /\ hints' = IF StartNoPost THEN h ELSE 1
                 /\ UNCHANGED <<unwound, quiet, begunIn>>
            ELSE IF f = "serve"
                 THEN ServeEndAt(c, l, h, b)
            ELSE IF Pending
                 THEN /\ unwound' = TRUE
                      /\ opc' = Unwind
                      /\ hints' = h
                      /\ UNCHANGED <<quiet, begunIn>>
                 ELSE /\ opc' = <<"await", c>>
                      /\ hints' = h
                      /\ UNCHANGED <<unwound, quiet, begunIn>>

Tail(c, f, l) == TailAt(c, f, l, hints, begunIn)

(* NEXT-TAKE's TASK:PAUSE after ABANDON runs inside RECEIVE-STARTED's      *)
(* DEFER-ENTER, so it only yields: the take answers failed CURLE_ABORTED,  *)
(* TAKE-WAIT or DISCARD-WAIT answers done and the receive lands the call;  *)
(* SERVE goes on to ACCOUNT, AWAIT to its DEFER-LEAVE (AwaitStep). A      *)
(* reply being read (rest reading) is taken by TAKE-WAIT or TAKE-HEAD-WAIT *)
(* whose FAILURE-TAKEN finds the halt pending and the code CURLE_ABORTED:  *)
(* HALT-CUT marks the call cancelled as CANCEL-LOCKED does, its transport  *)
(* none, in one hold of the gate, and END-RUN lands it E-CANCELLED (tcut). *)
(* A reply being dropped, spoiled or a chat's whose stream had ended, is   *)
(* drained by DISCARD-WAIT, which keeps the ending its take kept: the call *)
(* lands E-CANCELLED only when a CANCEL cut it, else with that outcome,    *)
(* which REST-OUT? may rest.                                               *)
PauseAfter(c, f) ==
    /\ LET cut == rest[c] = "reading" IN
          /\ cancelled' = [cancelled EXCEPT ![c] = @ \/ cut]
          /\ tcut' = IF PauseNoCut THEN tcut ELSE [tcut EXCEPT ![c] = @ \/ cut]
    /\ lc' = [lc EXCEPT ![c] = "landed"]
    /\ Uncharged(c)
    /\ ecan' = [ecan EXCEPT ![c] = cancelled'[c]]
    /\ transport' = [transport EXCEPT ![c] = FALSE]
    /\ \E o \in IF ~cancelled'[c] /\ CanRest(c) THEN BOOLEAN ELSE {FALSE} :
          resend' = [resend EXCEPT ![c].out = o]
    /\ opc' = IF f = "serve" THEN <<"account", c, "serve", "receive">>
               ELSE <<"await", c>>
    /\ UNCHANGED <<unwound, quiet>>

(* NEXT-TAKE's ABANDON on a pending halt, for SERVE or AWAIT (f), of a     *)
(* record not done (a done one's answers NEXT-TAKE takes first): marked    *)
(* leaving, the call lands after the owner's wait (AbandonStep). The spec  *)
(* takes NEXT-TAKE's read of the record and ABANDON as one step: a loop    *)
(* finish between the two has ABANDON free the record at once (LEAVE-DONE) *)
(* and land the call as AbandonStep does, the halt coming just before the  *)
(* end.                                                                    *)
HaltAbandon(c, f) ==
    /\ rec' = [rec EXCEPT ![c] = "leaving"]
    /\ opc' = <<"abandon", c, f>>
    /\ UNCHANGED <<lc, cancelled, transport, unwound, req, held, ecan,
                   resend, quiet, charged, tcut>>

(* UNBEGUN-RECORD of a send a stop or CANCEL kept from being sent again,   *)
(* its outcome E-CANCELLED already, stored by the gate hold that decided   *)
(* so, or the record of a resend a CANCEL cut before it went out (LandCut): *)
(* ACCOUNT runs the cancelled record of a recorded send, the resend        *)
(* machine keeping its state until it returns. Unrecorded, ACCOUNT records *)
(* nothing and does not wait, and the machine moves to done. h is the      *)
(* hints this step's waits left.                                           *)
CancelLandAt(c, f, h) ==
    /\ IF sent[c]
       THEN /\ opc' = <<"account", c, f, "settle">>
            /\ hints' = h
            /\ UNCHANGED <<lc, unwound, resend, quiet, begunIn>>
       ELSE /\ resend' = Settled(c)
            /\ TailAt(c, f, "landed", h, begunIn)

CancelLand(c, f) == CancelLandAt(c, f, hints)

-----------------------------------------------------------------------------
(* The owner *)

Free == opc = <<"free">> /\ ~halted

(* START: START-LEDGER sets the tier and resend machines to preferred and  *)
(* sending and clears the ledger, then BEGIN-CALL under the gate (a        *)
(* stopped call is E-CANCELLED) and SEND-BEGUN, then posts the owner's     *)
(* park (Tail). The owner has not SERVEd the new call.                     *)
Start(c) ==
    /\ Free
    /\ lc[c] \in IF StartClosed THEN {"idle", "closed"} ELSE {"idle"}
    /\ starts[c] < MaxStarts
    /\ ~stopped[c]
    /\ lc' = [lc EXCEPT ![c] = "started"]
    /\ cancelled' = [cancelled EXCEPT ![c] = FALSE]
    /\ starts' = [starts EXCEPT ![c] = @ + 1]
    /\ tier' = [tier EXCEPT ![c] = "preferred"]
    /\ tierOut' = [tierOut EXCEPT ![c] = FALSE]
    /\ resend' = [resend EXCEPT ![c] = Sending]
    /\ ecan' = [ecan EXCEPT ![c] = FALSE]
    /\ said' = [said EXCEPT ![c] = "none"]
    /\ crecs' = [crecs EXCEPT ![c] = 0]
    /\ sent' = [sent EXCEPT ![c] = FALSE]
    /\ hcut' = [hcut EXCEPT ![c] = FALSE]
    /\ tcut' = [tcut EXCEPT ![c] = FALSE]
    /\ quiet' = [quiet EXCEPT ![c] = FALSE]
    /\ opc' = <<"dispatch", c, "start", "new">>
    /\ UNCHANGED <<rest, stopped, transport, span, hints, halted, deferred,
                   unwound, rec, req, left, held, ends, wroteFreed, wokeEnded,
                   rule, due, begunIn, charged>>

(* START-LOCKED's claim of a transfer, which DISPATCHED marks sent: its    *)
(* reply's end and length are chosen here; then POST's ARM. The loop may   *)
(* run the whole transfer between the two, an end with nothing held, so    *)
(* the record ARM finds is chosen here too: claimed, and the read waits,   *)
(* or done, and ArmFor answers it at once. The spec leaves out the wake    *)
(* that end's SETTLE posted: a hint more only returns a park at once.      *)
Claim(c) ==
    /\ transport' = [transport EXCEPT ![c] = TRUE]
    /\ rest' = [rest EXCEPT ![c] = "reading"]
    /\ held' = [held EXCEPT ![c] = FALSE]
    /\ sent' = [sent EXCEPT ![c] = TRUE]
    /\ \E e \in IF c \in Silent THEN {"ok", "fail", "silent"} ELSE {"ok", "fail"},
          n \in 0..MaxChunks, r \in {"claimed", "done"} :
          /\ r = "done" => n = 0
          /\ ends' = [ends EXCEPT ![c] = e]
          /\ left' = [left EXCEPT ![c] = n]
          /\ rec' = [rec EXCEPT ![c] = r]
          /\ req' = [req EXCEPT ![c] = ArmFor(c, r)']

(* How a send goes on once its transfer is claimed and its read armed: as  *)
(* Tail goes on, the call started, but a SERVE whose RESEND-STEP or        *)
(* TIER-STEP sent it, and whose arm ArmFor answered at once, receives it   *)
(* in that SERVE (RECEIVE-STARTED's loop while READ-ANSWERED?), as Serve   *)
(* does; h and b as in ServeEndAt.                                         *)
SentOn(c, f, h, b) ==
    IF f = "serve" /\ req'[c] \in Answered
    THEN /\ lc' = [lc EXCEPT ![c] = "started"]
         /\ opc' = <<"serve", c>>
         /\ hints' = h
         /\ begunIn' = b
         /\ UNCHANGED <<unwound, quiet>>
    ELSE TailAt(c, f, "started", h, b)

(* SEND-BEGUN's SEND-MACHINE, to END-RUN under the gate, or SEND-HELD's    *)
(* from sending, which neither looks a held send up again nor paces it. A  *)
(* send its journal lookup missed may be held (PACE-SENSE short: the call  *)
(* paced and its window short), whether or not a cancel came: it stays     *)
(* started with no transfer and its due published, and the resend machine  *)
(* stores held once SEND-BEGUN returns (SENT-SENSE), where HOLD-SENSE      *)
(* reads the cancel. A cancel or a stop since the send began, a stop       *)
(* marked a cancel as END-RUN marks it, lands the call E-CANCELLED with no *)
(* transfer: START-LOCKED's E-CANCELLED, a journal hit, or a failure the   *)
(* send met before it (cut-unsent), whose line it keeps; nothing was       *)
(* dispatched, so ACCOUNT runs its cancelled record only when the send is  *)
(* recorded (sent), a resend after a recorded send, and SENT-SENSE settles *)
(* it. For a send SEND-AGAIN or SEND-HELD began, END-RUN lands it here,    *)
(* never out, since a cut ending does not rest (ENDING-RESTS?), and        *)
(* LAND-CUT stores E-CANCELLED in a later step (LandCut), the resend       *)
(* machine still resuming or held. Else a transfer is claimed; or the send *)
(* lands at once with nothing dispatched, its ending chosen here: a        *)
(* journal hit (replayed or replay-failed), never recorded, or unsent      *)
(* after a failed journal lookup or a dispatch fault, recorded by ACCOUNT  *)
(* when sent; key, whether its key read failed (KEY-FAILED?). It is out    *)
(* only when unsent after its key read failed in RESENDS?'s class          *)
(* (REST-OUT?: a SECRET code rests only from the key read). A rest's or a  *)
(* held send's move to sending is stored once SEND-AGAIN or SEND-HELD      *)
(* returns: at once with a transfer out, else at resent. LOOK-UP's journal *)
(* lookup may wait, which takes none or all of the owner's hints (h), and  *)
(* a send begun in a SERVE is kept for its end (begunIn). A paced send     *)
(* that claims a transfer has its charge out (charged): PACE-SENSE's, a    *)
(* held send's taken again as SEND-HELD paces it again; one that lands     *)
(* here gives back any charge in this step. A send's tier is its tier      *)
(* machine's alone: no step here changes it.                               *)
Dispatch(c) ==
    \E f \in Froms, k \in Kinds, h \in {hints, 0} :
        LET b == begunIn \/ f = "serve" IN
        /\ opc = <<"dispatch", c, f, k>>
        /\ k = "held" => h = hints
        /\ \/ /\ CanHold(c, k)
              /\ resend' = [resend EXCEPT ![c].step = "held", ![c].out = FALSE]
              /\ due' = [due EXCEPT ![c] = TRUE]
              /\ TailAt(c, f, "started", h, b)
              /\ UNCHANGED <<rest, cancelled, transport, rec, req, left, held,
                             ends, sent, ecan, charged, tier>>
           \/ /\ UNCHANGED due
              /\ IF (cancelled[c] \/ stopped[c]) /\ k \in {"rest", "held"}
                 THEN /\ cancelled' = [cancelled EXCEPT ![c] = TRUE]
                      /\ lc' = [lc EXCEPT ![c] = "landed"]
                      /\ resend' = [resend EXCEPT ![c].out = FALSE]
                      /\ opc' = <<"landcut", c, f>>
                      /\ hints' = h
                      /\ begunIn' = b
                      /\ UNCHANGED <<rest, transport, rec, req, left, held,
                                     ends, sent, ecan, unwound, quiet,
                                     charged, tier>>
                 ELSE IF cancelled[c] \/ (stopped[c] /\ ~DispatchIgnoresStop)
                 THEN /\ cancelled' = [cancelled EXCEPT ![c] = TRUE]
                      /\ ecan' = [ecan EXCEPT ![c] = TRUE]
                      /\ IF sent[c]
                         THEN /\ lc' = [lc EXCEPT ![c] = "landed"]
                              /\ opc' = <<"account", c, f, "settle">>
                              /\ hints' = h
                              /\ begunIn' = b
                              /\ UNCHANGED <<unwound, resend, quiet>>
                         ELSE /\ resend' = Settled(c)
                              /\ TailAt(c, f, "landed", h, b)
                      /\ UNCHANGED <<rest, transport, rec, req, left, held,
                                     ends, sent, charged, tier>>
                 ELSE \/ /\ Claim(c)
                         /\ resend' = [resend EXCEPT ![c].step = "sending",
                                                      ![c].out = FALSE,
                                                      ![c].timeout = FALSE]
                         /\ charged' = [charged EXCEPT ![c] = c \in Paced]
                         /\ SentOn(c, f, h, b)
                         /\ UNCHANGED <<cancelled, ecan, tier>>
                      \/ \E e \in IF k = "held" THEN {"unsent"}
                                 ELSE {"replayed", "replay-failed", "unsent"},
                            key \in BOOLEAN :
                         \E o \in IF e = "unsent" /\ key /\ CanRest(c)
                                  THEN BOOLEAN ELSE {FALSE} :
                            /\ lc' = [lc EXCEPT ![c] = "landed"]
                            /\ resend' = [resend EXCEPT ![c].out = o]
                            /\ LET m == IF k \in {"rest", "held"}
                                        THEN "resent" ELSE "sense"
                               IN opc' = IF e = "unsent" /\ sent[c]
                                         THEN <<"account", c, f, m>>
                                         ELSE <<m, c, f>>
                            /\ hints' = h
                            /\ begunIn' = b
                            /\ UNCHANGED <<rest, cancelled, transport, rec,
                                           req, left, held, ends, sent, ecan,
                                           unwound, quiet, charged, tier>>
        /\ UNCHANGED <<stopped, span, starts, halted, deferred,
                       wroteFreed, wokeEnded, rule, tierOut, said,
                       crecs, hcut, tcut>>

(* LAND-CUT of a send SEND-AGAIN began, out of the gate, its cancelled     *)
(* record when it is recorded (CancelLand), then SEND-AGAIN's return,      *)
(* RESEND-MOVE and SENT-SENSE, which settles a send E-CANCELLED already.   *)
LandCut(c) ==
    \E f \in Froms :
        /\ opc = <<"landcut", c, f>>
        /\ ecan' = [ecan EXCEPT ![c] = TRUE]
        /\ CancelLand(c, f)
        /\ UNCHANGED <<rest, cancelled, stopped, transport, span, starts,
                       halted, deferred, rec, req, left, held, ends,
                       wroteFreed, wokeEnded, rule, tier, tierOut, due, said,
                       crecs, sent, hcut, tcut, charged>>

(* SEND-AGAIN has returned, or the begin faulted and FAULT-RECORD did:     *)
(* RESEND-MOVE stores sending.                                             *)
Resent(c) ==
    \E f \in Froms :
        /\ opc = <<"resent", c, f>>
        /\ resend' = [resend EXCEPT ![c].step = "sending"]
        /\ opc' = <<"sense", c, f>>
        /\ UNCHANGED <<lc, rest, cancelled, stopped, transport, span, starts,
                       hints, halted, deferred, unwound, rec, req, left, held,
                       ends, wroteFreed, wokeEnded, rule, tier, tierOut, due,
                       seen, quiet, begunIn, charged>>

(* RESEND-STEP's SENT-SENSE of a send that landed at once, under the gate: *)
(* a send a CANCEL marked (CANCEL-KEPT?), or one in REST-OUT?'s class of a *)
(* stopped call, lands E-CANCELLED (LAND-CANCELLED); any other one in the  *)
(* class rests (BEGIN-REST, Publish); any other is settled, its line       *)
(* written (REPORT-SENT).                                                  *)
Sense(c) ==
    \E f \in Froms :
        /\ opc = <<"sense", c, f>>
        /\ IF (cancelled[c] /\ ~ecan[c]) \/ (resend[c].out /\ stopped[c])
           THEN /\ ecan' = [ecan EXCEPT ![c] = TRUE]
                /\ CancelLand(c, f)
           ELSE IF resend[c].out
                THEN /\ opc' = <<"publish", c, f>>
                     /\ UNCHANGED <<lc, unwound, resend, ecan, quiet, hints,
                                    begunIn>>
                ELSE /\ resend' = Settled(c)
                     /\ Tail(c, f, "landed")
                     /\ UNCHANGED ecan
        /\ UNCHANGED <<rest, cancelled, stopped, transport, span, starts,
                       halted, deferred, rec, req, left, held, ends,
                       wroteFreed, wokeEnded, rule, tier, tierOut, due, said,
                       crecs, sent, hcut, tcut, charged>>

(* BEGIN-REST under the gate: the line naming the wait, then the call      *)
(* started again with no transfer and its due time set; the move to begun  *)
(* is stored once it returns.                                              *)
Publish(c) ==
    \E f \in Froms :
        /\ opc = <<"publish", c, f>>
        /\ lc' = [lc EXCEPT ![c] = "started"]
        /\ due' = [due EXCEPT ![c] = TRUE]
        /\ resend' = Rested(c)
        /\ opc' = <<"begun", c, f>>
        /\ begunIn' = (begunIn \/ f = "serve")
        /\ UNCHANGED <<rest, cancelled, stopped, transport, span, starts,
                       hints, halted, deferred, unwound, rec, req, left, held,
                       ends, wroteFreed, wokeEnded, rule, tier, tierOut, seen,
                       quiet, charged>>

(* DUE-SENSE of a rest just begun, in the same RESEND-STEP: a stop or      *)
(* CANCEL since the send was sensed lands the call (LAND-CANCELLED:        *)
(* REST-END-LOCKED and the outcome E-CANCELLED under the gate, then Cut);  *)
(* else the call rests, early or due, until the next SERVE or AWAIT step.  *)
BegunSense(c) ==
    \E f \in Froms :
        /\ opc = <<"begun", c, f>>
        /\ IF cancelled[c] \/ stopped[c]
           THEN /\ lc' = [lc EXCEPT ![c] = "landed"]
                /\ due' = [due EXCEPT ![c] = FALSE]
                /\ ecan' = [ecan EXCEPT ![c] = TRUE]
                /\ opc' = <<"cut", c, f>>
                /\ UNCHANGED <<resend, unwound, quiet, hints, begunIn>>
           ELSE /\ resend' = [resend EXCEPT ![c].step = "resting"]
                /\ Tail(c, f, "started")
                /\ UNCHANGED <<due, ecan>>
        /\ UNCHANGED <<rest, cancelled, stopped, transport, span, starts,
                       halted, deferred, rec, req, left, held, ends,
                       wroteFreed, wokeEnded, rule, tier, tierOut, said, crecs,
                       sent, hcut, tcut, charged>>

(* UNBEGUN-RECORD after REST-END-LOCKED, out of the gate: LAND-STOPPED's   *)
(* of a rest or a hold, or CANCEL-RECORD's of the resuming row when        *)
(* RESEND's RESUME-LOCKED rejected the begin. The hold that ended the rest *)
(* or the hold stored the outcome.                                         *)
Cut(c) ==
    \E f \in Froms :
        /\ opc = <<"cut", c, f>>
        /\ CancelLand(c, f)
        /\ UNCHANGED <<rest, cancelled, stopped, transport, span, starts,
                       halted, deferred, rec, req, left, held, ends,
                       wroteFreed, wokeEnded, rule, tier, tierOut, due, ecan,
                       said, crecs, sent, hcut, tcut, charged>>

(* SERVE's started arm (RECEIVE-STARTED) as one step: the receive only     *)
(* polls, deferred; a take that throws may wait in CLEANUP's ABANDON; then *)
(* DEFER-LEAVE, and a landed call's ACCOUNT, TIER-STEP and RESEND-STEP     *)
(* before HALT-UNWIND. A halted owner's poll of an answered read of a      *)
(* record not done may throw before the halt check (FaultAs), else gives   *)
(* the record up before NEXT-TAKE takes it, waiting in ABANDON while the   *)
(* loop holds it (HaltAbandon), and the call lands; a done record's        *)
(* answered read is taken, halted or not, and each read after it is        *)
(* answered as NEXT-ARM arms it (ArmFor), so the call lands and its        *)
(* ACCOUNT runs, a wait in its recorder or put serving the halt (PutCut),  *)
(* else HALT-UNWIND after it. A poll of a read                             *)
(* with nothing leaves the call started: SERVE answers false, or a halted  *)
(* owner unwinds. A read a REARM answered at once, the record done, is     *)
(* received in the same SERVE (opc serve), as RECEIVE-READY's machine      *)
(* reads until TAKE answers none: SERVE answers false only with the call   *)
(* resting or its read waiting.                                            *)
(* REQUIRE-STARTER passes: the one owner starts every call.                *)
(* OWNED-INDEX's rejection of a left owner's record never fires: no TCB is *)
(* reused.                                                                 *)
Serve(c, throws) ==
    /\ opc \in {<<"free">>, <<"serve", c>>}
    /\ lc[c] = "started"
    /\ \/ /\ \/ /\ req[c] \in Answered
                /\ IF halted /\ ~unwound /\ rec[c] /= "done"
                      THEN throws /\ FaultAs(c, <<req[c], rec[c]>>)
                      ELSE Take(c, throws)
             \/ /\ req[c] = "waiting"
                /\ UNCHANGED <<lc, rest, transport, rec, req, held, tierOut,
                               resend, ecan, charged>>
          /\ IF rec'[c] = "leaving"
             THEN /\ opc' = <<"cleanup", c, "serve">>
                  /\ UNCHANGED <<unwound, quiet, hints, begunIn>>
             ELSE IF lc'[c] = "landed"
                  THEN /\ opc' = <<"account", c, "serve", "receive">>
                       /\ UNCHANGED <<unwound, quiet, hints, begunIn>>
             ELSE IF req'[c] \in Answered
                  THEN /\ opc' = <<"serve", c>>
                       /\ UNCHANGED <<unwound, quiet, hints, begunIn>>
                  ELSE ServeEnd(c, "started")
          /\ UNCHANGED <<cancelled, tcut>>
       \/ /\ halted /\ ~unwound
          /\ rec[c] /= "done"
          /\ req[c] \in Answered
          /\ HaltAbandon(c, "serve")
          /\ UNCHANGED <<rest, hints, tierOut, begunIn>>
    /\ UNCHANGED <<stopped, span, starts, halted, deferred, left, ends,
                   wroteFreed, wokeEnded, rule, tier, due, said, crecs, sent,
                   hcut>>

(* The caller rule's park, straight after a round in which every SERVE     *)
(* answered false: the owner parks on what it knows, not on a read's       *)
(* state. It has SERVEd every started call since its last park, each       *)
(* answering false (quiet), so each rests, is held or has its read         *)
(* waiting, whose answer the loop hints (Deliver, CancelRun); a wait       *)
(* inside START or SERVE that took such a hint was followed by a post      *)
(* (Tail, ServeEndAt). No resting or held one is stopped or cancelled,     *)
(* which that round's SERVE would have landed. A stop or CANCEL after the  *)
(* round posts the park (RestWake), which then returns at once, so parking *)
(* only before it loses no ending.                                         *)
RestWaits(c) ==
    due[c] => ~cancelled[c] /\ ~stopped[c]

WaitAny ==
    /\ Free
    /\ \E c \in Calls : lc[c] = "started"
    /\ \A c \in Calls : lc[c] = "started" => quiet[c] /\ RestWaits(c)
    /\ opc' = <<"parked">>
    /\ UNCHANGED <<lc, rest, cancelled, stopped, transport, span, starts,
                   hints, halted, deferred, unwound, rec, req, left, held,
                   ends, wroteFreed, wokeEnded, rule, tier, tierOut, resend,
                   due, seen, quiet, begunIn, charged>>

(* TASK:WAIT returns by taking one hint, whoever posted it. With a call    *)
(* resting or held, the caller rule parks no longer than its RESEND-DUE: a *)
(* timed park (TASK:WAIT-MS) may also return with no hint. The owner has   *)
(* SERVEd no call since.                                                   *)
Resume ==
    /\ opc = <<"parked">>
    /\ \/ /\ hints > 0
          /\ hints' = hints - 1
       \/ /\ \E c \in Calls : due[c]
          /\ UNCHANGED hints
    /\ opc' = <<"free">>
    /\ quiet' = [c \in Calls |-> FALSE]
    /\ UNCHANGED <<lc, rest, cancelled, stopped, transport, span, starts,
                   halted, deferred, unwound, rec, req, left, held, ends,
                   wroteFreed, wokeEnded, rule, tier, tierOut, resend, due,
                   seen, begunIn, charged>>

(* The owner waits for a started call's transfer to end before it lands    *)
(* the call, as src/lib/net/model-test.f's DURATION-AT-END does with       *)
(* begin h CURL:ENDED? 0= while TASK:WAIT repeat on the call's transport:  *)
(* CURL:ENDED? answers whether the record is done, and never waits or      *)
(* takes. No read of the call waits and the body left fits in the hold,    *)
(* so the end comes with no read. On a done record the loop never waits.   *)
EndWait(c) ==
    /\ Free
    /\ EndWaits
    /\ lc[c] = "started"
    /\ rec[c] = "running"
    /\ req[c] /= "waiting"
    /\ (left[c] = 0 /\ ~held[c]) \/ ends[c] /= "ok"
    /\ opc' = <<"endwait", c>>
    /\ UNCHANGED <<lc, rest, cancelled, stopped, transport, span, starts,
                   hints, halted, deferred, unwound, rec, req, left, held,
                   ends, wroteFreed, wokeEnded, rule, tier, tierOut, resend,
                   due, seen, quiet, begunIn, charged>>

(* One turn of that loop: TASK:WAIT takes one hint, then CURL:ENDED?.      *)
(* The owner has SERVEd no call since.                                     *)
EndWaitStep(c) ==
    /\ opc = <<"endwait", c>>
    /\ hints > 0
    /\ hints' = hints - 1
    /\ opc' = IF rec[c] = "done" THEN <<"free">> ELSE opc
    /\ quiet' = [d \in Calls |-> FALSE]
    /\ UNCHANGED <<lc, rest, cancelled, stopped, transport, span, starts,
                   halted, deferred, unwound, rec, req, left, held, ends,
                   wroteFreed, wokeEnded, rule, tier, tierOut, resend, due,
                   seen, begunIn, charged>>

(* A landed call whose recorder or journal put a halt cut (PutCut) owes    *)
(* them until its AWAIT or CLOSE runs them.                                *)
Owed(c) == hcut[c] /\ lc[c] = "landed"

(* AWAIT's or CLOSE's ACCOUNT-OWED: the recorder or journal put a halt cut *)
(* runs again inside DEFER-ENTER, where no halt is served, to its end, on  *)
(* the task that calls AWAIT or CLOSE. The call's one record (crecs) is    *)
(* counted there, whether the recorder runs again or only the put, whose   *)
(* recorder ended before the cut. A call that owes nothing runs nothing.   *)
OwedRecord(c) ==
    crecs' = [crecs EXCEPT ![c] = IF Owed(c) THEN @ + 1 ELSE @]

(* The owner's ACCOUNT-OWED, whose waits take none or all of its hints, as *)
(* PutDone's do.                                                           *)
RunOwed(c) ==
    /\ OwedRecord(c)
    /\ hints' \in IF Owed(c) THEN {hints, 0} ELSE {hints}

(* AWAIT: a landed call runs what it owes (RunOwed) and goes idle; a      *)
(* started one enters RECEIVE-STARTED.                                     *)
(* REQUIRE-STARTER passes: the one owner starts every call.                *)
(* OWNED-INDEX's rejection of a left owner's record never fires: no TCB is   *)
(* reused.                                                                 *)
Await(c) ==
    /\ Free
    /\ \/ /\ lc[c] = "landed"
          /\ RunOwed(c)
          /\ lc' = [lc EXCEPT ![c] = "idle"]
          /\ UNCHANGED opc
       \/ /\ lc[c] = "started"
          /\ opc' = <<"await", c>>
          /\ UNCHANGED <<lc, crecs, hints>>
    /\ quiet' = [d \in Calls |-> FALSE]
    /\ UNCHANGED <<rest, cancelled, stopped, transport, span, starts,
                   halted, deferred, unwound, rec, req, left, held, ends,
                   wroteFreed, wokeEnded, rule, tier, tierOut, resend, due,
                   ecan, said, sent, hcut, tcut, begunIn, charged>>

(* AWAIT's started arm, deferred, as NEXT-TAKE's loop runs it: a halt      *)
(* whose unwind has not begun (TASK:HALT-PENDING?) gives a record not done *)
(* up (HaltAbandon) before an answered read is taken, though the receive   *)
(* may throw before that check (FaultAs); a done record's answered read is *)
(* taken, halted or not, so its call lands before the halt is served; else *)
(* an answered read is taken; else TASK:WAIT takes a hint, the halt's post *)
(* among them. In the unwind it waits as an unhalted owner does. Once the  *)
(* call lands, DEFER-LEAVE, then ACCOUNT, TIER-STEP and RESEND-STEP        *)
(* (PutDone).                                                              *)
AwaitStep(c, throws) ==
    /\ opc = <<"await", c>>
    /\ \/ /\ lc[c] = "landed"
          /\ opc' = <<"account", c, "await", "receive">>
          /\ UNCHANGED <<lc, rest, transport, hints, unwound, rec, req,
                         held, tierOut, resend, ecan, quiet, charged,
                         cancelled, tcut>>
       \/ /\ lc[c] = "started"
          /\ req[c] \in Answered
          /\ IF halted /\ ~unwound /\ rec[c] /= "done"
                THEN throws /\ FaultAs(c, <<req[c], rec[c]>>)
                ELSE Take(c, throws)
          /\ opc' = IF rec'[c] = "leaving" THEN <<"cleanup", c, "await">> ELSE opc
          /\ UNCHANGED <<hints, unwound, quiet, cancelled, tcut>>
       \/ /\ lc[c] = "started"
          /\ req[c] = "waiting"
          /\ hints > 0
          /\ hints' = hints - 1
          /\ UNCHANGED <<lc, rest, transport, opc, unwound, rec, req, held,
                         tierOut, resend, ecan, quiet, charged,
                         cancelled, tcut>>
       \/ /\ lc[c] = "started"
          /\ halted /\ ~unwound
          /\ rec[c] /= "done"
          /\ req[c] \in {"waiting"} \cup Answered
          /\ HaltAbandon(c, "await")
          /\ UNCHANGED <<rest, hints, tierOut>>
    /\ UNCHANGED <<stopped, span, starts, halted, deferred, left, ends,
                   wroteFreed, wokeEnded, rule, tier, due, said, crecs, sent,
                   hcut, begunIn>>

(* NEXT-TAKE's ask before its park (CURL:STOP-ASK, CurlStop.tla), on the  *)
(* main thread of a program that set PROCESS:STOP-FD: a stop heard runs   *)
(* PROCESS:STOP, whose throw NEXT-TAKE rethrows once it has given the     *)
(* record up, and the receive lands the call as any take's fault does     *)
(* (FaultAs), the request still waiting: the owner's wait for the loop to *)
(* leave the record, in NEXT-TAKE's ABANDON before the rethrow here, is   *)
(* CleanupStep's, and CLEANUP then finds the record given up. A halt      *)
(* never reaches the main thread, so no halt is pending. Not fair: a stop *)
(* need never come. The hook's code is never one a caller retries         *)
(* (PROCESS:STOP's doc), so it is outside RESENDS?'s class: FaultAs       *)
(* leaves resend.out as Dispatch set it, and the call never rests after   *)
(* it. AWAIT throws the stored outcome, the hook's code unless a CANCEL   *)
(* cut the call. The ask comes before NEXT-TAKE or AWAIT looks at the     *)
(* request, so a stop can also throw the hook's code with the request     *)
(* already answered, in AWAIT and in SERVE (through TAKE, DISCARD or      *)
(* TAKE-HEAD's wait into NEXT-TAKE, model.f): those are TakeFault's       *)
(* <<req, rec>> states, which Take already reaches, and this step takes   *)
(* only the waiting request.                                              *)
AwaitStop(c) ==
    /\ opc = <<"await", c>>
    /\ lc[c] = "started"
    /\ req[c] = "waiting"
    /\ ~halted
    /\ FaultAs(c, <<"waiting", rec[c]>>)
    /\ opc' = IF rec'[c] = "leaving" THEN <<"cleanup", c, "await">> ELSE opc
    /\ UNCHANGED <<cancelled, stopped, span, starts, halted, deferred, left,
                   ends, wroteFreed, wokeEnded, rule, tier, due, said, crecs,
                   sent, hcut, tcut, begunIn, hints, unwound, quiet>>

(* ABANDON's wait: the span is the owner's again only once the loop has   *)
(* let go (LEFT); the owner frees the record itself.                       *)
AbandonStep(c) ==
    \E f \in Takers :
        /\ opc = <<"abandon", c, f>>
        /\ \/ /\ rec[c] = "left"
              /\ rec' = [rec EXCEPT ![c] = "none"]
              /\ req' = [req EXCEPT ![c] = "none"]
              /\ held' = [held EXCEPT ![c] = FALSE]
              /\ PauseAfter(c, f)
              /\ UNCHANGED hints
           \/ /\ rec[c] /= "left"
              /\ hints > 0
              /\ hints' = hints - 1
              /\ UNCHANGED <<lc, transport, opc, unwound, rec, req, held,
                             ecan, resend, quiet, charged, cancelled,
                             tcut>>
        /\ UNCHANGED <<rest, stopped, span, starts, halted, deferred, left,
                       ends, wroteFreed, wokeEnded, rule, tier, tierOut, due,
                       said, crecs, sent, hcut, begunIn>>

(* CLEANUP's ABANDON in LAND-FAULT's SETTLE-SENSE: the same wait; once the *)
(* owner has freed the record, END-RUN lands the call, then ACCOUNT runs.  *)
CleanupStep(c) ==
    \E f \in Takers :
        /\ opc = <<"cleanup", c, f>>
        /\ \/ /\ rec[c] = "left"
              /\ rec' = [rec EXCEPT ![c] = "none"]
              /\ req' = [req EXCEPT ![c] = "none"]
              /\ held' = [held EXCEPT ![c] = FALSE]
              /\ lc' = IF CleanupKeepsLc THEN lc ELSE [lc EXCEPT ![c] = "landed"]
              /\ ecan' = [ecan EXCEPT ![c] = cancelled[c]]
              /\ opc' = <<"account", c, f, "receive">>
              /\ UNCHANGED <<hints, unwound>>
           \/ /\ rec[c] /= "left"
              /\ hints > 0
              /\ hints' = hints - 1
              /\ UNCHANGED <<lc, opc, unwound, rec, req, held, ecan>>
        /\ UNCHANGED <<rest, cancelled, stopped, transport, span, starts,
                       halted, deferred, left, ends, wroteFreed, wokeEnded,
                       rule, tier, tierOut, resend, due, said, crecs, sent,
                       hcut, tcut, quiet, begunIn, charged>>

(* ACCOUNT (model.f), run after RECEIVE-STARTED's DEFER-LEAVE, by the land *)
(* machine of a send that landed unsent at once, or by UNBEGUN-RECORD      *)
(* (LAND-STOPPED, CANCEL-RECORD or FAULT-RECORD): the recorder and journal *)
(* put, which may wait, taking none or all of the owner's hints (h), end;  *)
(* a cancelled record is one of an E-CANCELLED call whose last send is     *)
(* recorded (sent). Then the machine whose action ran it moves on.         *)
(* After settle's record the tier machine, when resuming, and the resend  *)
(* machine move to done; after sense's                                     *)
(* or resent's, the step it names, as Dispatch would have gone on, a       *)
(* recorder's fault taking the send out of REST-OUT?'s class.              *)
(* After a receive, the recorder may fail, which takes the send out of     *)
(* TIER-OUT?'s and REST-OUT?'s class, then TIER-STEP: from preferred, a    *)
(* send that ended E-TIER, with no halt of the owner due there             *)
(* (TIER-SENSE's TASK:HALT-DUE?, Pending), has its line written            *)
(* (TIER-REPORT) and the machine stores resuming (TIER-MOVE); its outcome  *)
(* stays E-TIER until TIER-STANDARD's hold (TierStandard), a step of its   *)
(* own, which another task's CANCEL or stop may come before.               *)
(* Any other send, one halted included, steps the tier machine to done,    *)
(* then SENT-SENSE reads the gate: a send a CANCEL marked lands            *)
(* E-CANCELLED (LAND-CANCELLED), even when the recorder's fault took it    *)
(* out of the class, and so does one in REST-OUT?'s class of a stopped     *)
(* call, as REQUEST-LAST lands a send in flight unmarked; any other one in *)
(* the class rests (Publish), keeping the tier its send went out at        *)
(* (SEND-AGAIN restores TIER-STEP's move from RECEIPT-SENT); any other is  *)
(* settled. A halted send's halt is served as the owner goes on (Tail).    *)
PutDone(c) ==
    \E f \in Takers, k \in Accounts, h \in {hints, 0} :
        /\ opc = <<"account", c, f, k>>
        /\ crecs' = [crecs EXCEPT ![c] =
                         @ + (IF ecan[c] /\ sent[c] THEN 1 ELSE 0)]
        /\ IF k = "settle"
           THEN /\ tier' = [tier EXCEPT ![c] =
                                IF @ = "resuming" THEN "done" ELSE @]
                /\ resend' = Settled(c)
                /\ TailAt(c, f, "landed", h, begunIn)
                /\ UNCHANGED <<cancelled, tierOut, ecan, sent>>
           ELSE IF k \in {"sense", "resent"}
           THEN /\ \E o \in IF resend[c].out THEN BOOLEAN ELSE {FALSE} :
                     resend' = [resend EXCEPT ![c].out = o]
                /\ opc' = <<k, c, f>>
                /\ hints' = h
                /\ UNCHANGED <<lc, unwound, cancelled, tier, tierOut, ecan,
                               sent, quiet, begunIn>>
           ELSE \E fault \in IF tierOut[c] \/ resend[c].out
                             THEN BOOLEAN ELSE {FALSE} :
                IF tier[c] = "preferred" /\ tierOut[c] /\ ~fault /\ ~Pending
                THEN /\ tier' = [tier EXCEPT ![c] = "resuming"]
                     /\ opc' = <<"standard", c, f>>
                     /\ hints' = h
                     /\ UNCHANGED <<lc, unwound, resend, cancelled, tierOut,
                                    ecan, sent, quiet, begunIn>>
                ELSE /\ tierOut' = [tierOut EXCEPT ![c] = FALSE]
                     /\ UNCHANGED <<cancelled, sent>>
                     /\ IF \/ cancelled[c] /\ ~ecan[c]
                           \/ resend[c].out /\ ~fault /\ stopped[c]
                        THEN /\ tier' = [tier EXCEPT ![c] = "done"]
                             /\ ecan' = [ecan EXCEPT ![c] = TRUE]
                             /\ CancelLandAt(c, f, h)
                        ELSE IF resend[c].out /\ ~fault
                        THEN /\ opc' = <<"publish", c, f>>
                             /\ hints' = h
                             /\ UNCHANGED <<tier, lc, unwound, resend, ecan,
                                            quiet, begunIn>>
                        ELSE /\ tier' = [tier EXCEPT ![c] = "done"]
                             /\ resend' = Settled(c)
                             /\ TailAt(c, f, "landed", h, begunIn)
                             /\ UNCHANGED ecan
        /\ UNCHANGED <<rest, stopped, transport, span, starts, halted,
                       deferred, rec, req, left, held, ends, wroteFreed,
                       wokeEnded, rule, due, said, hcut, tcut, charged>>

(* TIER-STEP's second TIER-MOVE: TIER-STANDARD begins the call again in    *)
(* one hold of its gate (BEGIN-AGAIN, RESEND-LOCKED), which stores another *)
(* outcome than E-TIER. A stop or CANCEL since the send landed is          *)
(* rejected, RESEND-LOCKED storing E-CANCELLED as the outcome, and         *)
(* CANCEL-RECORD lands the call; else BEGIN-RESET begins it, its cancelled *)
(* flag cleared, and on begun SEND-STANDARD stores standard and dispatches *)
(* it (Dispatch); MaxStarts does not count it. A fault beginning it is its *)
(* outcome, recorded (FAULT-RECORD) since the tier-out was, and            *)
(* RESEND-STEP's SENT-SENSE settles it. The resend is recorded (sent)      *)
(* whatever step it ends at. The machine stays resuming until CANCEL-      *)
(* RECORD or FAULT-RECORD returns (PutDone's settle). A halt that comes    *)
(* after TIER-SENSE is not read here: it is served once the send has      *)
(* begun, as one that comes just after the begin is.                       *)
TierStandard(c) ==
    \E f \in Takers :
        /\ opc = <<"standard", c, f>>
        /\ tierOut' = [tierOut EXCEPT ![c] = FALSE]
        /\ IF cancelled[c] \/ stopped[c]
           THEN /\ ecan' = [ecan EXCEPT ![c] = TRUE]
                /\ CancelLand(c, f)
                /\ UNCHANGED <<tier, cancelled>>
           ELSE /\ UNCHANGED ecan
                /\ \/ /\ tier' = [tier EXCEPT ![c] = "standard"]
                      /\ lc' = [lc EXCEPT ![c] = "started"]
                      /\ cancelled' = [cancelled EXCEPT ![c] = FALSE]
                      /\ opc' = <<"dispatch", c, f, "tier">>
                      /\ UNCHANGED <<hints, unwound, resend, quiet, begunIn>>
                   \/ /\ opc' = <<"account", c, f, "settle">>
                      /\ UNCHANGED <<tier, lc, cancelled, hints, unwound,
                                     resend, quiet, begunIn>>
        /\ UNCHANGED <<rest, stopped, transport, span, starts, halted,
                       deferred, rec, req, left, held, ends, wroteFreed,
                       wokeEnded, rule, due, said, crecs, sent, hcut, tcut,
                       charged>>

(* A halt served while the recorder or put waits: the task unwinds there,  *)
(* and LANDING-END leaves the call landed E-CANCELLED (LAND-CUT), owing    *)
(* the recorder or put it cut (Owed), which its AWAIT or CLOSE runs again  *)
(* (RunOwed, LateSettle); a cut recorder may have written the record.      *)
(* The machine whose action ran ACCOUNT keeps its state. ACCOUNT waits     *)
(* only on a recorded send's.                                              *)
PutCut(c) ==
    \E f \in Takers, k \in Accounts :
        /\ opc = <<"account", c, f, k>>
        /\ Pending
        /\ sent[c]
        /\ ecan' = [ecan EXCEPT ![c] = TRUE]
        /\ hcut' = [hcut EXCEPT ![c] = TRUE]
        /\ unwound' = TRUE
        /\ hints' \in {hints, 0}
        /\ opc' = Unwind
        /\ UNCHANGED <<lc, rest, cancelled, stopped, transport, span, starts,
                       halted, deferred, rec, req, left, held, ends,
                       wroteFreed, wokeEnded, rule, tier, tierOut, resend, due,
                       said, crecs, sent, tcut, quiet, begunIn, charged>>

(* RESEND-STEP of a resting call (REST-SENSE), in SERVE or AWAIT, which    *)
(* receive nothing for it. A stop or CANCEL lands it (LAND-CANCELLED:      *)
(* REST-END-LOCKED and the outcome E-CANCELLED under the gate, then Cut).  *)
(* An early one stays: SERVE's arm ends; AWAIT's starts the unwind on a    *)
(* pending halt, leaving the call resting, else parks in REST-PARK, which  *)
(* reads the stop first and returns on a hint or at the due time: a hint   *)
(* taken here, or the next RestAwait. A due one's SERVE-HALT serves a      *)
(* pending halt first, leaving the call resting; else the machine resumes  *)
(* and RESEND begins the resend under the gate: RESUME-LOCKED ends the     *)
(* rest, and a stop or CANCEL since REST-SENSE is rejected, E-CANCELLED     *)
(* stored as the outcome there (Cut, the machine resuming), one no other   *)
(* task tells from a stop or CANCEL REST-SENSE read; a fault beginning it  *)
(* lands the call, the fault its outcome, outside REST-OUT?'s class,       *)
(* recorded (FAULT-RECORD) when the rested send was (sent), then Resent;   *)
(* else SEND-AGAIN sends it (Dispatch), recorded whatever step it ends at  *)
(* when the rested send was. The machine stays resuming until the row's    *)
(* action returns.                                                         *)
RestStep(c, f) ==
    /\ lc[c] = "started"
    /\ due[c]
    /\ resend[c].step = "resting"
    /\ \/ /\ cancelled[c] \/ stopped[c]
          /\ lc' = [lc EXCEPT ![c] = "landed"]
          /\ due' = [due EXCEPT ![c] = FALSE]
          /\ ecan' = [ecan EXCEPT ![c] = TRUE]
          /\ \E s \in IF Pending THEN {"resting"} ELSE {"resting", "resuming"} :
                resend' = [resend EXCEPT ![c].step = s]
          /\ opc' = <<"cut", c, f>>
          /\ UNCHANGED <<unwound, hints, sent, quiet, begunIn>>
       \/ /\ ~cancelled[c] /\ ~stopped[c]
          /\ IF f = "serve"
             THEN ServeEnd(c, "started")
             ELSE IF Pending
                  THEN /\ unwound' = TRUE
                       /\ opc' = Unwind
                       /\ UNCHANGED <<hints, quiet, begunIn>>
                  ELSE /\ hints > 0
                       /\ hints' = hints - 1
                       /\ UNCHANGED <<opc, unwound, quiet, begunIn>>
          /\ UNCHANGED <<lc, due, sent, ecan, resend>>
       \/ /\ ~cancelled[c] /\ ~stopped[c]
          /\ IF Pending
             THEN /\ unwound' = TRUE
                  /\ opc' = Unwind
                  /\ UNCHANGED <<lc, due, sent, resend>>
             ELSE /\ due' = [due EXCEPT ![c] = FALSE]
                  /\ UNCHANGED unwound
                  /\ \/ /\ resend' = [resend EXCEPT ![c].step = "resuming"]
                        /\ opc' = <<"dispatch", c, f, "rest">>
                        /\ UNCHANGED <<lc, sent>>
                     \/ /\ resend' = [resend EXCEPT ![c].step = "resuming",
                                                  ![c].out = FALSE]
                        /\ lc' = [lc EXCEPT ![c] = "landed"]
                        /\ opc' = IF sent[c] THEN <<"account", c, f, "resent">>
                                  ELSE <<"resent", c, f>>
                        /\ UNCHANGED sent
          /\ UNCHANGED <<hints, ecan, quiet, begunIn>>
    /\ UNCHANGED <<rest, cancelled, stopped, transport, span, starts, halted,
                   deferred, rec, req, left, held, ends, wroteFreed,
                   wokeEnded, rule, tier, tierOut, said, crecs, hcut, tcut,
                   charged>>

RestServe(c) == opc = <<"free">> /\ RestStep(c, "serve")

RestAwait(c) == opc = <<"await", c>> /\ RestStep(c, "await")

(* RESEND-STEP of a held call (HOLD-SENSE), in SERVE or AWAIT, which       *)
(* receive nothing for it. A stop or CANCEL lands it (LAND-HELD:           *)
(* REST-END-LOCKED and the outcome E-CANCELLED under the gate, then Cut,   *)
(* its record holding the ms it was held), the machine held until          *)
(* UNBEGUN-RECORD returns. A short one stays, as an early rest does:       *)
(* SERVE's arm ends; AWAIT's starts the unwind on a pending halt, else     *)
(* parks in REST-PARK until a hint or its due: a hint taken here, or the   *)
(* next HoldAwait. A clear one, its charge taken, ends its hold in         *)
(* SEND-HELD, which serves a pending halt first with its charge given      *)
(* back, leaving the call held; else it ends the hold under the gate,      *)
(* writes its line, gives the charge back and runs the send machine from   *)
(* building (Dispatch, held), the machine held until SEND-HELD returns.    *)
HoldStep(c, f) ==
    /\ lc[c] = "started"
    /\ resend[c].step = "held"
    /\ \/ /\ cancelled[c] \/ stopped[c]
          /\ lc' = [lc EXCEPT ![c] = "landed"]
          /\ due' = [due EXCEPT ![c] = FALSE]
          /\ ecan' = [ecan EXCEPT ![c] = TRUE]
          /\ opc' = <<"cut", c, f>>
          /\ UNCHANGED <<unwound, hints, quiet, begunIn>>
       \/ /\ ~cancelled[c] /\ ~stopped[c]
          /\ IF f = "serve"
             THEN ServeEnd(c, "started")
             ELSE IF Pending
                  THEN /\ unwound' = TRUE
                       /\ opc' = Unwind
                       /\ UNCHANGED <<hints, quiet, begunIn>>
                  ELSE /\ hints > 0
                       /\ hints' = hints - 1
                       /\ UNCHANGED <<opc, unwound, quiet, begunIn>>
          /\ UNCHANGED <<lc, due, ecan>>
       \/ /\ (HoldIgnoresCancel \/ ~cancelled[c]) /\ (HoldIgnoresStop \/ ~stopped[c])
          /\ IF Pending /\ ~HoldIgnoresHalt
             THEN /\ unwound' = TRUE
                  /\ opc' = Unwind
                  /\ UNCHANGED due
             ELSE /\ due' = IF HoldKeepsDue THEN due ELSE [due EXCEPT ![c] = FALSE]
                  /\ opc' = <<"dispatch", c, f, "held">>
                  /\ UNCHANGED unwound
          /\ UNCHANGED <<lc, hints, ecan, quiet, begunIn>>
    /\ UNCHANGED <<rest, cancelled, stopped, transport, span, starts, halted,
                   deferred, rec, req, left, held, ends, wroteFreed,
                   wokeEnded, rule, tier, tierOut, resend, said, crecs, sent,
                   hcut, tcut, charged>>

HoldServe(c) == opc = <<"free">> /\ HoldStep(c, "serve")

HoldAwait(c) == opc = <<"await", c>> /\ HoldStep(c, "await")

(* REST-PARK's ask before its park (CURL:STOP-ASK, CurlStop.tla), on the  *)
(* main thread of a program that set PROCESS:STOP-FD, for a call resting  *)
(* or held: a stop heard runs PROCESS:STOP, and its throw reaches AWAIT,  *)
(* which CANCELs the call (its own CANCEL: said yes, the call cut;        *)
(* MODEL:CANCEL also posts WAKE-STARTER to the call's owner, the main     *)
(* thread itself, a spare hint this step leaves out) and goes on awaiting *)
(* it, so RestAwait or HoldAwait lands it E-CANCELLED, the stored         *)
(* outcome, and AWAIT makes it idle, then rethrows the hook's code        *)
(* (thrown). REST-PARK asks only when STOP-ASKED? finds no stop or CANCEL *)
(* marked, but it reads them in a gate hold of its own: another task's    *)
(* stop or CANCEL, or one the hook makes, may come between that read and  *)
(* the hook's throw, so this step reads no mark. A halt never reaches the *)
(* main thread, so no halt is pending. Not fair: a stop need never come.  *)
(* The mutant (RestCancel FALSE) rethrows at once.                        *)
RestStop(c) ==
    /\ opc = <<"await", c>>
    /\ lc[c] = "started"
    /\ due[c]
    /\ resend[c].step \in {"resting", "held"}
    /\ ~halted
    /\ thrown' = [thrown EXCEPT ![c] = TRUE]
    /\ IF RestCancel
       THEN /\ CancelBody(c)
            /\ Answer(c)
            /\ UNCHANGED opc
       ELSE /\ opc' = Back
            /\ UNCHANGED <<cancelled, transport, rec, said>>
    /\ UNCHANGED <<lc, rest, stopped, span, starts, hints, halted, deferred,
                   unwound, req, left, held, ends, wroteFreed, wokeEnded,
                   rule, tier, tierOut, resend, due, ecan, crecs, sent, hcut,
                   tcut, quiet, begunIn, charged>>

(* CLOSE (model.f) frees an idle or landed call's arena, a landed one once *)
(* it has run what it owes (RunOwed); a started one is rejected.           *)
CloseBody(c) ==
    /\ lc[c] \in {"idle", "landed"} \/ (CloseStarted /\ lc[c] = "started" /\ ~due[c])
    /\ RunOwed(c)
    /\ lc' = [lc EXCEPT ![c] = "closed"]
    /\ span' = [span EXCEPT ![c] = "freed"]

Close(c) ==
    /\ Free
    /\ CloseBody(c)
    /\ UNCHANGED <<rest, cancelled, stopped, transport, starts, opc,
                   halted, deferred, unwound, rec, req, left, held, ends,
                   wroteFreed, wokeEnded, rule, tier, tierOut, resend, due,
                   ecan, said, sent, hcut, tcut, quiet, begunIn, charged>>

(* An owner that does not follow the rule ends its body with calls still   *)
(* started (a fault no cleanup awaits): CLOSE rejects those, so their      *)
(* spans stay; OWNER-END abandons their records. This is the case          *)
(* OWNER-END exists for.                                                   *)
Quit ==
    /\ opc = <<"free">>
    /\ QuitIgnoresRule \/ ~rule
    /\ OwnerEnd
    /\ UNCHANGED <<lc, rest, cancelled, stopped, transport, span, starts,
                   hints, halted, deferred, unwound, req, left, held, ends,
                   wroteFreed, wokeEnded, rule, tier, tierOut, resend, due,
                   seen, quiet, begunIn>>

(* The serve loop finds the halt: DEFER-ENTER, then cancel and await      *)
(* every call.                                                             *)
HaltEnter ==
    /\ opc = <<"free">>
    /\ halted
    /\ deferred' = TRUE
    /\ opc' = <<"halting">>
    /\ UNCHANGED <<lc, rest, cancelled, stopped, transport, span, starts,
                   hints, halted, unwound, rec, req, left, held, ends,
                   wroteFreed, wokeEnded, rule, tier, tierOut, resend, due,
                   seen, quiet, begunIn, charged>>

(* One step of the owner's cleanup of its calls, in halt handling or in   *)
(* the unwind: cancel a started call, await a cancelled one, await a       *)
(* landed one, which runs what it owes (RunOwed).                          *)
Settle(c) ==
    \/ /\ lc[c] = "started"
       /\ ~cancelled[c] \/ transport[c]
       /\ CancelBody(c)
       /\ Answer(c)
       /\ UNCHANGED <<lc, opc, crecs, hints>>
    \/ /\ lc[c] = "started"
       /\ cancelled[c] /\ ~transport[c]
       /\ opc' = <<"await", c>>
       /\ UNCHANGED <<lc, cancelled, transport, rec, said, crecs, hints>>
    \/ /\ lc[c] = "landed"
       /\ RunOwed(c)
       /\ lc' = [lc EXCEPT ![c] = "idle"]
       /\ UNCHANGED <<opc, cancelled, transport, rec, said>>

Unsettled == \E c \in Calls : lc[c] \in {"started", "landed"}

HaltStep ==
    /\ opc = <<"halting">>
    /\ \/ /\ \E c \in Calls : Settle(c)
          /\ UNCHANGED <<deferred, unwound>>
       \/ /\ ~Unsettled
          /\ deferred' = FALSE                \* DEFER-LEAVE
          /\ unwound' = TRUE                  \* PAUSE starts the unwind
          /\ opc' = Unwind
          /\ UNCHANGED <<lc, cancelled, transport, rec, said, crecs, hints>>
    /\ UNCHANGED <<rest, stopped, span, starts, halted, req, left, held,
                   ends, wroteFreed, wokeEnded, rule, tier, tierOut, resend,
                   due, ecan, sent, hcut, tcut, quiet, begunIn, charged>>

(* The unwind's cleanups of an owner that does not follow the rule (their *)
(* PAUSE only yields): settle every call, close every call, then          *)
(* OWNER-END.                                                              *)
UnwindStep ==
    /\ opc = <<"unwinding">>
    /\ \/ /\ \E c \in Calls : Settle(c)
          /\ UNCHANGED <<span, charged>>
       \/ /\ ~Unsettled
          /\ \E c \in Calls : CloseBody(c)
          /\ UNCHANGED <<opc, cancelled, transport, rec, said, charged>>
       \/ /\ \A c \in Calls : lc[c] = "closed"
          /\ OwnerEnd
          /\ UNCHANGED <<lc, cancelled, transport, span, said, crecs, hints>>
    /\ UNCHANGED <<rest, stopped, starts, halted, deferred, unwound,
                   req, left, held, ends, wroteFreed, wokeEnded, rule, tier,
                   tierOut, resend, due, ecan, sent, hcut, tcut, quiet,
                   begunIn>>

(* The unwind of an owner that follows the rule runs its finally: for each *)
(* call still started, CANCEL (CANCEL-LOCKED), then AWAIT, catching        *)
(* AWAIT's fault (E-CANCELLED for a call it just cancelled), whose started *)
(* arm (AwaitStep) runs inside the unwind; it may AWAIT or CLOSE a landed  *)
(* call, which runs what the call owes (RunOwed) on the owner, where the   *)
(* unwind serves no halt; then OWNER-END.                                  *)
FinallyStep ==
    /\ opc = <<"finally">>
    /\ \/ /\ \E c \in Calls :
                /\ lc[c] = "started"
                /\ CancelBody(c)
                /\ Answer(c)
                /\ opc' = <<"await", c>>
          /\ UNCHANGED <<lc, span, crecs, hints, charged>>
       \/ /\ \E c \in Calls :
                /\ lc[c] = "landed"
                /\ \/ /\ RunOwed(c)
                      /\ lc' = [lc EXCEPT ![c] = "idle"]
                      /\ UNCHANGED span
                   \/ CloseBody(c)
          /\ UNCHANGED <<opc, cancelled, transport, rec, said, charged>>
       \/ /\ \A c \in Calls : lc[c] /= "started"
          /\ OwnerEnd
          /\ UNCHANGED <<lc, cancelled, transport, span, said, crecs, hints>>
    /\ UNCHANGED <<rest, stopped, starts, halted, deferred,
                   unwound, req, left, held, ends, wroteFreed, wokeEnded,
                   rule, tier, tierOut, resend, due, ecan, sent, hcut, tcut,
                   quiet, begunIn>>

(* Another task's AWAIT or CLOSE of a landed call once its owner has       *)
(* ended: AWAIT of a landed call receives nothing, so REQUIRE-STARTER does *)
(* not reject it. It runs what the call owes on that task (OwedRecord),    *)
(* whose waits take that task's hints, not the owner's.                    *)
LateSettle(c) ==
    /\ opc = <<"ended">>
    /\ lc[c] = "landed"
    /\ OwedRecord(c)
    /\ \/ /\ lc' = [lc EXCEPT ![c] = "idle"]
          /\ UNCHANGED span
       \/ /\ lc' = [lc EXCEPT ![c] = "closed"]
          /\ span' = [span EXCEPT ![c] = "freed"]
    /\ UNCHANGED <<rest, cancelled, stopped, transport, starts, opc, hints,
                   halted, deferred, unwound, rec, req, left, held, ends,
                   wroteFreed, wokeEnded, rule, tier, tierOut, resend, due,
                   ecan, said, sent, hcut, tcut, quiet, begunIn, charged>>

-----------------------------------------------------------------------------
(* The environment and another task *)

(* TASK:HALT: one CAS, then the park is posted; an ended task is left alone. *)
Halt ==
    /\ ~halted
    /\ opc /= <<"ended">>
    /\ halted' = TRUE
    /\ hints' = 1
    /\ UNCHANGED <<lc, rest, cancelled, stopped, transport, span, starts,
                   opc, deferred, unwound, rec, req, left, held, ends,
                   wroteFreed, wokeEnded, rule, tier, tierOut, resend, due,
                   seen, quiet, begunIn, charged>>

(* WAKE-STARTER: a CANCEL or stop of a resting or held call (its           *)
(* RESEND-DUE read under the gate) posts the owner's park; an ended        *)
(* owner's TASK:WAKE posts nothing. Only the first CANCEL or stop of a     *)
(* rest or a hold posts here, and the owner's own CANCEL in its cleanups   *)
(* does not: a later post is a spare hint that only ends a park early. A   *)
(* stop of a started call by REQUEST-LAST leaves it unmarked, so the flag  *)
(* stopped tells it.                                                       *)
RestWake(c) ==
    IF due[c] /\ ~cancelled[c] /\ ~stopped[c] /\ opc /= <<"ended">>
    THEN hints' = 1
    ELSE UNCHANGED hints

(* CANCEL: E-STATE on a closed call (its arena is gone). *)
Cancel(c) ==
    /\ lc[c] /= "closed"
    /\ CancelBody(c)
    /\ Answer(c)
    /\ RestWake(c)
    /\ UNCHANGED <<lc, rest, stopped, span, starts, opc, halted,
                   deferred, unwound, req, left, held, ends, wroteFreed,
                   wokeEnded, rule, tier, tierOut, resend, due, ecan, crecs,
                   sent, hcut, tcut, quiet, begunIn, charged>>

Stop(c) ==
    /\ lc[c] /= "closed"
    /\ stopped' = [stopped EXCEPT ![c] = TRUE]
    /\ CancelBody(c)
    /\ RestWake(c)
    /\ UNCHANGED <<lc, rest, span, starts, opc, halted, deferred,
                   unwound, req, left, held, ends, wroteFreed, wokeEnded,
                   rule, tier, tierOut, resend, due, seen, quiet, begunIn,
                   charged>>

(* REQUEST-LAST (LAST-LOCKED): Stop without the cut. A started call keeps  *)
(* its transfer unmarked, so its send lands with its own outcome, and only *)
(* the readers of stopped keep a send from beginning or being sent again;  *)
(* any other is marked as CancelBody marks it.                             *)
Last(c) ==
    /\ lc[c] /= "closed"
    /\ stopped' = [stopped EXCEPT ![c] = TRUE]
    /\ IF lc[c] = "started"
       THEN UNCHANGED <<cancelled, transport, rec>>
       ELSE CancelBody(c)
    /\ RestWake(c)
    /\ UNCHANGED <<lc, rest, span, starts, opc, halted, deferred,
                   unwound, req, left, held, ends, wroteFreed, wokeEnded,
                   rule, tier, tierOut, resend, due, seen, quiet, begunIn,
                   charged>>

-----------------------------------------------------------------------------
(* The CURL loop: SERVICE-ONE and the finish of a transfer *)

Add(c) ==
    /\ rec[c] = "claimed"
    /\ rec' = [rec EXCEPT ![c] = "running"]
    /\ UNCHANGED <<lc, rest, cancelled, stopped, transport, span, starts,
                   opc, hints, halted, deferred, unwound, req, left, held,
                   ends, wroteFreed, wokeEnded, rule, tier, tierOut, resend,
                   due, seen, quiet, begunIn, charged>>

Produce(c) ==
    /\ rec[c] = "running"
    /\ left[c] > 0
    /\ ~held[c]
    /\ held' = [held EXCEPT ![c] = TRUE]
    /\ left' = [left EXCEPT ![c] = @ - 1]
    /\ UNCHANGED <<lc, rest, cancelled, stopped, transport, span, starts,
                   opc, hints, halted, deferred, unwound, rec, req, ends,
                   wroteFreed, wokeEnded, rule, tier, tierOut, resend, due,
                   seen, quiet, begunIn, charged>>

(* STREAM-DELIVER, reached only past SERVICE-ONE's CANCEL and LEAVING?     *)
(* checks: a held chunk is copied into the armed span, or a done record    *)
(* with nothing held answers its end.                                      *)
Deliver(c) ==
    /\ req[c] = "waiting"
    /\ \/ /\ rec[c] \in {"running", "done"}
          /\ held[c]
          /\ wroteFreed' = (wroteFreed \/ span[c] = "freed")
          /\ held' = [held EXCEPT ![c] = FALSE]
          /\ req' = [req EXCEPT ![c] = "chunk"]
       \/ /\ rec[c] = "done"
          /\ ~held[c]
          /\ req' = [req EXCEPT ![c] = IF ends[c] = "ok" THEN "response" ELSE "failed"]
          /\ UNCHANGED <<held, wroteFreed>>
    /\ Wake
    /\ UNCHANGED <<lc, rest, cancelled, stopped, transport, span, starts,
                   opc, halted, deferred, unwound, rec, left, ends, rule, tier,
                   tierOut, resend, due, seen, quiet, begunIn, charged>>

(* STREAM-FINISH, then SETTLE, which wakes the owner.                      *)
Finish(c) ==
    /\ rec[c] = "running"
    /\ (left[c] = 0 /\ ~held[c]) \/ ends[c] /= "ok"
    /\ rec' = [rec EXCEPT ![c] = "done"]
    /\ Wake
    /\ UNCHANGED <<lc, rest, cancelled, stopped, transport, span, starts,
                   opc, halted, deferred, unwound, req, left, held, ends,
                   wroteFreed, rule, tier, tierOut, resend, due, seen, quiet,
                   begunIn, charged>>

(* CANCEL-RUN, or FINISH on a CANCEL record: FAIL-END drops what is held,  *)
(* then SETTLE-FAILED answers a waiting request, and SETTLE wakes the      *)
(* owner.                                                                  *)
CancelRun(c) ==
    /\ rec[c] = "cancel"
    /\ held' = [held EXCEPT ![c] = FALSE]
    /\ rec' = [rec EXCEPT ![c] = "done"]
    /\ ends' = [ends EXCEPT ![c] = "fail"]
    /\ req' = [req EXCEPT ![c] = IF @ = "waiting" THEN "failed" ELSE @]
    /\ Wake
    /\ UNCHANGED <<lc, rest, cancelled, stopped, transport, span, starts,
                   opc, halted, deferred, unwound, left, wroteFreed, rule,
                   tier, tierOut, resend, due, seen, quiet, begunIn, charged>>

(* LEAVE-RUN, then LEAVE-DONE: only a LEAVING owner, still waiting in      *)
(* ABANDON, is woken; an abandoned record's owner has ended.               *)
LeaveRun(c) ==
    /\ rec[c] \in {"abandoned", "leaving"}
    /\ ~LeaveStopsAtEnd \/ opc /= <<"ended">>
    /\ held' = [held EXCEPT ![c] = FALSE]
    /\ IF rec[c] = "leaving"
       THEN /\ rec' = [rec EXCEPT ![c] = "left"]
            /\ Wake
            /\ UNCHANGED req
       ELSE /\ rec' = [rec EXCEPT ![c] = "none"]
            /\ req' = [req EXCEPT ![c] = "none"]
            /\ UNCHANGED <<hints, wokeEnded>>
    /\ UNCHANGED <<lc, rest, cancelled, stopped, transport, span, starts,
                   opc, halted, deferred, unwound, left, ends, wroteFreed,
                   rule, tier, tierOut, resend, due, seen, quiet, begunIn,
                   charged>>

-----------------------------------------------------------------------------

(* The owner has ended for good: TLC reads no deadlock here. *)
Ended ==
    /\ opc = <<"ended">>
    /\ UNCHANGED vars

OwnerStep ==
    \/ \E c \in Calls :
          \/ Start(c) \/ Dispatch(c) \/ Resent(c) \/ Sense(c) \/ Publish(c)
          \/ LandCut(c) \/ BegunSense(c) \/ Cut(c) \/ Serve(c, TRUE) \/ Await(c)
          \/ AwaitStep(c, TRUE) \/ AwaitStop(c)
          \/ AbandonStep(c) \/ CleanupStep(c) \/ PutDone(c) \/ PutCut(c)
          \/ TierStandard(c)
          \/ Close(c) \/ RestServe(c) \/ RestAwait(c) \/ HoldServe(c)
          \/ HoldAwait(c) \/ EndWait(c) \/ EndWaitStep(c)
    \/ WaitAny \/ Resume \/ Quit \/ HaltEnter \/ HaltStep \/ UnwindStep
    \/ FinallyStep

LoopStep ==
    \E c \in Calls :
        Add(c) \/ Produce(c) \/ Deliver(c) \/ Finish(c) \/ CancelRun(c)
        \/ LeaveRun(c)

(* thrown is RestStop's: every other step keeps it, but START's of the    *)
(* call, which clears it.                                                 *)
ThrownKept ==
    thrown' = [c \in Calls |->
                  IF lc[c] = "idle" /\ lc'[c] = "started" THEN FALSE
                  ELSE thrown[c]]

Next ==
    \/ /\ \/ OwnerStep
          \/ LoopStep
          \/ Halt
          \/ \E c \in Calls : Cancel(c) \/ Stop(c) \/ Last(c) \/ LateSettle(c)
          \/ Ended
       /\ ThrownKept
    \/ \E c \in Calls : RestStop(c)

(* Each fair step carries ThrownKept, as Next conjoins it with every step *)
(* but RestStop, and TLC reads vars' in WF: the action alone leaves       *)
(* thrown' unset. Each WF is written in place, since TLC cannot handle WF *)
(* through an operator whose parameter is the action.                     *)
(* A receive's throw (TakeFault, and FaultAs before a halted take's       *)
(* check) is no step the code schedules: Serve and AwaitStep are fair     *)
(* only without it, as AwaitStop is not fair.                             *)
Fairness ==
    /\ \A c \in Calls :
          /\ WF_vars(Start(c) /\ ThrownKept)
          /\ WF_vars(Dispatch(c) /\ ThrownKept)
          /\ WF_vars(Resent(c) /\ ThrownKept)
          /\ WF_vars(LandCut(c) /\ ThrownKept)
          /\ WF_vars(Sense(c) /\ ThrownKept)
          /\ WF_vars(Publish(c) /\ ThrownKept)
          /\ WF_vars(BegunSense(c) /\ ThrownKept)
          /\ WF_vars(Cut(c) /\ ThrownKept)
          /\ WF_vars(Serve(c, FALSE) /\ ThrownKept)
          /\ WF_vars(Await(c) /\ ThrownKept)
          /\ WF_vars(AwaitStep(c, FALSE) /\ ThrownKept)
          /\ WF_vars(AbandonStep(c) /\ ThrownKept)
          /\ WF_vars(CleanupStep(c) /\ ThrownKept)
          /\ WF_vars(PutDone(c) /\ ~Pending /\ ThrownKept)
          /\ WF_vars(PutCut(c) /\ ThrownKept)
          /\ WF_vars(TierStandard(c) /\ ThrownKept)
          /\ WF_vars(Close(c) /\ ThrownKept)
          /\ WF_vars(Add(c) /\ ThrownKept)
          /\ WF_vars(Produce(c) /\ ThrownKept)
          /\ WF_vars(Deliver(c) /\ ThrownKept)
          /\ WF_vars(Finish(c) /\ ThrownKept)
          /\ WF_vars(CancelRun(c) /\ ThrownKept)
          /\ WF_vars(LeaveRun(c) /\ ThrownKept)
          /\ WF_vars(RestServe(c) /\ ThrownKept)
          /\ WF_vars(RestAwait(c) /\ ThrownKept)
          /\ WF_vars(HoldServe(c) /\ ThrownKept)
          /\ WF_vars(HoldAwait(c) /\ ThrownKept)
          /\ WF_vars(EndWaitStep(c) /\ ThrownKept)
    /\ WF_vars(WaitAny /\ ThrownKept)
    /\ WF_vars(Resume /\ ThrownKept)
    /\ WF_vars(HaltEnter /\ ThrownKept)
    /\ WF_vars(HaltStep /\ ThrownKept)
    /\ WF_vars(UnwindStep /\ ThrownKept)
    /\ WF_vars(FinallyStep /\ ThrownKept)

Spec == Init /\ [][Next]_vars /\ Fairness

-----------------------------------------------------------------------------
(* Properties *)

SpanSafe == ~wroteFreed

Unwinding == unwound \/ opc = <<"ended">>

OneRequest ==
    \A c \in Calls :
        (/\ lc[c] = "started" /\ ~Unwinding /\ ~due[c]
         /\ opc \notin {"dispatch"} \X {c} \X Froms \X Kinds
         /\ opc \notin {"cleanup"} \X {c} \X Takers)
            => /\ rec[c] /= "none"
               /\ req[c] \in {"waiting"} \cup Answered

NoWakeAfterEnd == ~wokeEnded

(* No wake is lost: a parked owner has a hint pending while a started      *)
(* call's read is answered, though a wait inside START or SERVE took the   *)
(* CURL loop's hint for it.                                                *)
ParkedHinted ==
    opc = <<"parked">> =>
        \A c \in Calls : lc[c] = "started" /\ req[c] \in Answered => hints > 0

(* A resting or held call is started with no transfer, record or read, its *)
(* resend machine begun, resting or held. The machine holds begun,         *)
(* resting, resuming or held with the rest or hold ended only inside the   *)
(* action that ends it, or after a halt cut that action's ACCOUNT.         *)
RestIdle ==
    \A c \in Calls :
        /\ due[c]
               => /\ lc[c] = "started"
                  /\ ~transport[c]
                  /\ rec[c] = "none"
                  /\ req[c] = "none"
                  /\ resend[c].step \in {"begun", "resting", "held"}
        /\ (resend[c].step \in {"begun", "resting", "resuming", "held"}
            /\ ~due[c])
               => Acting(c) \/ Unwinding
        /\ resend[c].step = "begun" => Acting(c) \/ Unwinding

(* A closed call has no transfer out and no record in use. *)
ClosedFreed ==
    \A c \in Calls :
        lc[c] = "closed" => ~transport[c] /\ rec[c] = "none"

(* An owner that follows the rule ends with no call started. *)
RuleLands ==
    (rule /\ opc = <<"ended">>) => \A c \in Calls : lc[c] /= "started"

(* The stored outcome of a call AWAIT makes idle, or of a landed call     *)
(* CLOSE frees (Verdict): a CANCEL that answered true ends the call       *)
(* E-CANCELLED; an E-CANCELLED call had its last CANCEL answer true, was  *)
(* stopped with no CANCEL answered, or had a halt cut its transfer,       *)
(* recorder or journal put; and an E-CANCELLED call whose last send is    *)
(* recorded (sent) has exactly one record run to its end, a cut call's    *)
(* counted when its AWAIT or CLOSE runs what it owes, any other none.     *)
Verdict(c) ==
    /\ said[c] = "yes" => ecan[c]
    /\ ecan[c] =>
          \/ said[c] = "yes"
          \/ said[c] = "none" /\ stopped[c]
          \/ tcut[c]
          \/ hcut[c]
    /\ crecs[c] = IF ecan[c] /\ sent[c] THEN 1 ELSE 0

(* What AWAIT throws as it makes the call idle: its stored outcome,       *)
(* unless the stop's hook threw while the call rested or was held         *)
(* (thrown); then the hook's code, the stored outcome E-CANCELLED by      *)
(* AWAIT's own CANCEL, which answered true.                               *)
ThrowVerdict(c) == thrown[c] => ecan[c] /\ said[c] = "yes"

CancelEnds ==
    [][\A c \in Calls :
          /\ (   (lc[c] /= "idle" /\ lc'[c] = "idle")
              \/ (lc[c] = "landed" /\ lc'[c] = "closed")) => Verdict(c)'
          /\ (lc[c] /= "idle" /\ lc'[c] = "idle") => ThrowVerdict(c)']_vars

(* The owner begins a send of c: START's, the tier machine's or a rest's.  *)
Sends(c) == opc \in {"dispatch"} \X {c} \X Froms \X Kinds

(* Once a CANCEL has run since the call's START (said is no longer none),  *)
(* the owner begins no send of it; a later START begins a new call.        *)
NoSendAfterCancel ==
    [][\A c \in Calls :
          (said[c] /= "none" /\ said'[c] /= "none" /\ ~Sends(c))
              => ~Sends(c)']_vars

(* Once a call is stopped, by REQUEST-STOP or REQUEST-LAST, the owner      *)
(* begins no send of it: a send it began before goes on.                   *)
NoSendAfterStop ==
    [][\A c \in Calls : (stopped[c] /\ ~Sends(c)) => ~Sends(c)']_vars

(* Once a call is stopped, by REQUEST-STOP or REQUEST-LAST, no transfer of *)
(* it is claimed; REQUEST-LAST leaves one claimed before.                  *)
NoClaimAfterStop ==
    [][\A c \in Calls : (stopped[c] /\ ~transport[c]) => ~transport'[c]]_vars

(* A CANCEL that answered true, or a cut of a started call, ends the call  *)
(* E-CANCELLED unless its owner ends first.                                *)
CancelLands ==
    \A c \in Calls :
        (said[c] = "yes" \/ (lc[c] = "started" /\ cancelled[c]))
            ~> (ecan[c] \/ opc = <<"ended">>)

(* A stop or CANCEL during a rest or a hold lands the call E-CANCELLED,    *)
(* unless its owner ends first.                                            *)
RestStops ==
    \A c \in Calls :
        (due[c] /\ (cancelled[c] \/ stopped[c]))
            ~> (ecan[c] \/ opc = <<"ended">>)

(* No send a rest or a hold starts begins while a halt of the owner is due *)
(* (Pending): SERVE-HALT serves it before a rest's resend, and SEND-HELD   *)
(* before a held send's dispatch. The tier machine moves to resuming only  *)
(* while none is due: finding it due, it sends no more. A halt that comes  *)
(* while TIER-STANDARD waits for the gate is served once the send has      *)
(* begun, as one just after it is.                                         *)
NoHaltedSend ==
    [][\A c \in Calls :
          /\ (~Sends(c) /\ Sends(c)' /\ opc'[4] \in {"rest", "held"})
                 => ~Pending
          /\ (tier[c] = "preferred" /\ tier'[c] = "resuming") => ~Pending]_vars

(* A send that ended E-TIMEOUT is the last of its start: no rest, tier    *)
(* resend or held send of the call begins until the next START.            *)
SilentEnds ==
    [][\A c \in Calls :
          (resend[c].timeout /\ Sends(c)') => opc'[4] = "new"]_vars

(* A charge is out only while its paced send is started and dispatched,    *)
(* its record live.                                                        *)
ChargeDispatched ==
    \A c \in Calls :
        charged[c] => /\ c \in Paced
                      /\ lc[c] = "started"
                      /\ sent[c]
                      /\ rec[c] /= "none"

(* No charge is out once the owner has ended, its started calls' included. *)
OwnerEndUncharged ==
    opc = <<"ended">> => \A c \in Calls : ~charged[c]

(* The owner is in AWAIT of c: at its wait, or in a step of c's send or   *)
(* of its record that AWAIT runs.                                         *)
InAwait(c) ==
    \/ opc = <<"await", c>>
    \/ 3 \in DOMAIN opc /\ opc[2] = c /\ opc[3] = "await"

(* An AWAIT that throws the stop's hook's code leaves its call idle,      *)
(* unless a halt unwinds the owner out of it.                             *)
StopIdle ==
    [][\A c \in Calls :
          (thrown'[c] /\ InAwait(c) /\ ~InAwait(c)' /\ ~unwound')
              => lc'[c] = "idle"]_vars

RecordsFreed == (opc = <<"ended">>) ~> (\A c \in Calls : rec[c] = "none")

OwnerEnds == halted ~> (opc = <<"ended">>)

(* The transfer's end wakes an owner waiting for it. *)
EndWaitEnds ==
    \A c \in Calls : opc = <<"endwait", c>> ~> opc /= <<"endwait", c>>
=============================================================================
