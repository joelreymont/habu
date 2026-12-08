----------------------------- MODULE FlexState -----------------------------
(* One model's flex state (src/lib/net/model.f FLEX-MACHINE), which every  *)
(* call's chat and compaction sends that name the model's tier with        *)
(* TIER-RESEND! on share, whichever task sends them. Route is ROUTE's      *)
(* locked step (FLEX-BEGUN under WINDOW-LOCK): open, the send names the    *)
(* tier; out, it names it as the probe, numbered, and its task becomes the *)
(* probe's owner; probing, it names none. Feed is FLEX-LANDED's locked     *)
(* step as a send that named the tier ends, served at the tier, refused    *)
(* there (E-TIER) or otherwise, with its ticket: the probe's number for a  *)
(* probe, 0 for any other. A send that named none feeds nothing (Done).    *)
(* OwnerEnd is a task's OWNER-END (PROBES-END): a probe of the state       *)
(* probing whose owner is the ending task ends. An ended task's sends may  *)
(* still feed their ends, as a later task on its TCB AWAITs or SERVEs them *)
(* (REQUIRE-STARTER), or never (Abandon). Each step is one hold of         *)
(* WINDOW-LOCK.                                                            *)
EXTENDS Naturals

CONSTANTS K

ASSUME K \in Nat \ {0}

Sends == 1..K
Tasks == {"t1", "t2"}

(* The sends alternate between the two tasks. *)
Owner(s) == IF s % 2 = 1 THEN "t1" ELSE "t2"

(* flex, the FLEX-MACHINE state; probe, the last probe's number (FLEX-     *)
(* PROBE), 0 before the first; owner, the task that sent it (FLEX-OWNER);  *)
(* st, each send's route: idle before ROUTE, named, probe or unnamed in    *)
(* flight, done once it has ended; ticket, a probe's number, else 0;       *)
(* ended, whether a task has ended; otherEnd, whether a send that is not   *)
(* the probe has fed its end while the state probed, which left it         *)
(* probing.                                                                *)
VARIABLES flex, probe, owner, st, ticket, ended, otherEnd

vars == <<flex, probe, owner, st, ticket, ended, otherEnd>>

TypeOK ==
    /\ flex \in {"open", "out", "probing"}
    /\ probe \in 0..K
    /\ owner \in Tasks \cup {"none"}
    /\ st \in [Sends -> {"idle", "named", "probe", "unnamed", "done"}]
    /\ ticket \in [Sends -> 0..K]
    /\ ended \in [Tasks -> BOOLEAN]
    /\ otherEnd \in BOOLEAN

Init ==
    /\ flex = "open"
    /\ probe = 0
    /\ owner = "none"
    /\ st = [s \in Sends |-> "idle"]
    /\ ticket = [s \in Sends |-> 0]
    /\ ended = [t \in Tasks |-> FALSE]
    /\ otherEnd = FALSE

(* ROUTE: FLEX-BEGUN feeds begun and answers how the send goes. *)
Route(s) ==
    /\ st[s] = "idle"
    /\ ~ended[Owner(s)]
    /\ CASE flex = "open" ->
              /\ st' = [st EXCEPT ![s] = "named"]
              /\ UNCHANGED <<flex, probe, owner, ticket>>
         [] flex = "out" ->
              /\ flex' = "probing"
              /\ probe' = probe + 1
              /\ owner' = Owner(s)
              /\ st' = [st EXCEPT ![s] = "probe"]
              /\ ticket' = [ticket EXCEPT ![s] = probe + 1]
         [] flex = "probing" ->
              /\ st' = [st EXCEPT ![s] = "unnamed"]
              /\ UNCHANGED <<flex, probe, owner, ticket>>
    /\ UNCHANGED <<ended, otherEnd>>

(* FLEX-MACHINE's step on a send's end ev with ticket t (FLEX-FEED). *)
Step(f, ev, t) ==
    CASE ev = "served" -> "open"
      [] f = "open" -> IF ev = "refused" THEN "out" ELSE "open"
      [] f = "out" -> "out"
      [] f = "probing" -> IF t = probe THEN "out" ELSE "probing"

(* FLEX-LANDED: the send feeds its end once, as it lands. *)
Feed(s, ev) ==
    /\ st[s] \in {"named", "probe"}
    /\ flex' = Step(flex, ev, ticket[s])
    /\ st' = [st EXCEPT ![s] = "done"]
    /\ otherEnd' = (otherEnd \/ (flex = "probing" /\ ticket[s] /= probe
                                  /\ flex' = "probing"))
    /\ UNCHANGED <<probe, owner, ticket, ended>>

(* A send routed to name no tier lands and feeds nothing. *)
Done(s) ==
    /\ st[s] = "unnamed"
    /\ st' = [st EXCEPT ![s] = "done"]
    /\ UNCHANGED <<flex, probe, owner, ticket, ended, otherEnd>>

(* OWNER-END: PROBES-END ends the probe the task owns while probing. *)
OwnerEnd(t) ==
    /\ ~ended[t]
    /\ ended' = [ended EXCEPT ![t] = TRUE]
    /\ flex' = IF flex = "probing" /\ owner = t THEN "out" ELSE flex
    /\ UNCHANGED <<probe, owner, st, ticket, otherEnd>>

(* An ended task's send that never lands, so feeds nothing. *)
Abandon(s) ==
    /\ ended[Owner(s)]
    /\ st[s] \in {"named", "probe", "unnamed"}
    /\ st' = [st EXCEPT ![s] = "done"]
    /\ UNCHANGED <<flex, probe, owner, ticket, ended, otherEnd>>

Ends(s) ==
    \/ \E ev \in {"served", "refused", "ended"} : Feed(s, ev)
    \/ Done(s)
    \/ Abandon(s)

(* Every task has ended and no send is in flight: this step keeps TLC from *)
(* calling it a deadlock.                                                  *)
Over ==
    /\ \A t \in Tasks : ended[t]
    /\ \A s \in Sends : st[s] \in {"idle", "done"}
    /\ UNCHANGED vars

Next ==
    \/ \E s \in Sends : Route(s) \/ Ends(s)
    \/ \E t \in Tasks : OwnerEnd(t)
    \/ Over

(* Every send in flight ends. *)
Spec == Init /\ [][Next]_vars /\ \A s \in Sends : WF_vars(Ends(s))

-----------------------------------------------------------------------------

(* The state probes on one send at a time, in flight, of a task that has   *)
(* not ended: the probe that numbered it.                                  *)
ProbeOut ==
    flex = "probing" =>
        \E s \in Sends :
            /\ st[s] = "probe"
            /\ ticket[s] = probe
            /\ ~ended[Owner(s)]

(* A send goes at the standard tier only while another send is the probe. *)
UnnamedWhileProbing ==
    [][\A s \in Sends :
          (st[s] = "idle" /\ st'[s] = "unnamed")
              => /\ flex = "probing"
                 /\ \E p \in Sends : p /= s /\ st[p] = "probe"
                                     /\ ticket[p] = probe]_vars

(* A probing state leaves probing once its sends end. *)
ProbeEnds == (flex = "probing") ~> (flex /= "probing")

(* Violated in FlexState-other.cfg: a run reaches a send that is not the   *)
(* probe ending while the state probes, which leaves it probing.           *)
NoOtherEnd == ~otherEnd

=============================================================================
