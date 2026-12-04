----------------------------- MODULE WebSession -----------------------------
(* The renewal of one WEB-SESSION session (src/lib/net/web-session.f)      *)
(* across the connection tasks whose requests carry its cookie. A guard    *)
(* (ADMISSION) looks the session up under TABLE-LOCK (HELD): a fresh one   *)
(* admits; a stale one asking another guard's renewal is admitted or 503   *)
(* by WAITED, which moves nothing; a stale settled one with no refresh     *)
(* token is dropped; one with a refresh token is made asking by CLAIMED,   *)
(* which makes the guard its renewer. The renewer asks the issuer holding  *)
(* no lock (BEARER:REFRESH), then takes TABLE-LOCK again: on success       *)
(* RENEWED puts the new tokens in the session of the digest, when one is   *)
(* held; on E-REJECTED it drops that session (DROPPED); any other end      *)
(* (E-TRANSFER, E-UNAVAILABLE, E-RESPONSE, another throw, or a halt that   *)
(* HTTP:STOP's kill serves inside the ask) puts nothing. However the ask   *)
(* ends, RENEWAL-OF's finally takes TABLE-LOCK once more and settles the   *)
(* session when it is still held (SETTLED). No PAUSE lies between          *)
(* CLAIMED and that finally, and none inside its cleanup (TASK:GET is an   *)
(* OS mutex), so no halt skips the settle. Any guard may drop the session  *)
(* at any time: END, HELD's drop of an idle one, or a callback's SWEPT.    *)
(* A session is named by the SHA-256 of a random id, so a dropped one is   *)
(* never held again: one session stands for each. Time is not modelled:    *)
(* a fresh session may go stale at any step, and RENEWED makes it fresh.   *)
(* Bounds: three tasks.                                                    *)
EXTENDS Naturals, FiniteSets

Tasks == {"t1", "t2", "t3"}

(* sess: the session is held in the table or has been dropped. renewal:    *)
(* its renewal field. age: fresh, or stale (epoch-seconds >= since +       *)
(* life). refresh: it holds a refresh token. pc: what each task's guard    *)
(* is doing: idle (between guards), asking (the ask out, no lock held),    *)
(* applying (REFRESH answered tokens, RENEWED to run), dropping            *)
(* (REFRESH threw E-REJECTED, DROPPED to run), settling (the finally's     *)
(* SETTLED to run). tokens: flips each time RENEWED writes the session.    *)
VARIABLES sess, renewal, age, refresh, pc, tokens
vars == <<sess, renewal, age, refresh, pc, tokens>>

Init ==
    /\ sess = "held"
    /\ renewal = "settled"
    /\ age = "fresh"
    /\ refresh \in BOOLEAN
    /\ pc = [t \in Tasks |-> "idle"]
    /\ tokens = 0

(* ---- Steps under TABLE-LOCK, each one hold                              *)
(* HELD: absent, fresh and WAITED move nothing; CLAIMED drops a session    *)
(* with no refresh token, else makes it asking and this guard its renewer. *)
Look(t) ==
    /\ pc[t] = "idle"
    /\ IF sess = "gone" \/ age = "fresh" \/ renewal = "asking"
          THEN UNCHANGED vars
       ELSE IF ~refresh
          THEN /\ sess' = "gone"
               /\ UNCHANGED <<renewal, age, refresh, pc, tokens>>
       ELSE /\ renewal' = "asking"
            /\ pc' = [pc EXCEPT ![t] = "asking"]
            /\ UNCHANGED <<sess, age, refresh, tokens>>

(* END, HELD's drop of an idle session, or SWEPT.                          *)
Drop(t) ==
    /\ pc[t] = "idle"
    /\ sess = "held"
    /\ sess' = "gone"
    /\ UNCHANGED <<renewal, age, refresh, pc, tokens>>

(* RENEWED: LINK-OF finds the session by its digest, or none.              *)
Apply(t) ==
    /\ pc[t] = "applying"
    /\ IF sess = "held"
          THEN /\ tokens' = 1 - tokens
               /\ age' = "fresh"
          ELSE UNCHANGED <<tokens, age>>
    /\ pc' = [pc EXCEPT ![t] = "settling"]
    /\ UNCHANGED <<sess, renewal, refresh>>

(* DROPPED, after E-REJECTED.                                              *)
DropOwn(t) ==
    /\ pc[t] = "dropping"
    /\ sess' = "gone"
    /\ pc' = [pc EXCEPT ![t] = "settling"]
    /\ UNCHANGED <<renewal, age, refresh, tokens>>

(* SETTLED, in RENEWAL-OF's finally.                                       *)
Settle(t) ==
    /\ pc[t] = "settling"
    /\ renewal' = IF sess = "held" THEN "settled" ELSE renewal
    /\ pc' = [pc EXCEPT ![t] = "idle"]
    /\ UNCHANGED <<sess, age, refresh, tokens>>

(* ---- The ask, holding no lock                                           *)
(* BEARER:REFRESH ends with tokens, E-REJECTED, or any other end.          *)
Answer(t) ==
    /\ pc[t] = "asking"
    /\ \E r \in {"applying", "dropping", "settling"} :
           pc' = [pc EXCEPT ![t] = r]
    /\ UNCHANGED <<sess, renewal, age, refresh, tokens>>

(* ---- Time                                                               *)
Stale ==
    /\ age = "fresh"
    /\ age' = "stale"
    /\ UNCHANGED <<sess, renewal, refresh, pc, tokens>>

Run(t) == Answer(t) \/ Apply(t) \/ DropOwn(t) \/ Settle(t)

Next == Stale \/ \E t \in Tasks : Look(t) \/ Drop(t) \/ Run(t)

(* An ask ends: BEARER bounds the token endpoint's whole answer            *)
(* (TOKEN-TIMEOUT-MS), and a halt ends it too. The steps after it each     *)
(* run on once begun. Guards, drops and time are not fair.                 *)
Spec == Init /\ [][Next]_vars /\ \A t \in Tasks : WF_vars(Run(t))

TypeOK ==
    /\ sess \in {"held", "gone"}
    /\ renewal \in {"settled", "asking"}
    /\ age \in {"fresh", "stale"}
    /\ refresh \in BOOLEAN
    /\ pc \in [Tasks -> {"idle", "asking", "applying", "dropping",
                         "settling"}]
    /\ tokens \in 0..1

(* At most one ask is in flight for the session, from CLAIMED to SETTLED.  *)
OneAsk == Cardinality({t \in Tasks : pc[t] # "idle"}) <= 1

(* A held session is asking exactly while its renewer's ask is in flight.  *)
Agrees == sess = "held" =>
    (renewal = "asking" <=> \E t \in Tasks : pc[t] # "idle")

(* A result is written only into a session still held.                     *)
ApplyHeld == [][tokens' # tokens => sess = "held"]_vars

(* Every ask ends with the session settled or dropped.                     *)
Ends == \A t \in Tasks :
    pc[t] = "asking" ~>
        (pc[t] = "idle" /\ (sess = "gone" \/ renewal = "settled"))
=============================================================================
