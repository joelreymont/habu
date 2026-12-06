----------------------------- MODULE AioRecords -----------------------------
\* AIO's records as they move between tasks (src/lib/aio.f). A record is
\* FREE, ARMED or DONE (RECORD-STATE) and its owner (RECORD-OWNER) is a task,
\* "pushed" by a POLL-INTO worker (-2 minus the worker's id in the code), or
\* OWNER-CONFIRMED once the worker's arm held. Each task keeps an OWNED list of
\* the records it owns (OWNED-PUSH, OWNED-UNLINK) and a HELD list of the
\* groups it holds; each group has a count (G.COUNT), a holder (G.OWNER) and
\* an inbox (G.INBOX), a lock-free stack of POLL-INTO records the holder has
\* not adopted.
\*
\* A task claims a record of its own (POLL, TIMEOUT: OWN-CLAIM), takes a group
\* by GROUP+ of its own record while the group's count is 0 (G-ADD), leaves a
\* group (GROUP-, G-LEAVE), ends a record it owns (its wait, CANCEL,
\* GROUP-GIVE-BACK: ARMED->DONE) and frees it (AWAIT, AWAIT-ANY: TAKE, which
\* leaves the group and REC-FREEs). A worker POLL-INTOs a group another task
\* holds: INTO-CLAIM with the owner pushed, G-PIN, which raises the count only
\* while it is above 0 and else gives the record back (REC-GIVE), INBOX-PUSH,
\* then the arm and, when it held, the CAS of the owner from pushed to
\* OWNER-CONFIRMED. The holder adopts its inbox in its waits, CANCEL, AWAIT,
\* GROUP- and AWAIT-ANY (G-ADOPT: INBOX-TAKE, then ADOPT-ONE per record), where
\* ADOPT-OWNER reads the owner and either CASes it from the value read or, when
\* it read OWNER-CONFIRMED or its CAS lost to the worker's, stores its own id,
\* then OWNED-PUSH; both paths leave the holder's id, so its read and CAS or
\* store are one step. At its exit a task runs SCRUB: GROUPS-RELEASE drains each
\* held group's inbox onto its own OWNED list (INBOX-DRAIN) and sets the count
\* to 0 last, then the walk frees each record on its OWNED list (SCRUB-ONE,
\* reading the next first).
\*
\* POLL-INTO's caller keeps (a) of its comment: one task holds the group from
\* the call until it returns, and the call returns before that task's exit
\* begins. The model makes that two enabling conditions: a holder's exit
\* begins only while no POLL-INTO into a group it holds is between its claim
\* and its return, and no POLL-INTO begins into a group whose holder is
\* exiting or has ended. A POLL-INTO into a group no task holds is allowed;
\* its G-PIN fails unless a task takes the group first. GROUP+'s caller keeps
\* that a ticket is in at most one group and that no two tasks GROUP+ into one
\* empty group at once; GroupAdd's guards keep that, and only the holder adds
\* to a held group. Each step below is one atomic step, except where the code
\* splits at an atomic operation a race turns on: the worker's claim, pin, push
\* and CAS, and the holder's INBOX-TAKE and each ADOPT-OWNER. TAKE's G-LEAVE and
\* REC-FREE meet another task only at the count's atomic add and the pool's
\* release, so they are one step. GROUPS-RELEASE of one group is one step,
\* since no POLL-INTO into it runs during the holder's exit. Descriptors,
\* chains, the deadline heap, events, the done list and the queue are left
\* out: none moves a record between tasks, as only the owner writes its chains
\* and heap and only the holder its group's done list, and an event the worker
\* armed in the holder's queue names a descriptor the holder looks up in its
\* own chains. An end, by event, deadline, CANCEL or a failed arm or room, is
\* one step of the owner.
EXTENDS Naturals, Sequences, FiniteSets, TLC

\* Tasks: the tasks, each both a holder and a worker. Recs: the records of
\* RECS. Groups: the groups.
CONSTANTS Tasks, Recs, Groups

None == "none"
Own(t) == [k |-> "task", t |-> t]
Pushed(w) == [k |-> "pushed", t |-> w]
Confirmed == [k |-> "confirmed", t |-> None]
NoOwner == [k |-> "none", t |-> None]
Owners ==
    {Own(t) : t \in Tasks} \cup {Pushed(w) : w \in Tasks}
        \cup {Confirmed, NoOwner}

\* A task's place: idle in its own code; pin, push and arm inside a
\* POLL-INTO, before G-PIN, before INBOX-PUSH, and before the arm and its
\* CAS; adopt inside G-ADOPT, between INBOX-TAKE and the last ADOPT-OWNER.
Places == {"idle", "pin", "push", "arm", "adopt"}

\* rstate, owner, rgroup: each record's RECORD-STATE, RECORD-OWNER and
\* RECORD-GROUP; the code leaves the owner and group of a FREE record as
\* they were. frees: the frees of each record since its claim, at most 2.
\* owned: each task's OWNED list, its head first. held: the groups each task
\* holds. gcount, gholder, inbox: each group's G.COUNT, G.OWNER and G.INBOX,
\* its head first. phase: each task running, exiting (in SCRUB) or ended.
\* pc: each task's place. wrec, wgroup: the record and the target group of a
\* task's POLL-INTO. taken: the records a holder's INBOX-TAKE took and has
\* not adopted, the next first. armer, armHeld: ghosts, the worker of a
\* record's claim (None for OWN-CLAIM) and whether that worker's arm held.
VARIABLES rstate, owner, rgroup, frees, owned, held, gcount, gholder,
          inbox, phase, pc, wrec, wgroup, taken, armer, armHeld

vars == <<rstate, owner, rgroup, frees, owned, held, gcount, gholder,
          inbox, phase, pc, wrec, wgroup, taken, armer, armHeld>>

Count(s, r) == Cardinality({i \in 1..Len(s) : s[i] = r})
Range(s) == {s[i] : i \in 1..Len(s)}
Rev(s) == [i \in 1..Len(s) |-> s[Len(s) - i + 1]]
\* OWNED-UNLINK: the record leaves the list.
Unlink(s, r) == SelectSeq(s, LAMBDA x : x # r)
Freed(r) == frees' = [frees EXCEPT ![r] = IF @ < 2 THEN @ + 1 ELSE 2]

TypeOK ==
    /\ rstate \in [Recs -> {"FREE", "ARMED", "DONE"}]
    /\ owner \in [Recs -> Owners]
    /\ rgroup \in [Recs -> Groups \cup {None}]
    /\ frees \in [Recs -> 0..2]
    /\ owned \in [Tasks -> Seq(Recs)]
    /\ \A t \in Tasks : Len(owned[t]) <= Cardinality(Recs)
    /\ held \in [Tasks -> SUBSET Groups]
    /\ gcount \in [Groups -> 0..Cardinality(Recs)]
    /\ gholder \in [Groups -> Tasks \cup {None}]
    /\ inbox \in [Groups -> Seq(Recs)]
    /\ phase \in [Tasks -> {"running", "exiting", "ended"}]
    /\ pc \in [Tasks -> Places]
    /\ wrec \in [Tasks -> Recs \cup {None}]
    /\ wgroup \in [Tasks -> Groups \cup {None}]
    /\ taken \in [Tasks -> Seq(Recs)]
    /\ armer \in [Recs -> Tasks \cup {None}]
    /\ armHeld \in [Recs -> BOOLEAN]

Init ==
    /\ rstate = [r \in Recs |-> "FREE"]
    /\ owner = [r \in Recs |-> NoOwner]
    /\ rgroup = [r \in Recs |-> None]
    /\ frees = [r \in Recs |-> 0]
    /\ owned = [t \in Tasks |-> <<>>]
    /\ held = [t \in Tasks |-> {}]
    /\ gcount = [g \in Groups |-> 0]
    /\ gholder = [g \in Groups |-> None]
    /\ inbox = [g \in Groups |-> <<>>]
    /\ phase = [t \in Tasks |-> "running"]
    /\ pc = [t \in Tasks |-> "idle"]
    /\ wrec = [t \in Tasks |-> None]
    /\ wgroup = [t \in Tasks |-> None]
    /\ taken = [t \in Tasks |-> <<>>]
    /\ armer = [r \in Recs |-> None]
    /\ armHeld = [r \in Recs |-> FALSE]

Go(t, p) == pc' = [pc EXCEPT ![t] = p]

\* The task runs its own code, in no call this model splits.
Idle(t) == phase[t] = "running" /\ pc[t] = "idle"

\* A POLL-INTO of w is between its claim and its return, into group g.
Into(w, g) == pc[w] \in {"pin", "push", "arm"} /\ wgroup[w] = g

\* The POLL-INTO of w returns, or gives its record back.
Returned(w) ==
    /\ wrec' = [wrec EXCEPT ![w] = None]
    /\ wgroup' = [wgroup EXCEPT ![w] = None]
    /\ Go(w, "idle")

-----------------------------------------------------------------------------
\* The owner's own steps.

\* POLL or TIMEOUT: OWN-CLAIM, REC-CLAIM then OWNED-PUSH.
OwnClaim(t, r) ==
    /\ Idle(t) /\ rstate[r] = "FREE"
    /\ rstate' = [rstate EXCEPT ![r] = "ARMED"]
    /\ owner' = [owner EXCEPT ![r] = Own(t)]
    /\ rgroup' = [rgroup EXCEPT ![r] = None]
    /\ frees' = [frees EXCEPT ![r] = 0]
    /\ owned' = [owned EXCEPT ![t] = <<r>> \o @]
    /\ armer' = [armer EXCEPT ![r] = None]
    /\ armHeld' = [armHeld EXCEPT ![r] = FALSE]
    /\ UNCHANGED <<held, gcount, gholder, inbox, phase, pc, wrec, wgroup,
                   taken>>

\* GROUP+ of its own record (G-ADD): a group at count 0 becomes the task's and
\* goes onto its HELD list; only the holder adds to a held group.
GroupAdd(t, r, g) ==
    /\ Idle(t) /\ rstate[r] # "FREE" /\ owner[r] = Own(t)
    /\ rgroup[r] = None
    /\ gcount[g] = 0 \/ g \in held[t]
    /\ IF gcount[g] = 0
       THEN /\ gholder' = [gholder EXCEPT ![g] = t]
            /\ held' = [held EXCEPT ![t] = @ \cup {g}]
       ELSE UNCHANGED <<gholder, held>>
    /\ gcount' = [gcount EXCEPT ![g] = @ + 1]
    /\ rgroup' = [rgroup EXCEPT ![r] = g]
    /\ UNCHANGED <<rstate, owner, frees, owned, inbox, phase, pc, wrec, wgroup,
                   taken, armer, armHeld>>

\* G-LEAVE: the count drops, and the group leaves the HELD list at 0.
Leave(t, r) ==
    LET g == rgroup[r] IN
    IF g = None THEN UNCHANGED <<rgroup, gcount, held>>
    ELSE /\ rgroup' = [rgroup EXCEPT ![r] = None]
         /\ gcount' = [gcount EXCEPT ![g] = @ - 1]
         /\ held' = IF gcount[g] = 1 THEN [held EXCEPT ![t] = @ \ {g}]
                    ELSE held

\* GROUP-: the record leaves its group and stays the task's.
GroupLeave(t, r) ==
    /\ Idle(t) /\ rstate[r] # "FREE" /\ owner[r] = Own(t)
    /\ rgroup[r] # None
    /\ Leave(t, r)
    /\ UNCHANGED <<rstate, owner, frees, owned, gholder, inbox, phase, pc,
                   wrec, wgroup, taken, armer, armHeld>>

\* ARMED->DONE in the owner's wait, CANCEL or GROUP-GIVE-BACK.
End(t, r) ==
    /\ Idle(t) /\ rstate[r] = "ARMED" /\ owner[r] = Own(t)
    /\ rstate' = [rstate EXCEPT ![r] = "DONE"]
    /\ UNCHANGED <<owner, rgroup, frees, owned, held, gcount, gholder, inbox,
                   phase, pc, wrec, wgroup, taken, armer, armHeld>>

\* AWAIT or AWAIT-ANY: TAKE, G-LEAVE then REC-FREE (OWNED-UNLINK, REC-GIVE).
Free(t, r) ==
    /\ Idle(t) /\ rstate[r] = "DONE" /\ owner[r] = Own(t)
    /\ Leave(t, r)
    /\ rstate' = [rstate EXCEPT ![r] = "FREE"]
    /\ Freed(r)
    /\ owned' = [owned EXCEPT ![t] = Unlink(@, r)]
    /\ UNCHANGED <<owner, gholder, inbox, phase, pc, wrec, wgroup, taken,
                   armer, armHeld>>

-----------------------------------------------------------------------------
\* POLL-INTO by worker w.

\* INTO-CLAIM: the record is armed with the owner pushed, on no OWNED list.
\* By (a), no POLL-INTO begins into a group whose holder is exiting or has
\* ended; POLL-INTO is into a group another task holds, so none begins into a
\* group the worker holds.
IntoClaim(w, r, g) ==
    /\ Idle(w) /\ rstate[r] = "FREE"
    /\ gcount[g] > 0 => /\ gholder[g] # w
                        /\ phase[gholder[g]] = "running"
    /\ rstate' = [rstate EXCEPT ![r] = "ARMED"]
    /\ owner' = [owner EXCEPT ![r] = Pushed(w)]
    /\ rgroup' = [rgroup EXCEPT ![r] = g]
    /\ frees' = [frees EXCEPT ![r] = 0]
    /\ wrec' = [wrec EXCEPT ![w] = r]
    /\ wgroup' = [wgroup EXCEPT ![w] = g]
    /\ armer' = [armer EXCEPT ![r] = w]
    /\ armHeld' = [armHeld EXCEPT ![r] = FALSE]
    /\ Go(w, "pin")
    /\ UNCHANGED <<owned, held, gcount, gholder, inbox, phase, taken>>

\* G-PIN raises the count while it is above 0; else REC-GIVE and
\* E-AIO-GROUP.
IntoPin(w) ==
    LET r == wrec[w]
        g == wgroup[w]
    IN
    /\ pc[w] = "pin"
    /\ IF gcount[g] > 0
       THEN /\ gcount' = [gcount EXCEPT ![g] = @ + 1]
            /\ Go(w, "push")
            /\ UNCHANGED <<rstate, frees, wrec, wgroup>>
       ELSE /\ rstate' = [rstate EXCEPT ![r] = "FREE"]
            /\ Freed(r)
            /\ Returned(w)
            /\ UNCHANGED gcount
    /\ UNCHANGED <<owner, rgroup, owned, held, gholder, inbox, phase, taken,
                   armer, armHeld>>

\* INBOX-PUSH.
IntoPush(w) ==
    LET r == wrec[w] IN
    /\ pc[w] = "push"
    /\ inbox' = [inbox EXCEPT ![wgroup[w]] = <<r>> \o @]
    /\ Go(w, "arm")
    /\ UNCHANGED <<rstate, owner, rgroup, frees, owned, held, gcount, gholder,
                   phase, wrec, wgroup, taken, armer, armHeld>>

\* The arm held: the CAS from the pushed value the worker read before its
\* push to OWNER-CONFIRMED, which fails once the holder has adopted the record
\* or another worker has claimed it again; POLL-INTO returns.
IntoArmHeld(w) ==
    LET r == wrec[w] IN
    /\ pc[w] = "arm"
    /\ owner' = [owner EXCEPT ![r] = IF @ = Pushed(w) THEN Confirmed ELSE @]
    /\ armHeld' = [armHeld EXCEPT ![r] = @ \/ armer[r] = w]
    /\ Returned(w)
    /\ UNCHANGED <<rstate, rgroup, frees, owned, held, gcount, gholder,
                   inbox, phase, taken, armer>>

\* The arm failed: no CAS, and the holder is woken; its ADOPT-OWNER finds the
\* owner pushed and arms the record. POLL-INTO returns.
IntoArmFailed(w) ==
    /\ pc[w] = "arm"
    /\ Returned(w)
    /\ UNCHANGED <<rstate, owner, rgroup, frees, owned, held, gcount, gholder,
                   inbox, phase, taken, armer, armHeld>>

-----------------------------------------------------------------------------
\* Adoption by the holder (G-ADOPT).

\* INBOX-TAKE of a group the task holds.
InboxTake(t, g) ==
    /\ Idle(t) /\ g \in held[t] /\ inbox[g] # <<>>
    /\ taken' = [taken EXCEPT ![t] = inbox[g]]
    /\ inbox' = [inbox EXCEPT ![g] = <<>>]
    /\ Go(t, "adopt")
    /\ UNCHANGED <<rstate, owner, rgroup, frees, owned, held, gcount, gholder,
                   phase, wrec, wgroup, armer, armHeld>>

\* ADOPT-OWNER of the next record taken: the owner becomes the holder,
\* whether by its CAS from the owner it read or by its store, after it read
\* OWNER-CONFIRMED or its CAS lost to the worker's; then OWNED-PUSH.
AdoptOne(t) ==
    LET r == Head(taken[t]) IN
    /\ pc[t] = "adopt"
    /\ owner' = [owner EXCEPT ![r] = Own(t)]
    /\ owned' = [owned EXCEPT ![t] = <<r>> \o @]
    /\ taken' = [taken EXCEPT ![t] = Tail(@)]
    /\ Go(t, IF Tail(taken[t]) = <<>> THEN "idle" ELSE "adopt")
    /\ UNCHANGED <<rstate, rgroup, frees, held, gcount, gholder, inbox, phase,
                   wrec, wgroup, armer, armHeld>>

-----------------------------------------------------------------------------
\* The exit of task t (SCRUB).

\* The task's run ends. By (a), no POLL-INTO into a group it holds is between
\* its claim and its return.
Exit(t) ==
    /\ Idle(t)
    /\ \A w \in Tasks, g \in held[t] : ~Into(w, g)
    /\ phase' = [phase EXCEPT ![t] = "exiting"]
    /\ UNCHANGED <<rstate, owner, rgroup, frees, owned, held, gcount, gholder,
                   inbox, pc, wrec, wgroup, taken, armer, armHeld>>

\* GROUPS-RELEASE of one held group: INBOX-DRAIN makes each unadopted record
\* the task's and pushes it onto its OWNED list, then the count goes to 0.
Release(t, g) ==
    /\ phase[t] = "exiting" /\ g \in held[t]
    /\ owner' = [r \in Recs |-> IF r \in Range(inbox[g]) THEN Own(t)
                                ELSE owner[r]]
    /\ owned' = [owned EXCEPT ![t] = Rev(inbox[g]) \o @]
    /\ inbox' = [inbox EXCEPT ![g] = <<>>]
    /\ gcount' = [gcount EXCEPT ![g] = 0]
    /\ held' = [held EXCEPT ![t] = @ \ {g}]
    /\ UNCHANGED <<rstate, rgroup, frees, gholder, phase, pc, wrec, wgroup,
                   taken, armer, armHeld>>

\* The walk over the OWNED list: SCRUB-ONE frees the head, the next read
\* first.
Walk(t) ==
    LET r == Head(owned[t]) IN
    /\ phase[t] = "exiting" /\ held[t] = {} /\ owned[t] # <<>>
    /\ rstate' = [rstate EXCEPT ![r] = "FREE"]
    /\ Freed(r)
    /\ owned' = [owned EXCEPT ![t] = Tail(@)]
    /\ UNCHANGED <<owner, rgroup, held, gcount, gholder, inbox, phase, pc,
                   wrec, wgroup, taken, armer, armHeld>>

\* SCRUB returns and the task has ended.
Ended(t) ==
    /\ phase[t] = "exiting" /\ held[t] = {} /\ owned[t] = <<>>
    /\ phase' = [phase EXCEPT ![t] = "ended"]
    /\ UNCHANGED <<rstate, owner, rgroup, frees, owned, held, gcount, gholder,
                   inbox, pc, wrec, wgroup, taken, armer, armHeld>>

AllEnded == \A t \in Tasks : phase[t] = "ended"

\* Once every task has ended nothing moves; this step keeps TLC's deadlock
\* check for any other state with no step.
Done == AllEnded /\ UNCHANGED vars

Step(t) ==
    \/ IntoPin(t) \/ IntoPush(t) \/ IntoArmHeld(t) \/ IntoArmFailed(t)
    \/ AdoptOne(t)
    \/ Exit(t) \/ Walk(t) \/ Ended(t)
    \/ \E g \in Groups : InboxTake(t, g) \/ Release(t, g)
    \/ \E r \in Recs :
        \/ OwnClaim(t, r) \/ GroupLeave(t, r) \/ End(t, r) \/ Free(t, r)
        \/ \E g \in Groups : GroupAdd(t, r, g) \/ IntoClaim(t, r, g)

Next == (\E t \in Tasks : Step(t)) \/ Done

Spec == Init /\ [][Next]_vars

\* Tasks are interchangeable, and so are records: no liveness is checked.
Perms == Permutations(Tasks) \cup Permutations(Recs)

-----------------------------------------------------------------------------
\* Invariants

\* A record not FREE is on exactly its owner's OWNED list, once, and on no
\* inbox; unless it is a POLL-INTO record not yet adopted, which is on its
\* group's inbox once and on no OWNED list, or, between INTO-CLAIM and
\* INBOX-PUSH or between INBOX-TAKE and ADOPT-OWNER, in the worker's or the
\* holder's hands alone.
OnOwnersList ==
    \A r \in Recs : rstate[r] # "FREE" =>
        LET o == owner[r]
            onInbox == {g \in Groups : Count(inbox[g], r) > 0}
            inHand == \/ \E w \in Tasks : pc[w] \in {"pin", "push"}
                                          /\ wrec[w] = r
                      \/ \E h \in Tasks : r \in Range(taken[h])
        IN
        IF o.k = "task"
        THEN /\ \A t \in Tasks :
                    Count(owned[t], r) = IF t = o.t THEN 1 ELSE 0
             /\ onInbox = {}
             /\ ~inHand
        ELSE /\ o.k \in {"pushed", "confirmed"}
             /\ \A t \in Tasks : Count(owned[t], r) = 0
             /\ \/ /\ onInbox = {rgroup[r]}
                   /\ Count(inbox[rgroup[r]], r) = 1
                   /\ ~inHand
                \/ onInbox = {} /\ inHand

\* No record is freed twice in one claim.
FreedOnce == \A r \in Recs : frees[r] <= 1

\* Once every task has ended, every record is FREE and every inbox empty.
NoneHeldAtEnd ==
    AllEnded =>
        /\ \A r \in Recs : rstate[r] = "FREE"
        /\ \A g \in Groups : inbox[g] = <<>>

\* A record whose owner is OWNER-CONFIRMED had the arm of the worker that
\* claimed it hold: else ADOPT-OWNER answers false, the holder never arms it,
\* and it never ends.
ConfirmedArmed == \A r \in Recs : owner[r] = Confirmed => armHeld[r]
=============================================================================
