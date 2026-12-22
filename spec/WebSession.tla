----------------------------- MODULE WebSession -----------------------------
(* The renewal of the WEB-SESSION records (src/lib/net/web-session.f) of   *)
(* one name, a kind and a digest, across the connection tasks that look    *)
(* the name up, and the name's file in the store. A sign-in's name is      *)
(* never reused; a link's is, when its key is linked again, so a make may  *)
(* link a new record of the name while an older one is held, asking or     *)
(* waited for. LINKED gives every record it links the next serial          *)
(* (NEXT-SERIAL), and an ask's end acts only on the record of the serial   *)
(* it found, a wait on that record or, by a new look, a later one. A guard *)
(* (ADMISSION) looks the name up under TABLE-LOCK (HELD): a fresh record   *)
(* admits; a stale one asking another guard's renewal is admitted by       *)
(* WAITED while its access token is unexpired, else WAITED makes the guard *)
(* a waiter of the record's serial and round; a stale settled one with no  *)
(* refresh token is dropped; one with a refresh token is made asking by    *)
(* CLAIMED, which makes the guard the renewer of its serial. The renewer,  *)
(* in RENEWAL-OF, saves the record again first when it is behind           *)
(* (RESAVED), so its file holds the refresh token the ask presents unless  *)
(* that write fails, then asks the issuer holding no lock                  *)
(* (BEARER:REFRESH). On success RENEWED, under TABLE-LOCK, puts the new    *)
(* tokens in the name's record when it is held with that serial, and only  *)
(* then does SAVED write its file, marking the record current, or behind   *)
(* when the write throws; on E-REJECTED SERIAL-REVOKED, under STORE-LOCK,  *)
(* ends the record (REVOKING) when SERIAL-HELD? finds it held with that    *)
(* serial; any other end (E-TRANSFER, E-UNAVAILABLE, E-RESPONSE, another   *)
(* throw, or a halt that HTTP:STOP's kill serves inside the ask) puts      *)
(* nothing. However the ask ends, RENEWAL-OF's finally takes TABLE-LOCK    *)
(* once more, settles the record when it is held with that serial          *)
(* (SETTLED), in its next round, and, whatever it found, wakes every       *)
(* parked waiter (WOKEN). GUARD-OF then answers an admitted ask; after an  *)
(* absent or unavailable one, when SERIAL-HELD? finds the record of its    *)
(* serial no longer held, it looks at the name again as a new request      *)
(* does, else it answers 503. A waiter (AWAIT, by BEARER's PARKED-UNTIL)   *)
(* links itself among the parked waiters under TABLE-LOCK (PARK); then, at *)
(* its loop's head, it serves a halt (0 TASK:HALT-UNWIND), and parks in    *)
(* TASK:WAIT while, under TABLE-LOCK (ROUND-OVER?), the record of its      *)
(* serial is held in the round it was found in. However it leaves, its     *)
(* finally unlinks it under TABLE-LOCK (UNPARK), and a halted waiter ends  *)
(* there; else, in one more hold, LOOKED drops an idle record, AWAITED     *)
(* looks at a later record of the name as a new request does (LOOKED-AT),  *)
(* or admits by the token of the record of its serial while it is          *)
(* unexpired and answers 503 after: a waiter never claims the record of    *)
(* its serial. The round is modelled as over, whether a settle of the held *)
(* record came since the waiter found it, and a wake as the one hint a     *)
(* task's park keeps until a TASK:WAIT takes it, TASK:WAKE's or            *)
(* TASK:HALT's alike. No PAUSE lies between CLAIMED and RENEWAL-OF's       *)
(* finally, and none inside its cleanup (TASK:GET is an OS mutex), so no   *)
(* halt skips the settle. Any guard may drop a sign-in's record at any     *)
(* time: END, HELD's drop of an idle one, or a callback's SWEPT. A link is *)
(* never idle, so only END's drop, and CLAIMED's of a stale one with no    *)
(* refresh token, reach it.                                                *)
(*                                                                         *)
(* The store. A make (KEPT) holds STORE-LOCK across FILED: it writes the   *)
(* new record's file over the name's, then under TABLE-LOCK DROPPED takes  *)
(* out any held record of the name and LINKED links the new one. A write   *)
(* that throws leaves the old file, or the new one renamed in place with   *)
(* its sync failed, on the disk or not; REVOKING then removes the file and *)
(* drops a held record of the name, KEPT frees the new one and the throw   *)
(* goes on. A save takes STORE-LOCK, reads the name's record under         *)
(* TABLE-LOCK and writes only while one is held; a write that throws       *)
(* leaves the old file, or the new one in place with its sync failed, on   *)
(* the disk or not, as a make's does, and marks the record behind. A look  *)
(* that would admit a record behind first saves it again (GUARD-OF's       *)
(* RESAVED), and so does a renewer before its ask (RENEWAL-OF's): under    *)
(* STORE-LOCK it reads and writes the record only while it is still        *)
(* behind, so parallel looks write it once. END takes STORE-LOCK, removes  *)
(* the file, then takes the record out under TABLE-LOCK; a rejected        *)
(* refresh does the same once SERIAL-HELD?, under STORE-LOCK, finds the    *)
(* record of its serial held. HELD takes an idle record, or a stale one    *)
(* with no refresh token, out under TABLE-LOCK, then FORGOTTEN, under      *)
(* STORE-LOCK, removes the name's file while no record of the name is      *)
(* held: a make linked since owns it. A sweep, holding STORE-LOCK, takes   *)
(* the idle records out under TABLE-LOCK (SWEPT), then removes their files *)
(* (CLEARED-OUT). STORE-LOCK is taken before TABLE-LOCK, never under it.   *)
(* The store's directory is modelled as the process sees it (file) and as  *)
(* the disk holds it (disk): an unlink changes the first, a sync makes the *)
(* second equal, and a power loss makes the first equal the second. A      *)
(* removal (UNFILED) ends with the file unlinked and the directory synced, *)
(* or found absent, and then synced only while UNSYNCED says the last sync *)
(* failed, or it fails, its unlink or its sync, and is logged; a failed    *)
(* one throws in REVOKED once the record is dropped, so END answers 500    *)
(* and keeps the cookie. A restart loses every task, the memory and the    *)
(* locks, and keeps the files as seen, or after a power loss as the disk   *)
(* holds them; START reads each file back, links its record with the next  *)
(* serial, then syncs the directory. UNSYNCED is the store's: another      *)
(* name's removal sets it when its sync fails, which only adds a sync      *)
(* here, and clears it when its sync passes, which makes this name's       *)
(* unlink durable too, so no such step is modelled. That rests on two      *)
(* premises: a directory sync that passes makes every earlier change to    *)
(* that directory durable, even after an earlier sync of it failed, which  *)
(* journaling filesystems give and POSIX does not promise (spec/README.md, *)
(* WebSession); and no writer of the store is outside this process. Each   *)
(* TABLE-LOCK hold is one step: no TABLED body waits, takes a lock or      *)
(* touches a file. FORGOTTEN's hold of STORE-LOCK                          *)
(* is one step too: it only asks HELD? and removes a file, and every other *)
(* writer of a file holds STORE-LOCK. SERIAL-REVOKED's SERIAL-HELD? is a   *)
(* step of its own: a guard may drop the record before it or after it,     *)
(* though no make links one while STORE-LOCK is held.                      *)
(*                                                                         *)
(* A sign-in is named by the SHA-256 of a random id, so a dropped one is   *)
(* held again only by a restart that reads its file. With Links FALSE no   *)
(* make reuses the name; with Links TRUE, as for a link, up to Makes makes *)
(* link records of it, one after another. A link's make, OAUTH-LINK's      *)
(* callback, and its look, OAUTH-LINK:TOKEN, call FILED and HELD as KEPT   *)
(* and ADMISSION do, and OAUTH-LINK:DROP is END's REVOKED, DROP-REJECTED   *)
(* that or nothing. A record's serial is modelled by its make's count,     *)
(* which its file keeps: the code links a file's record with a new serial  *)
(* at START, but a restart loses every task and every serial a task        *)
(* carried, so the count, distinct for each record linked since, stands    *)
(* for it. A settle of another name wakes this name's parked waiters too   *)
(* (Foreign), which only sends them back to ROUND-OVER?. A TASK:HALT may   *)
(* reach a waiter at any step of its loop (Halt). Time is not modelled: a  *)
(* fresh record may go stale, and a stale one's access token expire, at    *)
(* any step, and RENEWED makes it fresh. Bounds: the tasks Tasks names,    *)
(* Makes makes, and two values of the tokens: a file failed saves leave    *)
(* more than one change behind may hold the record's tokens again, and     *)
(* behind still marks it; each make's record starts with the same tokens,  *)
(* its file told apart by its make.                                        *)
(*                                                                         *)
(* Mutant names the one piece of the code a mutant's config takes out, or  *)
(* "none" for the model; each switch below is TRUE but in its mutant.      *)
EXTENDS Naturals, FiniteSets, TLC

CONSTANTS Tasks, Links, Makes, Mutant

ASSUME /\ Tasks # {}
       /\ Links \in BOOLEAN
       /\ Makes \in Nat \ {0}
       /\ Mutant \in {"none", "reject", "forget", "wake", "wait", "settle",
                      "faildrop", "noresave", "claimresave", "unlocked",
                      "dropfirst", "failok", "nosync", "linkfirst", "unfair",
                      "reclaim", "round", "await", "current",
                      "retry", "stays", "hang", "early", "halt"}

(* SERIAL-HELD?'s serial compare, which leaves HELD?.                      *)
RejectCompare == Mutant # "reject"
(* FORGOTTEN's HELD?.                                                      *)
ForgetCheck == Mutant # "forget"
(* SETTLED's WOKEN whatever it found; without it, a wake only when it      *)
(* settled its record.                                                     *)
WakeAlways == Mutant # "wake"
(* ROUND-OVER?'s serial compare.                                           *)
WaitCompare == Mutant # "wait"
(* SETTLED's serial compare.                                               *)
SettleCompare == Mutant # "settle"
(* FILED's drop of a held record of the name after its write threw.        *)
FailedDrop == Mutant # "faildrop"
(* GUARD-OF's RESAVED of a record behind before a look admits it.          *)
Resaves == Mutant # "noresave"
(* RENEWAL-OF's RESAVED of a record behind before its renewer asks.        *)
ClaimResaves == Mutant # "claimresave"
(* STORED around a save's read and write.                                  *)
SaveLocks == Mutant # "unlocked"
(* REVOKED's UNFILED before its DROPPED; without it, END drops the record  *)
(* first and removes the file after.                                       *)
RemoveFirst == Mutant # "dropfirst"
(* REVOKED's throw after a failed removal; without it, END answers         *)
(* success.                                                                *)
FailedGone == Mutant # "failok"
(* UNFILED's sync of an absent file while UNSYNCED is set.                 *)
AbsentSyncs == Mutant # "nosync"
(* FILED's write before its LINKED; without it, a make links first.        *)
WriteFirst == Mutant # "linkfirst"
(* FORGOTTEN running on once begun; without it, it may never run.          *)
ForgetFair == Mutant # "unfair"
(* WAITED's making the guard a waiter once the token is expired; without   *)
(* it, it claims the record another guard renews, as CLAIMED does a        *)
(* settled one.                                                            *)
WaitsExpired == Mutant # "reclaim"
(* SETTLED's move of the record to its next round.                         *)
NextRound == Mutant # "round"
(* AWAITED's serial compare; without it, the last look takes the record of *)
(* the serial waited on as LOOKED-AT does.                                 *)
AwaitCompare == Mutant # "await"
(* SAVE-HELD's mark of a record behind by WRITTEN's code; without it, the  *)
(* record is marked current whatever the write did.                        *)
MarksBehind == Mutant # "current"
(* SAVING's throw of a failed write; without it, SAVED writes again until  *)
(* the write passes.                                                       *)
SaveThrows == Mutant # "retry"
(* BEARER's bound on the token endpoint's answer; without it, an ask may   *)
(* never end.                                                              *)
AskEnds == Mutant # "stays"
(* PARKED-UNTIL's leaving its loop once ROUND-OVER? answers the round      *)
(* over; without it, the waiter stays at ROUND-OVER?.                      *)
LoopEnds == Mutant # "hang"
(* ROUND-OVER?'s answer that the round is not over; without it,            *)
(* PARKED-UNTIL leaves its loop at its first check.                        *)
RoundWaits == Mutant # "early"
(* PARKED-UNTIL's 0 TASK:HALT-UNWIND at its loop's head; without it, a     *)
(* halted waiter parks again while its round is open.                      *)
HaltServed == Mutant # "halt"

(* The tasks' permutations, for the safety configs' SYMMETRY: no step      *)
(* tells one task from another.                                            *)
Perms == Permutations(Tasks)

(* sess: the name's newest record is new (not yet linked: no make has      *)
(* filed one, or one is filing it), held in the table, ended (END answered *)
(* that it was, or a rejected refresh ended it with its file), or gone     *)
(* (dropped idle or stale, or by an END or a rejected refresh whose        *)
(* removal failed, or by a make whose write threw, or its make failed or   *)
(* was lost, or a restart found no file). serial: the held record's        *)
(* serial, or the last one held; 0 before any. made: the makes begun, the  *)
(* last one's count the serial its record takes. renewal: its renewal      *)
(* field. behind: its file field, behind once a write of its file threw.   *)
(* age: fresh, stale (epoch-seconds >= since + life), or expired (stale    *)
(* and epoch-seconds >= since + expires_in, so UNEXPIRED? is false).       *)
(* refresh: it holds a refresh token. pc: what each task is doing:         *)
(*   idle       between guards                                             *)
(*   asking     the ask out, no lock held                                  *)
(*   applying   REFRESH answered tokens, RENEWED to run                    *)
(*   saving     SAVED to take STORE-LOCK                                   *)
(*   reading    STORE-LOCK held, HELD-TEXT? to run                         *)
(*   writing    STORE-LOCK held, WRITTEN to run                            *)
(*   dropping   E-REJECTED thrown, SERIAL-REVOKED to take STORE-LOCK       *)
(*   revoking   STORE-LOCK held, SERIAL-HELD? to run                       *)
(*   rejecting  in its REVOKING, STORE-LOCK held, UNFILED to run           *)
(*   parting    in its REVOKING, STORE-LOCK held, DROPPED to run           *)
(*   settling   the finally's SETTLED to run, the ask admitted or thrown   *)
(*   missing    the same, the ask answered absent                          *)
(*   failing    the same, the ask answered unavailable                     *)
(*   asked      settled, absent or unavailable, GUARD-OF's SERIAL-HELD? to *)
(*              run                                                        *)
(*   reasking   its record no longer held, the look a new request makes to *)
(*              run                                                        *)
(*   ending     in END's REVOKED, STORE-LOCK held, UNFILED to run          *)
(*   leaving    in END's REVOKED, STORE-LOCK held, DROPPED to run          *)
(*   burying    HELD dropped the record, FORGOTTEN to run                  *)
(*   filing     a make holding STORE-LOCK, the new file to write           *)
(*   linking    its file written, DROPPED and LINKED to run                *)
(*   unmaking   its write threw, in REVOKING, UNFILED to run               *)
(*   undoing    in that REVOKING, STORE-LOCK held, DROPPED to run          *)
(*   sweeping   another name's sign-in holding STORE-LOCK, this record     *)
(*              taken out by SWEPT, CLEARED-OUT to run                     *)
(*   parking    WAITED made it a waiter, PARKED-UNTIL's PARK to run        *)
(*   checking   parked, at PARKED-UNTIL's loop head: the halt to serve,    *)
(*              else ROUND-OVER? to run                                    *)
(*   waiting    parked, its round open, TASK:WAIT to take a hint           *)
(*   unparking  out of the loop, its round over or halted, UNPARK to run   *)
(*   woken      its renewal over, AWAIT's last look to run                 *)
(*   resaving   a look found the record behind, or claimed it, RESAVED to  *)
(*              take STORE-LOCK                                            *)
(*   rereading  STORE-LOCK held, BEHIND-TEXT? to run                       *)
(*   rewriting  STORE-LOCK held, WRITTEN to run                            *)
(* claimed: the serial each renewer's CLAIMED found, kept until asked's    *)
(* SERIAL-HELD?, 0 for none. tokens:                                       *)
(* the record's tokens, changed each time RENEWED writes them. file: the   *)
(* make and tokens the name's file holds, or NoFile when no file stands,   *)
(* as the process sees the directory. disk: the same as the disk holds it. *)
(* left: the last removal failed, leaving the file or its unlink unsynced. *)
(* unsynced: UNSYNCED, the store's last sync failed. cookie: a browser was *)
(* given the name's cookie, or a link's owner its key, which a guard's or  *)
(* END's request carries; a copy of it outlives a sign-out. store: the     *)
(* task holding STORE-LOCK, or none. snap: the make and tokens a save read *)
(* into PLAIN, which STORE-LOCK guards, or NoFile when cut to 0. hint: for *)
(* each task, the wake its park keeps until a TASK:WAIT takes it. halted:  *)
(* for each waiter, a TASK:HALT has reached it and its loop has not yet    *)
(* left; FALSE outside a wait. over: for each task, a settle of the held   *)
(* record has come since WAITED found it, so the round it was found in has *)
(* passed; FALSE outside a wait. waited: the serial each waiter's WAITED   *)
(* found, 0 outside a wait.                                                *)
VARIABLES sess, serial, made, renewal, age, refresh, cookie, pc, claimed,
          tokens, file, disk, left, unsynced, store, snap, hint, halted,
          over, waited, behind
vars == <<sess, serial, made, renewal, age, refresh, cookie, pc, claimed,
          tokens, file, disk, left, unsynced, store, snap, hint, halted,
          over, waited, behind>>

(* The variables only WAITED, a waiter, a halt, a settle and a restart     *)
(* change.                                                                 *)
wait == <<hint, halted, over, waited>>

(* The name's record but its sess.                                         *)
rec == <<serial, made, renewal, age, refresh, cookie, tokens, behind>>

(* Strings, since TLC cannot compare a number with "none"; a file is a     *)
(* make's count and tokens, and NoFile none.                               *)
Values == {"a", "b"}
Other(v) == IF v = "a" THEN "b" ELSE "a"
NoFile == <<0, "none">>
Files == {NoFile} \cup ((1..Makes) \X Values)

(* The phases of a renewal, from CLAIMED to SETTLED.                       *)
Renewing == {"asking", "applying", "saving", "reading", "writing",
             "dropping", "revoking", "rejecting", "parting", "settling",
             "missing", "failing"}

(* The phases of RENEWAL-OF's finally, by what the ask answered.           *)
Settling == {"settling", "missing", "failing"}

(* After the finally, GUARD-OF's check of the record of its serial, then   *)
(* its look again.                                                         *)
Asked == {"asked", "reasking"}

(* The phases of a save.                                                   *)
Saving == {"saving", "reading", "writing"}

(* The phases of a look's save of a record behind.                         *)
Resaving == {"resaving", "rereading", "rewriting"}

(* REVOKING between its two steps.                                         *)
Between == {"leaving", "parting", "undoing"}

(* The phases of a drop with a step still to run.                          *)
Dropping == {"burying", "sweeping", "ending", "rejecting"} \cup Between

(* A make's new file written, or its write thrown, its record not yet      *)
(* linked nor the file removed.                                            *)
Making == {"linking", "unmaking"}

(* The phases of a waiter, from WAITED to AWAIT's last look.               *)
Waiting == {"parking", "checking", "waiting", "unparking", "woken"}

(* The phases of a waiter in PARKED-UNTIL's loop, from WAITED to the check *)
(* that leaves it.                                                         *)
Looping == {"parking", "checking", "waiting"}

(* The waiters PARKED links: those inside PARKED-UNTIL's finally.          *)
Linked == {t \in Tasks : pc[t] \in {"checking", "waiting", "unparking"}}

(* Every linked waiter woken: its park keeps the hint.                     *)
Wake == hint' = [u \in Tasks |-> hint[u] \/ u \in Linked]

Doing(phases) == \E t \in Tasks : pc[t] \in phases

(* The renewers of the serial's record, its RESAVED before the ask        *)
(* included.                                                               *)
Asks(s) == {t \in Tasks : pc[t] \in Renewing \cup Resaving /\ claimed[t] = s}

Init ==
    /\ sess = "new"
    /\ serial = 0
    /\ made = 0
    /\ renewal = "settled"
    /\ age = "fresh"
    /\ refresh = FALSE
    /\ cookie = Links
    /\ pc = [t \in Tasks |-> "idle"]
    /\ claimed = [t \in Tasks |-> 0]
    /\ tokens = "a"
    /\ file = NoFile
    /\ disk = NoFile
    /\ left = FALSE
    /\ unsynced = FALSE
    /\ store = "none"
    /\ snap = NoFile
    /\ hint = [t \in Tasks |-> FALSE]
    /\ halted = [t \in Tasks |-> FALSE]
    /\ over = [t \in Tasks |-> FALSE]
    /\ waited = [t \in Tasks |-> 0]
    /\ behind = FALSE

(* UNFILED, under STORE-LOCK, in order: the file unlinked, or absent after *)
(* a failed sync, and the directory synced; the same, the sync failing;    *)
(* the file absent and no sync owed, so none made; or the unlink failing.  *)
Remove ==
    \/ /\ file # NoFile \/ unsynced
       /\ file' = NoFile
       /\ \/ /\ disk' = NoFile
             /\ left' = FALSE
             /\ unsynced' = FALSE
          \/ /\ left' = TRUE
             /\ unsynced' = TRUE
             /\ UNCHANGED disk
    \/ /\ file = NoFile /\ (~unsynced \/ ~AbsentSyncs)
       /\ left' = FALSE
       /\ UNCHANGED <<file, disk, unsynced>>
    \/ /\ left' = TRUE
       /\ UNCHANGED <<file, disk, unsynced>>

(* ---- A make: KEPT REDEEM, holding no lock, is not modelled. STORED      *)
(* takes STORE-LOCK around FILED. Without Links only the first make of the *)
(* name runs.                                                              *)
SignIn(t) ==
    /\ pc[t] = "idle"
    /\ made < Makes
    /\ Links \/ sess = "new"
    /\ store = "none"
    /\ store' = t
    /\ made' = made + 1
    /\ pc' = [pc EXCEPT ![t] = IF WriteFirst THEN "filing" ELSE "linking"]
    /\ UNCHANGED <<sess, serial, renewal, age, refresh, cookie, claimed,
                   tokens, file, disk, left, unsynced, snap, behind>>
    /\ UNCHANGED wait

(* FILED's TEXT-OF and WRITTEN: FS:ATOMIC-WRITE-PRIVATE writes the file    *)
(* whole, renames it over the old one and syncs the directory. A write     *)
(* that throws leaves the old file, or the new one in place whose sync     *)
(* failed, on the disk or not; FILED's REVOKING follows.                   *)
File(t) ==
    /\ pc[t] = "filing"
    /\ \/ /\ file' = <<made, "a">>
          /\ disk' = <<made, "a">>
          /\ pc' = [pc EXCEPT ![t] = IF WriteFirst THEN "linking" ELSE "idle"]
          /\ store' = IF WriteFirst THEN store ELSE "none"
       \/ /\ \/ UNCHANGED <<file, disk>>
             \/ /\ file' = <<made, "a">>
                /\ disk' \in {disk, <<made, "a">>}
          /\ pc' = [pc EXCEPT ![t] = "unmaking"]
          /\ UNCHANGED store
    /\ UNCHANGED <<sess, rec, claimed, left, unsynced, snap>>
    /\ UNCHANGED wait

(* FILED's TABLED DROPPED, SWEPT and LINKED, CLEARED-OUT, then STORED      *)
(* releases STORE-LOCK. DROPPED takes out the held record of the name, and *)
(* LINKED links the new one, settled, with the make's count as its serial. *)
(* SWEPT takes only other, idle records here; Sweep is another sign-in's,  *)
(* for this record. The new record is fresh: KEPT rejects one stale at     *)
(* once with no refresh token.                                             *)
Link(t) ==
    /\ pc[t] = "linking"
    /\ sess' = "held"
    /\ serial' = made
    /\ renewal' = "settled"
    /\ age' = "fresh"
    /\ refresh' \in BOOLEAN
    /\ tokens' = "a"
    /\ cookie' = TRUE
    /\ behind' = FALSE
    /\ store' = IF WriteFirst THEN "none" ELSE store
    /\ pc' = [pc EXCEPT ![t] = IF WriteFirst THEN "idle" ELSE "filing"]
    /\ UNCHANGED <<made, claimed, file, disk, left, unsynced, snap>>
    /\ UNCHANGED wait

(* GIVEN answers a record behind, which GUARD-OF saves again (RESAVED)     *)
(* before it admits; with Resaves FALSE it admits at once.                 *)
Resave == behind /\ Resaves

(* ---- Steps under TABLE-LOCK, each one hold HELD: absent, fresh and      *)
(* WAITED with the access token unexpired move nothing; WAITED with it     *)
(* expired makes the guard a waiter of the record's serial and of the      *)
(* round it is in, PARKED-UNTIL's PARK to follow; CLAIMED drops a record   *)
(* with no refresh token, ADMISSION's FORGOTTEN to follow, else makes it   *)
(* asking and this guard the renewer of its serial. AWAIT's last look on a *)
(* later record (Woken), and a renewer's look again (Reask), take the same *)
(* look inside the request the cookie came with, the serial waited on      *)
(* forgotten. A look that admits a record behind goes on to RESAVED unless *)
(* Resaves is FALSE, and one that claims a record to RESAVED before its    *)
(* ask unless ClaimResaves is FALSE.                                       *)
LookAt(t) ==
    /\ over' = [over EXCEPT ![t] = FALSE]
    /\ IF sess # "held" \/ age = "fresh"
          \/ (renewal = "asking" /\ age = "stale")
          THEN /\ pc' = [pc EXCEPT ![t] = IF sess = "held" /\ Resave
                                             THEN "resaving" ELSE "idle"]
               /\ waited' = [waited EXCEPT ![t] = 0]
               /\ UNCHANGED <<sess, rec, claimed, file, disk, left,
                              unsynced, store, snap, hint, halted>>
       ELSE IF renewal = "asking" /\ WaitsExpired
          THEN /\ waited' = [waited EXCEPT ![t] = serial]
               /\ pc' = [pc EXCEPT ![t] = "parking"]
               /\ UNCHANGED <<sess, rec, claimed, file, disk, left,
                              unsynced, store, snap, hint, halted>>
       ELSE IF ~refresh
          THEN /\ sess' = "gone"
               /\ pc' = [pc EXCEPT ![t] = "burying"]
               /\ waited' = [waited EXCEPT ![t] = 0]
               /\ UNCHANGED <<rec, claimed, file, disk, left, unsynced,
                              store, snap, hint, halted>>
       ELSE /\ renewal' = "asking"
            /\ claimed' = [claimed EXCEPT ![t] = serial]
            /\ pc' = [pc EXCEPT ![t] = IF ClaimResaves
                                          THEN "resaving" ELSE "asking"]
            /\ waited' = [waited EXCEPT ![t] = 0]
            /\ UNCHANGED <<sess, serial, made, age, refresh, cookie, tokens,
                           behind, file, disk, left, unsynced, store, snap,
                           hint, halted>>

Look(t) == pc[t] = "idle" /\ cookie /\ LookAt(t)

Reask(t) == pc[t] = "reasking" /\ LookAt(t)

(* HELD's drop of an idle sign-in, ADMISSION's FORGOTTEN to follow.        *)
Drop(t) ==
    /\ ~Links
    /\ pc[t] = "idle"
    /\ cookie
    /\ sess = "held"
    /\ sess' = "gone"
    /\ pc' = [pc EXCEPT ![t] = "burying"]
    /\ UNCHANGED <<rec, claimed, file, disk, left, unsynced, store, snap>>
    /\ UNCHANGED wait

(* SWEPT in another sign-in's FILED: this record, idle, taken out under    *)
(* TABLE-LOCK. STORE-LOCK, held since that FILED began, is taken here:     *)
(* nothing FILED does before touches this record or its file.              *)
Sweep(t) ==
    /\ ~Links
    /\ pc[t] = "idle"
    /\ store = "none"
    /\ sess = "held"
    /\ sess' = "gone"
    /\ store' = t
    /\ pc' = [pc EXCEPT ![t] = "sweeping"]
    /\ UNCHANGED <<rec, claimed, file, disk, left, unsynced, snap>>
    /\ UNCHANGED wait

(* CLEARED-OUT, holding STORE-LOCK and no TABLE-LOCK, then STORED releases *)
(* STORE-LOCK. It unlinks every swept record's file, then syncs once for   *)
(* them all: the unlinks and the sync of the others are another name's     *)
(* removal, which the header says needs no step. A failed unlink or sync   *)
(* goes no further than its log line: nobody was told the record ended.    *)
Clear(t) ==
    /\ pc[t] = "sweeping"
    /\ Remove
    /\ store' = "none"
    /\ pc' = [pc EXCEPT ![t] = "idle"]
    /\ UNCHANGED <<sess, rec, claimed, snap>>
    /\ UNCHANGED wait

(* RENEWED: LINK-OF finds the name's record, or none. Admitted, when one   *)
(* is held with the claimed serial, and REFRESHED goes on to SAVED; else   *)
(* absent, and RENEWAL-OF's finally follows.                               *)
Apply(t) ==
    /\ pc[t] = "applying"
    /\ IF sess = "held" /\ serial = claimed[t]
          THEN /\ tokens' = Other(tokens)
               /\ age' = "fresh"
               /\ pc' = [pc EXCEPT ![t] = "saving"]
          ELSE /\ pc' = [pc EXCEPT ![t] = "missing"]
               /\ UNCHANGED <<tokens, age>>
    /\ UNCHANGED <<sess, serial, made, renewal, refresh, cookie, claimed,
                   behind, file, disk, left, unsynced, store, snap>>
    /\ UNCHANGED wait

(* SETTLED, in RENEWAL-OF's finally: the record, when held with the        *)
(* claimed serial, settled in its next round, so the round each waiter     *)
(* found has passed; then, whatever it found, WOKEN wakes every parked     *)
(* waiter. GUARD-OF answers an admitted ask, and a thrown one throws on;   *)
(* an absent or unavailable one goes on to SERIAL-HELD?.                   *)
Settle(t) ==
    /\ pc[t] \in Settling
    /\ LET own == sess = "held" /\ (serial = claimed[t] \/ ~SettleCompare) IN
          /\ renewal' = IF own THEN "settled" ELSE renewal
          /\ over' = IF own /\ NextRound
                        THEN [u \in Tasks |->
                                 \/ over[u]
                                 \/ pc[u] \in Looping]
                        ELSE over
          /\ IF own \/ WakeAlways THEN Wake ELSE UNCHANGED hint
    /\ LET done == pc[t] = "settling"
       IN /\ claimed' = IF done THEN [claimed EXCEPT ![t] = 0] ELSE claimed
          /\ pc' = [pc EXCEPT ![t] = IF done THEN "idle" ELSE "asked"]
    /\ UNCHANGED <<sess, serial, made, age, refresh, cookie, tokens, behind,
                   file, disk, left, unsynced, store, snap, halted,
                   waited>>

(* GUARD-OF's SERIAL-HELD?, one hold: the record of the claimed serial     *)
(* held keeps the ask's answer, 503, since an absent ask leaves none; else *)
(* the look a new request makes, which Reask takes.                        *)
AskedHeld(t) ==
    /\ pc[t] = "asked"
    /\ pc' = [pc EXCEPT ![t] = IF sess = "held" /\ serial = claimed[t]
                                  THEN "idle" ELSE "reasking"]
    /\ claimed' = [claimed EXCEPT ![t] = 0]
    /\ UNCHANGED <<sess, rec, file, disk, left, unsynced, store, snap>>
    /\ UNCHANGED wait

(* A settle of another name: its WOKEN wakes every parked waiter, this     *)
(* name's included, and no round of this name's record passes.             *)
Foreign ==
    /\ Linked # {}
    /\ Wake
    /\ UNCHANGED <<sess, rec, pc, claimed, file, disk, left, unsynced,
                   store, snap, halted, over, waited>>

(* A TASK:HALT of a waiter in PARKED-UNTIL's loop: HALT leaves the hint in *)
(* its park (task.f's PARK-HINT), so a TASK:WAIT returns, and the loop's   *)
(* head serves it. A halt of a task elsewhere is served at its next PAUSE, *)
(* outside a wait, and is left out but for Restart's, HTTP:STOP's halt of  *)
(* every task.                                                             *)
(* The request and its hint are one step here: between them the code may   *)
(* hold a halted waiter blocked for a moment, its hint about to be posted. *)
Halt(t) ==
    /\ pc[t] \in Looping
    /\ ~halted[t]
    /\ halted' = [halted EXCEPT ![t] = TRUE]
    /\ hint' = [hint EXCEPT ![t] = TRUE]
    /\ UNCHANGED <<sess, rec, pc, claimed, file, disk, left, unsynced,
                   store, snap, over, waited>>

(* ---- A waiter: PARKED-UNTIL's PARK, one hold, links it among the parked *)
(* waiters.                                                                *)
Park(t) ==
    /\ pc[t] = "parking"
    /\ pc' = [pc EXCEPT ![t] = "checking"]
    /\ UNCHANGED <<sess, rec, claimed, file, disk, left, unsynced, store,
                   snap, hint, halted, over, waited>>

(* PARKED-UNTIL's loop head: 0 TASK:HALT-UNWIND serves a halt, the loop's  *)
(* finally to follow; else ROUND-OVER?, one hold: the record of the serial *)
(* the waiter found, held in the round it was found in, sends it to        *)
(* TASK:WAIT; none held, another serial's, or settled since, ends the      *)
(* loop.                                                                   *)
Check(t) ==
    /\ pc[t] = "checking"
    /\ pc' = [pc EXCEPT ![t] =
                 IF halted[t] /\ HaltServed THEN "unparking"
                 ELSE IF /\ RoundWaits
                         /\ sess = "held"
                         /\ serial = waited[t] \/ ~WaitCompare
                         /\ ~over[t]
                    THEN "waiting"
                 ELSE IF LoopEnds THEN "unparking"
                 ELSE "checking"]
    /\ UNCHANGED <<sess, rec, claimed, file, disk, left, unsynced, store,
                   snap, hint, halted, over, waited>>

(* TASK:WAIT takes the hint the task's park keeps: a settle's wake or a    *)
(* halt's. A hint left from an earlier wait, which the check sends back,   *)
(* is the model's Foreign wake: Unpark clears it.                          *)
Wait(t) ==
    /\ pc[t] = "waiting"
    /\ hint[t]
    /\ hint' = [hint EXCEPT ![t] = FALSE]
    /\ pc' = [pc EXCEPT ![t] = "checking"]
    /\ UNCHANGED <<sess, rec, claimed, file, disk, left, unsynced, store,
                   snap, halted, over, waited>>

(* The loop's finally, one hold: UNPARK unlinks the waiter. A halted one   *)
(* ends there, its request unanswered; else AWAIT's last look follows.     *)
(* A hint left over is dropped: Foreign may wake the next wait as early.   *)
Unpark(t) ==
    /\ pc[t] = "unparking"
    /\ pc' = [pc EXCEPT ![t] = IF halted[t] THEN "idle" ELSE "woken"]
    /\ halted' = [halted EXCEPT ![t] = FALSE]
    /\ hint' = [hint EXCEPT ![t] = FALSE]
    /\ waited' = IF halted[t] THEN [waited EXCEPT ![t] = 0] ELSE waited
    /\ over' = IF halted[t] THEN [over EXCEPT ![t] = FALSE] ELSE over
    /\ UNCHANGED <<sess, rec, claimed, file, disk, left, unsynced, store,
                   snap>>

(* AWAIT's last look finds a later record of the name.                     *)
Later(t) == sess = "held" /\ (serial # waited[t] \/ ~AwaitCompare)

(* AWAIT's last look, one hold: LOOKED's drop of an idle sign-in,          *)
(* ADMISSION's FORGOTTEN to follow; a later record, the look a new request *)
(* makes (AWAITED's LOOKED-AT) in the same hold; else the request is       *)
(* answered by the record of the serial waited on, never claimed: absent   *)
(* when none is held, admitted by an unexpired token, 503 by an expired    *)
(* one; one behind it admits once Resave saves it.                         *)
Woken(t) ==
    /\ pc[t] = "woken"
    /\ \/ /\ ~Links
          /\ sess = "held"
          /\ sess' = "gone"
          /\ pc' = [pc EXCEPT ![t] = "burying"]
          /\ waited' = [waited EXCEPT ![t] = 0]
          /\ over' = [over EXCEPT ![t] = FALSE]
          /\ UNCHANGED <<rec, claimed, file, disk, left, unsynced, store,
                         snap, hint, halted>>
       \/ /\ Later(t)
          /\ LookAt(t)
       \/ /\ ~Later(t)
          /\ pc' = [pc EXCEPT ![t] =
                       IF sess = "held" /\ age # "expired" /\ Resave
                          THEN "resaving" ELSE "idle"]
          /\ waited' = [waited EXCEPT ![t] = 0]
          /\ over' = [over EXCEPT ![t] = FALSE]
          /\ UNCHANGED <<sess, rec, claimed, file, disk, left, unsynced,
                         store, snap, hint, halted>>

(* ---- A renewal's save, or a look's of a record behind, or a renewer's   *)
(* before its ask: SAVED or RESAVED STORED takes STORE-LOCK, under no      *)
(* TABLE-LOCK.                                                             *)
(* Where RESAVED goes on: a renewer, which claimed a serial, to its ask; a *)
(* look to its admitted answer.                                            *)
AfterResave(t) == IF claimed[t] # 0 THEN "asking" ELSE "idle"

SaveLock(t) ==
    /\ pc[t] \in {"saving", "resaving"}
    /\ store = "none" \/ ~SaveLocks
    /\ store' = IF SaveLocks THEN t ELSE store
    /\ pc' = [pc EXCEPT ![t] = IF pc[t] = "saving" THEN "reading"
                               ELSE "rereading"]
    /\ UNCHANGED <<sess, rec, claimed, file, disk, left, unsynced, snap>>
    /\ UNCHANGED wait

(* SAVE-HELD's TABLED read: HELD-TEXT?, the text of the name's record when *)
(* one is held, whatever its serial; BEHIND-TEXT?, the same while it is    *)
(* behind. When none, nothing is written and STORED releases STORE-LOCK:   *)
(* the renewal settles, the look answers admitted, and the renewer asks.   *)
SaveRead(t) ==
    /\ pc[t] \in {"reading", "rereading"}
    /\ IF sess = "held" /\ (pc[t] = "reading" \/ behind)
          THEN /\ snap' = <<serial, tokens>>
               /\ pc' = [pc EXCEPT ![t] = IF pc[t] = "reading" THEN "writing"
                                          ELSE "rewriting"]
               /\ UNCHANGED store
          ELSE /\ store' = IF SaveLocks THEN "none" ELSE store
               /\ pc' = [pc EXCEPT ![t] = IF pc[t] = "reading" THEN "settling"
                                          ELSE AfterResave(t)]
               /\ UNCHANGED snap
    /\ UNCHANGED <<sess, rec, claimed, file, disk, left, unsynced>>
    /\ UNCHANGED wait

(* SAVE-HELD's WRITTEN, holding STORE-LOCK and no TABLE-LOCK, PLAIN cut to *)
(* 0: the file renamed over the old one and the directory synced, then the *)
(* held record, under TABLE-LOCK, current; or a write that throws, which   *)
(* leaves the old file, or the new one in place whose sync failed, on the  *)
(* disk or not, as File's does, then the held record behind. Every writer  *)
(* of the file holds STORE-LOCK, so the held record is the one read, or    *)
(* none. The renewal settles, its request failing on a throw (SAVED); the  *)
(* look answers admitted, and the renewer asks, either way (RESAVED logs a *)
(* throw).                                                                 *)
SaveWrite(t) ==
    /\ pc[t] \in {"writing", "rewriting"}
    /\ \/ /\ file' = snap
          /\ disk' = snap
          /\ behind' = IF sess = "held" THEN FALSE ELSE behind
       \/ /\ \/ UNCHANGED <<file, disk>>
             \/ /\ file' = snap
                /\ disk' \in {disk, snap}
          /\ behind' = IF sess = "held" THEN MarksBehind ELSE behind
    /\ snap' = NoFile
    /\ store' = IF SaveLocks THEN "none" ELSE store
    /\ pc' = [pc EXCEPT ![t] =
                 IF pc[t] # "writing" THEN AfterResave(t)
                 ELSE IF sess = "held" /\ behind' /\ ~SaveThrows THEN "saving"
                 ELSE "settling"]
    /\ UNCHANGED <<sess, serial, made, renewal, age, refresh, cookie, tokens,
                   claimed, left, unsynced>>
    /\ UNCHANGED wait

(* ---- A removal after a drop: ADMISSION's FORGOTTEN, one hold of         *)
(* STORE-LOCK. While a record of the name is held, a make linked since,    *)
(* HELD? leaves the file; else UNFILED removes it, and a failed one        *)
(* throws, and the guard's request answers 500.                            *)
Forget(t) ==
    /\ pc[t] = "burying"
    /\ store = "none"
    /\ IF sess # "held" \/ ~ForgetCheck
          THEN Remove
          ELSE UNCHANGED <<file, disk, left, unsynced>>
    /\ pc' = [pc EXCEPT ![t] = "idle"]
    /\ UNCHANGED <<sess, rec, claimed, store, snap>>
    /\ UNCHANGED wait

(* ---- REVOKED: STORED around UNFILED, then TABLED DROPPED END's, for a   *)
(* cookie whose record a make gave, held or dropped since by another task, *)
(* or by an END that failed; the removal does not ask which.               *)
End(t) ==
    /\ pc[t] = "idle"
    /\ cookie
    /\ sess \in {"held", "gone"}
    /\ store = "none"
    /\ store' = t
    /\ pc' = [pc EXCEPT ![t] = "ending"]
    /\ UNCHANGED <<sess, rec, claimed, file, disk, left, unsynced, snap>>
    /\ UNCHANGED wait

(* SERIAL-REVOKED's STORED, after E-REJECTED.                              *)
Reject(t) ==
    /\ pc[t] = "dropping"
    /\ store = "none"
    /\ store' = t
    /\ pc' = [pc EXCEPT ![t] = "revoking"]
    /\ UNCHANGED <<sess, rec, claimed, file, disk, left, unsynced, snap>>
    /\ UNCHANGED wait

(* SERIAL-HELD?, one hold of TABLE-LOCK: the record held with the claimed  *)
(* serial goes on to REVOKING; else nothing is removed, STORED releases    *)
(* STORE-LOCK and RENEWAL-OF's finally follows, the ask absent.            *)
SerialHeld(t) ==
    /\ pc[t] = "revoking"
    /\ IF sess = "held" /\ (serial = claimed[t] \/ ~RejectCompare)
          THEN /\ pc' = [pc EXCEPT ![t] = "rejecting"]
               /\ UNCHANGED store
          ELSE /\ pc' = [pc EXCEPT ![t] = "missing"]
               /\ store' = "none"
    /\ UNCHANGED <<sess, rec, claimed, file, disk, left, unsynced, snap>>
    /\ UNCHANGED wait

(* UNFILED, END's, a rejected refresh's or a thrown make's; one that fails *)
(* throws after Leave. The dropfirst mutant's END ends the record here     *)
(* and removes in Leave.                                                   *)
Unfile(t) ==
    /\ pc[t] \in {"ending", "rejecting", "unmaking"}
    /\ IF pc[t] = "ending" /\ ~RemoveFirst
          THEN /\ sess' = "ended"
               /\ UNCHANGED <<file, disk, left, unsynced>>
          ELSE /\ Remove
               /\ UNCHANGED sess
    /\ pc' = [pc EXCEPT ![t] = CASE pc[t] = "ending" -> "leaving"
                                 [] pc[t] = "rejecting" -> "parting"
                                 [] OTHER -> "undoing"]
    /\ UNCHANGED <<rec, claimed, store, snap>>
    /\ UNCHANGED wait

(* DROPPED, then STORED releases STORE-LOCK. The record is ended from      *)
(* here, whichever task took it out, when the removal did not fail: END    *)
(* answers success and clears the cookie. After a failed one the record is *)
(* gone and REVOKED throws: END answers 500 and keeps the cookie, and END  *)
(* asked again removes the file and syncs again, the sync alone when no    *)
(* file is seen and the last sync failed; one already ended stays so, its  *)
(* removal synced before. STORE-LOCK has kept left what this task's Unfile *)
(* made it. A thrown make's DROPPED takes out a held record of the name,   *)
(* gone, and KEPT throws on: no record of the make is linked. A rejected   *)
(* refresh's failed removal throws on past GUARD-OF too, with no look      *)
(* again; else its ask is absent.                                          *)
Leave(t) ==
    /\ pc[t] \in Between
    /\ IF pc[t] = "leaving" /\ ~RemoveFirst
          THEN /\ Remove
               /\ UNCHANGED sess
          ELSE /\ sess' = IF pc[t] = "undoing"
                             THEN IF sess = "new"
                                     \/ (sess = "held" /\ FailedDrop)
                                     THEN "gone" ELSE sess
                          ELSE IF left /\ sess # "ended" /\ FailedGone
                             THEN "gone" ELSE "ended"
               /\ UNCHANGED <<file, disk, left, unsynced>>
    /\ store' = "none"
    /\ pc' = [pc EXCEPT ![t] = IF pc[t] # "parting" THEN "idle"
                               ELSE IF left THEN "settling" ELSE "missing"]
    /\ UNCHANGED <<rec, claimed, snap>>
    /\ UNCHANGED wait

(* ---- The ask, holding no lock BEARER:REFRESH ends with tokens,          *)
(* E-REJECTED, E-TRANSFER, E-UNAVAILABLE or E-RESPONSE (unavailable), or   *)
(* another throw.                                                          *)
Answer(t) ==
    /\ pc[t] = "asking"
    /\ \E r \in IF AskEnds THEN {"applying", "dropping", "failing", "settling"}
                ELSE {"asking"} :
           pc' = [pc EXCEPT ![t] = r]
    /\ UNCHANGED <<sess, rec, claimed, file, disk, left, unsynced, store,
                   snap>>
    /\ UNCHANGED wait

(* ---- Time: a fresh record goes stale, a stale one's token expires.      *)
Stale ==
    /\ age \in {"fresh", "stale"}
    /\ age' = IF age = "fresh" THEN "stale" ELSE "expired"
    /\ UNCHANGED <<sess, serial, made, renewal, refresh, cookie, pc,
                   claimed, tokens, behind, file, disk, left, unsynced, store,
                   snap>>
    /\ UNCHANGED wait

(* ---- A restart: the process ends, or HTTP:STOP halts every task, at any *)
(* step, the directory staying as seen, or a power loss makes it what the  *)
(* disk holds; then START, which runs before HTTP serves, so no task steps *)
(* inside it. Memory is lost and both locks with it, and every park and    *)
(* parked waiter with them, a STOP's halted waiters having unlinked        *)
(* themselves; DROP-ALL frees what a STOP left without touching files;     *)
(* LOAD reads each file under STORE-LOCK and links its record (READ-IN),   *)
(* settled and current (MADE), with the file's tokens: those a lost save   *)
(* was to replace, which were stale, or a make's whose record a lost or    *)
(* thrown make never linked, which may hold a refresh token or not. A      *)
(* removal that did not fail stays done: Unfile ends with no file on the   *)
(* disk, so before Leave. LOAD then syncs the directory, so the disk holds *)
(* what it read; a START whose sync fails serves nobody, and the next is   *)
(* this step again. A file a failed removal left, or whose unlink a power  *)
(* loss undid, is read like any other: a swept record is held idle, and    *)
(* one whose END answered 500 is still signed in. A make that had not yet  *)
(* written its file is lost. A sign-in's file that does not open, or any   *)
(* file that does not parse, is removed (DISCARDED); a link's file that    *)
(* does not open under START's key is logged and kept (UNOPENED); one a    *)
(* save left unrenamed is removed. The model has one name, one key and     *)
(* whole files, so none of these.                                          *)
Restart ==
    \E f \in {file, disk}, r \in BOOLEAN :
        /\ file' = f
        /\ disk' = f
        /\ sess' = IF f # NoFile THEN "held"
                   ELSE IF sess = "ended"
                           \/ (sess = "new"
                               /\ ~Doing({"filing", "unmaking", "undoing"}))
                       THEN sess
                   ELSE "gone"
        /\ serial' = IF f # NoFile THEN f[1] ELSE serial
        /\ tokens' = IF f # NoFile THEN f[2] ELSE tokens
        /\ age' = IF f \in {NoFile, <<serial, tokens>>} THEN age
                  ELSE IF f[1] = serial THEN "stale"
                  ELSE "fresh"
        /\ refresh' = IF f = NoFile \/ f[1] = serial THEN refresh ELSE r
        /\ renewal' = "settled"
        /\ pc' = [t \in Tasks |-> "idle"]
        /\ claimed' = [t \in Tasks |-> 0]
        /\ left' = FALSE
        /\ unsynced' = FALSE
        /\ store' = "none"
        /\ snap' = NoFile
        /\ hint' = [t \in Tasks |-> FALSE]
        /\ halted' = [t \in Tasks |-> FALSE]
        /\ over' = [t \in Tasks |-> FALSE]
        /\ waited' = [t \in Tasks |-> 0]
        /\ behind' = FALSE
        /\ UNCHANGED <<made, cookie>>

(* The unfair mutant leaves Forget out of Run, so nothing makes it run;    *)
(* Next takes it either way.                                               *)
Run(t) ==
    \/ Answer(t) \/ Apply(t) \/ Settle(t)
    \/ SaveLock(t) \/ SaveRead(t) \/ SaveWrite(t)
    \/ (ForgetFair /\ Forget(t))
    \/ Reject(t) \/ SerialHeld(t) \/ Unfile(t) \/ Leave(t)
    \/ File(t) \/ Link(t) \/ Clear(t)
    \/ Park(t) \/ Check(t) \/ Wait(t) \/ Unpark(t) \/ Woken(t)
    \/ AskedHeld(t) \/ Reask(t)

Next ==
    \/ Stale
    \/ Restart
    \/ Foreign
    \/ \E t \in Tasks :
           \/ SignIn(t) \/ Look(t) \/ Drop(t) \/ Sweep(t) \/ End(t)
           \/ Forget(t) \/ Halt(t) \/ Run(t)

(* An ask ends: BEARER bounds the token endpoint's whole answer            *)
(* (TOKEN-TIMEOUT-MS), and a halt ends it too. The steps after it each run *)
(* on once begun, as do a drop's, a make's and a waiter's. Strong          *)
(* fairness, since other tasks may take STORE-LOCK or TABLE-LOCK again and *)
(* again while one waits for it: it assumes neither OS mutex starves a     *)
(* task for ever, which no OS promises. Makes, guards, drops, halts, time, *)
(* restarts and another name's settles are not fair.                       *)
Spec == Init /\ [][Next]_vars /\ \A t \in Tasks : SF_vars(Run(t))

TypeOK ==
    /\ sess \in {"new", "held", "ended", "gone"}
    /\ serial \in 0..Makes
    /\ made \in 0..Makes
    /\ renewal \in {"settled", "asking"}
    /\ age \in {"fresh", "stale", "expired"}
    /\ refresh \in BOOLEAN
    /\ cookie \in BOOLEAN
    /\ pc \in [Tasks -> {"idle", "filing"} \cup Making
                        \cup Renewing \cup Dropping \cup Waiting \cup Asked
                        \cup Resaving]
    /\ claimed \in [Tasks -> 0..Makes]
    /\ tokens \in Values
    /\ file \in Files
    /\ disk \in Files
    /\ left \in BOOLEAN
    /\ unsynced \in BOOLEAN
    /\ store \in Tasks \cup {"none"}
    /\ snap \in Files
    /\ hint \in [Tasks -> BOOLEAN]
    /\ halted \in [Tasks -> BOOLEAN]
    /\ over \in [Tasks -> BOOLEAN]
    /\ waited \in [Tasks -> 0..Makes]
    /\ behind \in BOOLEAN

(* At most one ask is in flight for each record, from CLAIMED to SETTLED.  *)
OneAsk == \A s \in 1..Makes : Cardinality(Asks(s)) <= 1

(* A held record is asking exactly while a renewer of its serial is in     *)
(* flight.                                                                 *)
Agrees == sess = "held" => (renewal = "asking" <=> Asks(serial) # {})

(* A rejected ask removes a file and drops a record only of the serial it  *)
(* claimed: none other is held, and the file is that record's or none.     *)
RejectOwn ==
    \A t \in Tasks :
        /\ pc[t] \in {"rejecting", "parting"} =>
               (sess # "held" \/ serial = claimed[t])
        /\ pc[t] = "rejecting" => (file = NoFile \/ file[1] = claimed[t])

(* Every ask ends with the record it claimed settled, dropped or replaced, *)
(* from its claim's RESAVED on; a claim the task makes after it is a new   *)
(* ask.                                                                    *)
Ends == \A t \in Tasks, s \in 1..Makes :
    (pc[t] \in Resaving \cup {"asking"} /\ claimed[t] = s) ~>
        (pc[t] \notin Renewing /\ (sess # "held" \/ serial # s
                                   \/ renewal = "settled"))

(* No record is in memory without a file, but between REVOKING's steps.    *)
Filed == (sess = "held" /\ ~Doing(Between)) => file # NoFile

(* A file holds its record's last change once no save is under way, unless *)
(* the record is behind, and is gone once the record is dropped and no     *)
(* drop is under way, a save that raced the drop included, unless its      *)
(* removal failed; a make's file stands from its write to its link, or to  *)
(* its removal after a throw.                                              *)
FileFollows ==
    /\ (sess = "held" /\ ~behind
        /\ ~Doing(Saving \cup Between \cup Making)) =>
           file = <<serial, tokens>>
    /\ (sess \in {"ended", "gone"} /\ ~left
        /\ ~Doing(Dropping \cup Making)) => file = NoFile

(* A look that admits a held record while it is behind, or claims it,      *)
(* goes on to save it again: of Look's, Reask's and Woken's steps from     *)
(* such a record, only Woken's 503 by an expired token answers at once,    *)
(* and no claim asks before RESAVED. A Look that admits at once changes    *)
(* nothing in the model, a stutter this property cannot see, so of the     *)
(* admits it checks Reask's and Woken's.                                   *)
LookResaves ==
    [][\A t \in Tasks :
          (/\ Look(t) \/ Reask(t) \/ Woken(t)
           /\ sess = "held" /\ behind
           /\ pc'[t] \in {"idle", "asking"})
          => pc'[t] = "idle" /\ age = "expired"]_vars

(* A resave that ends with a write that passed, or with a reread that      *)
(* finds the record current, leaves the held record's tokens in its file,  *)
(* as seen and on the disk, once no save, drop or make is under way: a     *)
(* restart reads them back, and a renewer's ask presents the refresh token *)
(* its file holds.                                                         *)
ResaveCurrent ==
    [][\A t \in Tasks :
          (/\ pc[t] \in {"rereading", "rewriting"}
           /\ pc'[t] \in {"idle", "asking"}
           /\ sess' = "held" /\ ~behind'
           /\ \A u \in Tasks : pc'[u] \notin Saving \cup Between \cup Making)
          => file' = <<serial', tokens'>> /\ disk' = <<serial', tokens'>>]_vars

(* A dropped record's file goes, unless its removal fails or a record of   *)
(* the name is held again first, by a make or a restart that reads it.     *)
FileGoes ==
    sess \in {"ended", "gone"} ~> (file = NoFile \/ left \/ sess = "held")

(* A waiter whose record is held in a round that has not passed has the    *)
(* renewal of its serial it waits for in flight.                           *)
WaitHasAsk ==
    \A t \in Tasks :
        (pc[t] \in Looping /\ ~over[t] /\ sess = "held"
         /\ serial = waited[t]) => Asks(serial) # {}

(* A waiter never renews the serial it waited on: only a look makes a      *)
(* renewer, and a waiter's look claims only a later record, whether its    *)
(* claim goes to RESAVED or straight to the ask.                           *)
WaiterNeverRenews ==
    [][\A t \in Tasks :
          (pc[t] \in Waiting /\ claimed'[t] # 0)
          => claimed'[t] # waited[t]]_vars

(* A waiter's last look answers 503 only by the record of the serial it    *)
(* waited on, once the round it was found in has passed, so never while    *)
(* the renewal it waited for is still in flight; a later record it looks   *)
(* at as a new request does.                                               *)
WaiterOutcome ==
    [][\A t \in Tasks :
          (Woken(t) /\ pc'[t] = "idle" /\ sess = "held" /\ age = "expired")
          => serial = waited[t] /\ over[t]]_vars

(* A waiter in TASK:WAIT with no hint to take is not halted, and the       *)
(* renewal it waits for is in flight, whose settle wakes it: no wake is    *)
(* lost, and a halted waiter never blocks.                                 *)
WakeOwed ==
    \A t \in Tasks :
        (pc[t] = "waiting" /\ ~hint[t])
        => ~halted[t] /\ Asks(waited[t]) # {}

(* Every waiter ends: its renewal settles and a wake reaches it, or it is  *)
(* halted.                                                                 *)
WaitEnds == \A t \in Tasks : pc[t] \in Waiting ~> pc[t] \notin Waiting

(* A record whose END answered success, or that a rejected refresh ended   *)
(* with its file, is never held again, by a restart or a power loss: a     *)
(* record held after it is a later make's.                                 *)
EndedStays ==
    [][sess = "ended" => (sess' = "ended" \/ serial' > serial)]_vars
=============================================================================
