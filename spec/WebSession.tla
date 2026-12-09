----------------------------- MODULE WebSession -----------------------------
(* The renewal of one WEB-SESSION session (src/lib/net/web-session.f)      *)
(* across the connection tasks whose requests carry its cookie, and its    *)
(* file in the store. A guard (ADMISSION) looks the session up under       *)
(* TABLE-LOCK (HELD): a fresh one admits; a stale one asking another       *)
(* guard's renewal is admitted by WAITED while its access token is         *)
(* unexpired, else WAITED counts the guard among WAKE's waiters; a stale   *)
(* settled one with no refresh token is dropped; one with a refresh token  *)
(* is made asking by CLAIMED, which makes the guard its renewer. The       *)
(* renewer asks the issuer holding no lock (BEARER:REFRESH). On success    *)
(* RENEWED, under TABLE-LOCK, puts the new tokens in the session of the    *)
(* digest, when one is held, and SAVED writes its file; on E-REJECTED      *)
(* REVOKED ends that session; any other end (E-TRANSFER, E-UNAVAILABLE,    *)
(* E-RESPONSE, another throw, or a halt that HTTP:STOP's kill serves       *)
(* inside the ask) puts nothing. However the ask ends,                     *)
(* RENEWAL-OF's finally takes TABLE-LOCK once more and settles the session *)
(* when it is still held (SETTLED), in its next round, and posts WAKE once *)
(* for each waiter counted (WOKEN). A waiter (AWAIT) takes a WAKE post,    *)
(* then under TABLE-LOCK (ROUND-OVER?) waits again, counted again, while   *)
(* the session is held in the round it was found in; else, in one more     *)
(* hold, LOOKED drops an idle session or AWAITED admits by the token the   *)
(* session holds while it is unexpired and answers 503 after: a waiter     *)
(* never claims. The round is modelled as over, whether a settle came      *)
(* since the waiter was counted, and a post may go to any waiting task.    *)
(* No PAUSE lies between CLAIMED and that finally, and none inside its    *)
(* cleanup (TASK:GET is an OS mutex), so no halt skips the settle. Any     *)
(* guard may drop the session at any time: END, HELD's drop of an idle     *)
(* one, or a callback's SWEPT.                                             *)
(*                                                                         *)
(* The store. A sign-in (KEPT) writes the new session's file under         *)
(* STORE-LOCK before it links the session under TABLE-LOCK. A save takes   *)
(* STORE-LOCK, reads the session under TABLE-LOCK and writes only while it *)
(* is held. END and a rejected refresh (REVOKED) take STORE-LOCK, remove   *)
(* the file, then take the session out under TABLE-LOCK. HELD takes an     *)
(* idle session, or a stale one with no refresh token, out under           *)
(* TABLE-LOCK, then FORGOTTEN removes its file under STORE-LOCK. A sweep,  *)
(* holding STORE-LOCK, takes the idle sessions out under TABLE-LOCK        *)
(* (SWEPT), then removes their files (CLEARED-OUT). STORE-LOCK is taken    *)
(* before TABLE-LOCK, never under it. The store's directory is modelled as *)
(* the process sees it (file) and as the disk holds it (disk): an unlink   *)
(* changes the first, a sync makes the second equal, and a power loss      *)
(* makes the first equal the second. A removal (UNFILED) ends with the     *)
(* file unlinked and the directory synced, or found absent, and then       *)
(* synced only while UNSYNCED says the last sync failed, or it fails, its  *)
(* unlink or its sync, and is logged; a failed one throws in REVOKED once  *)
(* the session is dropped, so END answers 500 and keeps the cookie. A      *)
(* restart loses every task, the memory and the locks, and keeps the files *)
(* as seen, or after a power loss as the disk holds them; START reads each *)
(* file back, then syncs the directory. UNSYNCED is the store's: another   *)
(* session's removal sets it when its sync fails, which only adds a sync   *)
(* here, and clears it when its sync passes, which makes this session's    *)
(* unlink durable too, so no such step is modelled. That rests on two      *)
(* premises: a directory sync that passes makes every earlier change to    *)
(* that directory durable, even after an earlier sync of it failed, which  *)
(* journaling filesystems give and POSIX does not promise (spec/README.md, *)
(* WebSession); and no writer of the store is outside this process. Each   *)
(* TABLE-LOCK hold is one step: no TABLED body waits, takes a lock or      *)
(* touches a file. FORGOTTEN's hold of STORE-LOCK is one step too: it only *)
(* removes a file, and every other writer of a file holds STORE-LOCK.      *)
(*                                                                         *)
(* A session is named by the SHA-256 of a random id, so a dropped one is   *)
(* never held again but by a restart that reads its file: one session      *)
(* stands for each; a settle of another session posts WAKE for this one's  *)
(* waiters too (Foreign), which only sends them back to ROUND-OVER?. Time  *)
(* is not modelled: a fresh session may go stale, and a stale one's access *)
(* token expire, at any step, and RENEWED makes it fresh. Bounds: three    *)
(* tasks, and two values of the tokens, since a file is at most one change *)
(* behind.                                                                 *)
EXTENDS Naturals, FiniteSets

Tasks == {"t1", "t2", "t3"}

(* sess: the session is new (not yet linked: no sign-in has filed it, or   *)
(* one is filing it), held in the table, ended (END answered that it was,  *)
(* or a rejected refresh ended it with its file), or gone (dropped idle or *)
(* stale, or by an END or a rejected refresh whose removal failed, or its  *)
(* sign-in failed or was lost, or a restart found no file).                *)
(* renewal: its renewal field. age: fresh, stale (epoch-seconds >= since + *)
(* life), or expired (stale and epoch-seconds >= since + expires_in, so    *)
(* UNEXPIRED? is false). refresh: it holds a refresh token. pc: what each  *)
(* task is doing:                                                          *)
(*   idle       between guards                                             *)
(*   asking     the ask out, no lock held                                  *)
(*   applying   REFRESH answered tokens, RENEWED to run                    *)
(*   saving     SAVED to take STORE-LOCK                                   *)
(*   reading    STORE-LOCK held, HELD-TEXT? to run                         *)
(*   writing    STORE-LOCK held, WRITTEN to run                            *)
(*   dropping   REFRESH threw E-REJECTED, REVOKED to take STORE-LOCK       *)
(*   rejecting  in that REVOKED, STORE-LOCK held, UNFILED to run           *)
(*   parting    in that REVOKED, STORE-LOCK held, DROPPED to run           *)
(*   settling   the finally's SETTLED to run                               *)
(*   ending     in END's REVOKED, STORE-LOCK held, UNFILED to run          *)
(*   leaving    in END's REVOKED, STORE-LOCK held, DROPPED to run          *)
(*   burying    HELD dropped the session, FORGOTTEN to run                 *)
(*   filing     a sign-in holding STORE-LOCK, the new file to write        *)
(*   linking    its file written, LINKED to run                            *)
(*   sweeping   another session's sign-in holding STORE-LOCK, this one     *)
(*              taken out by SWEPT, CLEARED-OUT to run                     *)
(*   waiting    counted in WAITERS, or a post owed to it, WAIT-SEM to take *)
(*   checking   a WAKE post taken, ROUND-OVER? to run                      *)
(*   woken      its renewal over, AWAIT's last look to run                 *)
(* tokens: the session's tokens, changed each time RENEWED writes them.    *)
(* file: the tokens the session's file holds, or none when no file stands, *)
(* as the process sees the directory. disk: the same as the disk holds it. *)
(* left: the last removal failed, leaving the file or its unlink unsynced. *)
(* unsynced: UNSYNCED, the store's last sync failed. cookie: a browser was *)
(* given the session's cookie, which a guard's or END's request carries; a *)
(* copy of it outlives a sign-out.                                         *)
(* store: the task holding STORE-LOCK, or none. snap: the tokens a save    *)
(* read into PLAIN, which STORE-LOCK guards, or none when cut to 0.        *)
(* waiters: WAITERS. posts: WAKE's count. over: for each task, a settle    *)
(* has come since WAITED or ROUND-OVER? last counted it, so the round it   *)
(* was found in has passed; FALSE outside a wait.                          *)
VARIABLES sess, renewal, age, refresh, cookie, pc, tokens, file, disk, left,
          unsynced, store, snap, waiters, posts, over
vars == <<sess, renewal, age, refresh, cookie, pc, tokens, file, disk, left,
          unsynced, store, snap, waiters, posts, over>>

(* The variables only WAITED, a waiter, a settle and a restart change.     *)
wait == <<waiters, posts, over>>

(* Strings, since TLC cannot compare a number with "none".                 *)
Values == {"a", "b"}
Other(v) == IF v = "a" THEN "b" ELSE "a"

(* The phases of a renewal, from CLAIMED to SETTLED.                       *)
Renewing == {"asking", "applying", "saving", "reading", "writing",
             "dropping", "rejecting", "parting", "settling"}

(* The phases of a save.                                                   *)
Saving == {"saving", "reading", "writing"}

(* REVOKED between its two steps.                                          *)
Between == {"leaving", "parting"}

(* The phases of a drop with a step still to run.                          *)
Dropping == {"burying", "sweeping", "ending", "rejecting"} \cup Between

(* The phases of a waiter, from WAITED to AWAIT's last look.               *)
Waiting == {"waiting", "checking", "woken"}

(* The phases that hold STORE-LOCK across steps.                           *)
Storing == {"reading", "writing", "filing", "linking", "sweeping",
            "ending", "rejecting"} \cup Between

Doing(phases) == \E t \in Tasks : pc[t] \in phases

Init ==
    /\ sess = "new"
    /\ renewal = "settled"
    /\ age = "fresh"
    /\ refresh \in BOOLEAN
    /\ cookie = FALSE
    /\ pc = [t \in Tasks |-> "idle"]
    /\ tokens = "a"
    /\ file = "none"
    /\ disk = "none"
    /\ left = FALSE
    /\ unsynced = FALSE
    /\ store = "none"
    /\ snap = "none"
    /\ waiters = 0
    /\ posts = 0
    /\ over = [t \in Tasks |-> FALSE]

(* UNFILED, under STORE-LOCK, in order: the file unlinked, or absent after *)
(* a failed sync, and the directory synced; the same, the sync failing;    *)
(* the file absent and no sync owed, so none made; or the unlink failing.  *)
Remove ==
    \/ /\ file # "none" \/ unsynced
       /\ file' = "none"
       /\ \/ /\ disk' = "none"
             /\ left' = FALSE
             /\ unsynced' = FALSE
          \/ /\ left' = TRUE
             /\ unsynced' = TRUE
             /\ UNCHANGED disk
    \/ /\ file = "none" /\ ~unsynced
       /\ left' = FALSE
       /\ UNCHANGED <<file, disk, unsynced>>
    \/ /\ left' = TRUE
       /\ UNCHANGED <<file, disk, unsynced>>

(* ---- Sign-in: KEPT                                                      *)
(* REDEEM, holding no lock, is not modelled. STORED takes STORE-LOCK       *)
(* around FILED.                                                           *)
SignIn(t) ==
    /\ pc[t] = "idle"
    /\ sess = "new"
    /\ store = "none"
    /\ store' = t
    /\ pc' = [pc EXCEPT ![t] = "filing"]
    /\ UNCHANGED <<sess, renewal, age, refresh, cookie, tokens, file, disk,
                   left, unsynced, snap>>
    /\ UNCHANGED wait

(* FILED's TEXT-OF and WRITTEN: FS:ATOMIC-WRITE-PRIVATE writes the file    *)
(* whole and syncs the directory. A failed write leaves no file, or one in *)
(* place whose sync failed, on the disk or not. UNFILED then removes it or *)
(* finds none, fails to unlink it, unlinks it and fails to sync, or fails  *)
(* with none there; KEPT frees the session and STORED's finally releases   *)
(* STORE-LOCK; nobody was given the cookie.                                *)
File(t) ==
    /\ pc[t] = "filing"
    /\ \/ /\ file' = tokens
          /\ disk' = tokens
          /\ pc' = [pc EXCEPT ![t] = "linking"]
          /\ UNCHANGED <<sess, left, unsynced, store>>
       \/ /\ \/ UNCHANGED <<file, disk, left, unsynced>>
             \/ /\ disk' \in {"none", tokens}
                /\ left' = TRUE
                /\ \/ file' = tokens /\ UNCHANGED unsynced
                   \/ file' = "none" /\ unsynced' = TRUE
             \/ left' = TRUE /\ UNCHANGED <<file, disk, unsynced>>
          /\ sess' = "gone"
          /\ store' = "none"
          /\ pc' = [pc EXCEPT ![t] = "idle"]
    /\ UNCHANGED <<renewal, age, refresh, cookie, tokens, snap>>
    /\ UNCHANGED wait

(* FILED's TABLED SWEPT and LINKED, CLEARED-OUT, then STORED releases      *)
(* STORE-LOCK. SWEPT takes only other, idle sessions here; Sweep is        *)
(* another sign-in's, for this session. The new session is fresh: KEPT     *)
(* rejects one stale at once with no refresh token.                        *)
Link(t) ==
    /\ pc[t] = "linking"
    /\ sess' = "held"
    /\ cookie' = TRUE
    /\ store' = "none"
    /\ pc' = [pc EXCEPT ![t] = "idle"]
    /\ UNCHANGED <<renewal, age, refresh, tokens, file, disk, left,
                   unsynced, snap>>
    /\ UNCHANGED wait

(* ---- Steps under TABLE-LOCK, each one hold                              *)
(* HELD: absent, fresh and WAITED with the access token unexpired move     *)
(* nothing; WAITED with it expired counts the guard in WAITERS, a waiter   *)
(* of the round the session is in; CLAIMED drops a session with no refresh *)
(* token, ADMISSION's FORGOTTEN to follow, else makes it asking and this   *)
(* guard its renewer.                                                      *)
Look(t) ==
    /\ pc[t] = "idle"
    /\ cookie
    /\ IF sess # "held" \/ age = "fresh"
          \/ (renewal = "asking" /\ age = "stale")
          THEN UNCHANGED vars
       ELSE IF renewal = "asking"
          THEN /\ waiters' = waiters + 1
               /\ over' = [over EXCEPT ![t] = FALSE]
               /\ pc' = [pc EXCEPT ![t] = "waiting"]
               /\ UNCHANGED <<sess, renewal, age, refresh, cookie, tokens,
                              file, disk, left, unsynced, store, snap, posts>>
       ELSE IF ~refresh
          THEN /\ sess' = "gone"
               /\ pc' = [pc EXCEPT ![t] = "burying"]
               /\ UNCHANGED <<renewal, age, refresh, cookie, tokens, file,
                              disk, left, unsynced, store, snap>>
               /\ UNCHANGED wait
       ELSE /\ renewal' = "asking"
            /\ pc' = [pc EXCEPT ![t] = "asking"]
            /\ UNCHANGED <<sess, age, refresh, cookie, tokens, file, disk,
                           left, unsynced, store, snap>>
            /\ UNCHANGED wait

(* HELD's drop of an idle session, ADMISSION's FORGOTTEN to follow.        *)
Drop(t) ==
    /\ pc[t] = "idle"
    /\ cookie
    /\ sess = "held"
    /\ sess' = "gone"
    /\ pc' = [pc EXCEPT ![t] = "burying"]
    /\ UNCHANGED <<renewal, age, refresh, cookie, tokens, file, disk, left,
                   unsynced, store, snap>>
    /\ UNCHANGED wait

(* SWEPT in another session's FILED: this session, idle, taken out under   *)
(* TABLE-LOCK. STORE-LOCK, held since that FILED began, is taken here:     *)
(* nothing FILED does before touches this session or its file.             *)
Sweep(t) ==
    /\ pc[t] = "idle"
    /\ store = "none"
    /\ sess = "held"
    /\ sess' = "gone"
    /\ store' = t
    /\ pc' = [pc EXCEPT ![t] = "sweeping"]
    /\ UNCHANGED <<renewal, age, refresh, cookie, tokens, file, disk, left,
                   unsynced, snap>>
    /\ UNCHANGED wait

(* CLEARED-OUT, holding STORE-LOCK and no TABLE-LOCK, then STORED releases *)
(* STORE-LOCK. It unlinks every swept session's file, then syncs once for  *)
(* them all: the unlinks and the sync of the others are another session's  *)
(* removal, which the header says needs no step. A failed unlink or sync   *)
(* goes no further than its log line: nobody was told the session ended.   *)
Clear(t) ==
    /\ pc[t] = "sweeping"
    /\ Remove
    /\ store' = "none"
    /\ pc' = [pc EXCEPT ![t] = "idle"]
    /\ UNCHANGED <<sess, renewal, age, refresh, cookie, tokens, snap>>
    /\ UNCHANGED wait

(* RENEWED: LINK-OF finds the session by its digest, or none. Code 0       *)
(* either way, so REFRESHED goes on to SAVED.                              *)
Apply(t) ==
    /\ pc[t] = "applying"
    /\ IF sess = "held"
          THEN /\ tokens' = Other(tokens)
               /\ age' = "fresh"
          ELSE UNCHANGED <<tokens, age>>
    /\ pc' = [pc EXCEPT ![t] = "saving"]
    /\ UNCHANGED <<sess, renewal, refresh, cookie, file, disk, left,
                   unsynced, store, snap>>
    /\ UNCHANGED wait

(* SETTLED, in RENEWAL-OF's finally: the session, when held, settled in    *)
(* its next round, so the round each waiter was counted in has passed;     *)
(* then WOKEN posts WAKE once for each waiter counted.                     *)
Settle(t) ==
    /\ pc[t] = "settling"
    /\ renewal' = IF sess = "held" THEN "settled" ELSE renewal
    /\ over' = IF sess = "held"
                  THEN [u \in Tasks |->
                           over[u] \/ pc[u] \in {"waiting", "checking"}]
                  ELSE over
    /\ posts' = posts + waiters
    /\ waiters' = 0
    /\ pc' = [pc EXCEPT ![t] = "idle"]
    /\ UNCHANGED <<sess, age, refresh, cookie, tokens, file, disk, left,
                   unsynced, store, snap>>

(* A settle of another session: its WOKEN posts the one WAKE once for each *)
(* waiter WAITERS counts, this session's included, and no round of this    *)
(* session passes.                                                         *)
Foreign ==
    /\ waiters > 0
    /\ posts' = posts + waiters
    /\ waiters' = 0
    /\ UNCHANGED <<sess, renewal, age, refresh, cookie, pc, tokens, file,
                   disk, left, unsynced, store, snap, over>>

(* ---- A waiter: AWAIT                                                    *)
(* WAKE TASK:WAIT-SEM takes a post, whichever waiter it was owed.          *)
Take(t) ==
    /\ pc[t] = "waiting"
    /\ posts > 0
    /\ posts' = posts - 1
    /\ pc' = [pc EXCEPT ![t] = "checking"]
    /\ UNCHANGED <<sess, renewal, age, refresh, cookie, tokens, file, disk,
                   left, unsynced, store, snap, waiters, over>>

(* ROUND-OVER?, one hold: the session held in the round the waiter was     *)
(* counted in counts it again; dropped, or settled since, ends the wait.   *)
Check(t) ==
    /\ pc[t] = "checking"
    /\ IF sess = "held" /\ ~over[t]
          THEN /\ waiters' = waiters + 1
               /\ pc' = [pc EXCEPT ![t] = "waiting"]
          ELSE /\ pc' = [pc EXCEPT ![t] = "woken"]
               /\ UNCHANGED waiters
    /\ UNCHANGED <<sess, renewal, age, refresh, cookie, tokens, file, disk,
                   left, unsynced, store, snap, posts, over>>

(* AWAIT's last look, one hold, which never claims: LOOKED's drop of an    *)
(* idle session, ADMISSION's FORGOTTEN to follow; else the request is      *)
(* answered: absent when none is held, admitted by an unexpired token      *)
(* (AWAITED), 503 by an expired one. WaiterOutcome reads which. The wait   *)
(* is over, and with it the task's round.                                  *)
Woken(t) ==
    /\ pc[t] = "woken"
    /\ \/ /\ sess = "held"
          /\ sess' = "gone"
          /\ pc' = [pc EXCEPT ![t] = "burying"]
       \/ /\ pc' = [pc EXCEPT ![t] = "idle"]
          /\ UNCHANGED sess
    /\ over' = [over EXCEPT ![t] = FALSE]
    /\ UNCHANGED <<renewal, age, refresh, cookie, tokens, file, disk, left,
                   unsynced, store, snap, waiters, posts>>

(* ---- A renewal's save: SAVED                                            *)
(* STORED takes STORE-LOCK, under no TABLE-LOCK.                           *)
SaveLock(t) ==
    /\ pc[t] = "saving"
    /\ store = "none"
    /\ store' = t
    /\ pc' = [pc EXCEPT ![t] = "reading"]
    /\ UNCHANGED <<sess, renewal, age, refresh, cookie, tokens, file, disk,
                   left, unsynced, snap>>
    /\ UNCHANGED wait

(* SAVE-HELD's TABLED HELD-TEXT?: the session's text when held; when not,  *)
(* nothing is written and STORED releases STORE-LOCK.                      *)
SaveRead(t) ==
    /\ pc[t] = "reading"
    /\ IF sess = "held"
          THEN /\ snap' = tokens
               /\ pc' = [pc EXCEPT ![t] = "writing"]
               /\ UNCHANGED store
          ELSE /\ store' = "none"
               /\ pc' = [pc EXCEPT ![t] = "settling"]
               /\ UNCHANGED snap
    /\ UNCHANGED <<sess, renewal, age, refresh, cookie, tokens, file, disk,
                   left, unsynced>>
    /\ UNCHANGED wait

(* WRITTEN, holding STORE-LOCK and no TABLE-LOCK: the file renamed over    *)
(* the old one, the directory synced, PLAIN cut to 0. A write that fails,  *)
(* which is logged and may leave the file one change behind, is not        *)
(* modelled.                                                               *)
SaveWrite(t) ==
    /\ pc[t] = "writing"
    /\ file' = snap
    /\ disk' = snap
    /\ snap' = "none"
    /\ store' = "none"
    /\ pc' = [pc EXCEPT ![t] = "settling"]
    /\ UNCHANGED <<sess, renewal, age, refresh, cookie, tokens, left,
                   unsynced>>
    /\ UNCHANGED wait

(* ---- A removal after a drop: ADMISSION's FORGOTTEN, one hold of         *)
(* STORE-LOCK. A failed one throws, and the guard's request answers 500.   *)
Forget(t) ==
    /\ pc[t] = "burying"
    /\ store = "none"
    /\ Remove
    /\ pc' = [pc EXCEPT ![t] = "idle"]
    /\ UNCHANGED <<sess, renewal, age, refresh, cookie, tokens, store,
                   snap>>
    /\ UNCHANGED wait

(* ---- REVOKED: STORED around UNFILED, then TABLED DROPPED                *)
(* END's, for a cookie whose session a sign-in gave, held or dropped since *)
(* by another task, or by an END that failed; the removal does not ask     *)
(* which.                                                                  *)
End(t) ==
    /\ pc[t] = "idle"
    /\ cookie
    /\ sess \in {"held", "gone"}
    /\ store = "none"
    /\ store' = t
    /\ pc' = [pc EXCEPT ![t] = "ending"]
    /\ UNCHANGED <<sess, renewal, age, refresh, cookie, tokens, file, disk,
                   left, unsynced, snap>>
    /\ UNCHANGED wait

(* REFRESHED's, after E-REJECTED.                                          *)
Reject(t) ==
    /\ pc[t] = "dropping"
    /\ store = "none"
    /\ store' = t
    /\ pc' = [pc EXCEPT ![t] = "rejecting"]
    /\ UNCHANGED <<sess, renewal, age, refresh, cookie, tokens, file, disk,
                   left, unsynced, snap>>
    /\ UNCHANGED wait

(* UNFILED; one that fails throws after Leave.                             *)
Unfile(t) ==
    /\ pc[t] \in {"ending", "rejecting"}
    /\ Remove
    /\ pc' = [pc EXCEPT ![t] = IF pc[t] = "ending" THEN "leaving"
                               ELSE "parting"]
    /\ UNCHANGED <<sess, renewal, age, refresh, cookie, tokens, store,
                   snap>>
    /\ UNCHANGED wait

(* DROPPED, then STORED releases STORE-LOCK. The session is ended from     *)
(* here, whichever task took it out, when the removal did not fail: END    *)
(* answers success and clears the cookie. After a failed one the session   *)
(* is gone and REVOKED throws: END answers 500 and keeps the cookie, and   *)
(* END asked again removes the file and syncs again, the sync alone when   *)
(* no file is seen and the last sync failed; one already ended stays so,   *)
(* its removal synced before. STORE-LOCK has kept left what this task's    *)
(* Unfile made it.                                                         *)
Leave(t) ==
    /\ pc[t] \in Between
    /\ sess' = IF left /\ sess # "ended" THEN "gone" ELSE "ended"
    /\ store' = "none"
    /\ pc' = [pc EXCEPT ![t] = IF pc[t] = "leaving" THEN "idle"
                               ELSE "settling"]
    /\ UNCHANGED <<renewal, age, refresh, cookie, tokens, file, disk, left,
                   unsynced, snap>>
    /\ UNCHANGED wait

(* ---- The ask, holding no lock                                           *)
(* BEARER:REFRESH ends with tokens, E-REJECTED, or any other end.          *)
Answer(t) ==
    /\ pc[t] = "asking"
    /\ \E r \in {"applying", "dropping", "settling"} :
           pc' = [pc EXCEPT ![t] = r]
    /\ UNCHANGED <<sess, renewal, age, refresh, cookie, tokens, file, disk,
                   left, unsynced, store, snap>>
    /\ UNCHANGED wait

(* ---- Time: a fresh session goes stale, a stale one's token expires.     *)
Stale ==
    /\ age \in {"fresh", "stale"}
    /\ age' = IF age = "fresh" THEN "stale" ELSE "expired"
    /\ UNCHANGED <<sess, renewal, refresh, cookie, pc, tokens, file, disk,
                   left, unsynced, store, snap>>
    /\ UNCHANGED wait

(* ---- A restart: the process ends, or HTTP:STOP halts every task, at any *)
(* step, the directory staying as seen, or a power loss makes it what the  *)
(* disk holds; then START, which runs before HTTP serves, so no task steps *)
(* inside it. Memory is lost and both locks with it, START makes WAKE and  *)
(* WAITERS again; DROP-ALL frees what a STOP left without touching files;  *)
(* LOAD reads each file under STORE-LOCK and links its session (READ-IN),  *)
(* settled (MADE), with the file's tokens: those a lost save was to        *)
(* replace, which were stale. A removal that did not fail stays done:      *)
(* Unfile ends with no file on the disk, so before Leave. LOAD then syncs  *)
(* the directory, so the disk holds what it read; a START whose sync fails *)
(* serves nobody, and the next is this step again. A file a failed removal *)
(* left, or whose unlink a power loss undid, is read like any other: a     *)
(* swept session is held idle, and one whose END answered 500 is still     *)
(* signed in. A sign-in that had not yet written its file is lost. A file  *)
(* that does not open or parse is removed (DISCARDED), as is one a save    *)
(* left unrenamed; the model has one key and whole files, so none.         *)
Restart ==
    \E f \in {file, disk} :
        /\ file' = f
        /\ disk' = f
        /\ sess' = IF f # "none" THEN "held"
                   ELSE IF sess = "ended"
                           \/ (sess = "new" /\ ~Doing({"filing"}))
                       THEN sess
                   ELSE "gone"
        /\ tokens' = IF f # "none" THEN f ELSE tokens
        /\ age' = IF f \in {"none", tokens} THEN age ELSE "stale"
        /\ renewal' = "settled"
        /\ pc' = [t \in Tasks |-> "idle"]
        /\ left' = FALSE
        /\ unsynced' = FALSE
        /\ store' = "none"
        /\ snap' = "none"
        /\ waiters' = 0
        /\ posts' = 0
        /\ over' = [t \in Tasks |-> FALSE]
        /\ UNCHANGED <<refresh, cookie>>

Run(t) ==
    \/ Answer(t) \/ Apply(t) \/ Settle(t)
    \/ SaveLock(t) \/ SaveRead(t) \/ SaveWrite(t)
    \/ Forget(t) \/ Reject(t) \/ Unfile(t) \/ Leave(t)
    \/ File(t) \/ Link(t) \/ Clear(t)
    \/ Take(t) \/ Check(t) \/ Woken(t)

Next ==
    \/ Stale
    \/ Restart
    \/ Foreign
    \/ \E t \in Tasks :
           SignIn(t) \/ Look(t) \/ Drop(t) \/ Sweep(t) \/ End(t) \/ Run(t)

(* An ask ends: BEARER bounds the token endpoint's whole answer            *)
(* (TOKEN-TIMEOUT-MS), and a halt ends it too. The steps after it each run *)
(* on once begun, as do a drop's, a sign-in's and a waiter's. Strong       *)
(* fairness, since other tasks may take STORE-LOCK again and again while   *)
(* one waits for it, and other waiters WAKE's posts while one waits on it: *)
(* it assumes neither the OS mutex nor WAKE starves a task for ever, which *)
(* no OS promises. Sign-ins, guards, drops, time, restarts and another     *)
(* session's settles are not fair.                                         *)
Spec == Init /\ [][Next]_vars /\ \A t \in Tasks : SF_vars(Run(t))

TypeOK ==
    /\ sess \in {"new", "held", "ended", "gone"}
    /\ renewal \in {"settled", "asking"}
    /\ age \in {"fresh", "stale", "expired"}
    /\ refresh \in BOOLEAN
    /\ cookie \in BOOLEAN
    /\ pc \in [Tasks -> {"idle", "filing", "linking"}
                        \cup Renewing \cup Dropping \cup Waiting]
    /\ tokens \in Values
    /\ file \in Values \cup {"none"}
    /\ disk \in Values \cup {"none"}
    /\ left \in BOOLEAN
    /\ unsynced \in BOOLEAN
    /\ store \in Tasks \cup {"none"}
    /\ snap \in Values \cup {"none"}
    /\ waiters \in 0..Cardinality(Tasks)
    /\ posts \in 0..Cardinality(Tasks)
    /\ over \in [Tasks -> BOOLEAN]

(* At most one ask is in flight for the session, from CLAIMED to SETTLED.  *)
OneAsk == Cardinality({t \in Tasks : pc[t] \in Renewing}) <= 1

(* A held session is asking exactly while its renewer's ask is in flight.  *)
Agrees == sess = "held" => (renewal = "asking" <=> Doing(Renewing))

(* A result is written only into a session still held.                     *)
ApplyHeld == [][(tokens' # tokens /\ ~Restart) => sess = "held"]_vars

(* Every ask ends with the session settled or dropped.                     *)
Ends == \A t \in Tasks :
    pc[t] = "asking" ~>
        (pc[t] = "idle" /\ (sess # "held" \/ renewal = "settled"))

(* No session is in memory without its file, but between REVOKED's steps.  *)
Filed == (sess = "held" /\ ~Doing(Between)) => file # "none"

(* A file holds its session's last change once no save is under way, and   *)
(* is gone once the session is dropped and no drop is under way, a save    *)
(* that raced the drop included, unless its removal failed.                *)
FileFollows ==
    /\ (sess = "held" /\ ~Doing(Saving \cup Between)) => file = tokens
    /\ (sess \in {"ended", "gone"} /\ ~left /\ ~Doing(Dropping)) =>
           file = "none"

(* A dropped session's file goes, unless its removal fails or a restart    *)
(* reads it back first.                                                    *)
FileGoes ==
    sess \in {"ended", "gone"} ~> (file = "none" \/ left \/ sess = "held")

(* WAKE owes one post to each waiting task, counted in WAITERS until the   *)
(* settle posts it: no wake is lost and none is spare.                     *)
PostsOwed ==
    posts + waiters = Cardinality({t \in Tasks : pc[t] = "waiting"})

(* A waiter whose round has not passed, the session held, has the renewal  *)
(* it waits for in flight.                                                 *)
WaitHasAsk ==
    \A t \in Tasks :
        (pc[t] \in {"waiting", "checking"} /\ ~over[t] /\ sess = "held")
            => Doing(Renewing)

(* A waiter never renews: only an idle guard's look makes a renewer.       *)
WaiterNeverRenews ==
    [][\A t \in Tasks : pc[t] \in Waiting => pc'[t] \notin Renewing]_vars

(* A waiter answers 503 only once the round it was counted in has passed:  *)
(* the renewal it waited for has settled, so it ends with that renewal's   *)
(* outcome, or a later one's, never while the session still asks in that   *)
(* round.                                                                  *)
WaiterOutcome ==
    [][\A t \in Tasks :
          (Woken(t) /\ pc'[t] = "idle" /\ sess = "held"
           /\ age = "expired") => over[t]]_vars

(* Every waiter ends: its renewal settles and a post reaches it.           *)
WaitEnds == \A t \in Tasks : pc[t] \in Waiting ~> pc[t] \notin Waiting

(* STORE-LOCK is held exactly in the phases whose code holds it.           *)
StoreHeld == \A t \in Tasks : store = t <=> pc[t] \in Storing

(* A session whose END answered success, or that a rejected refresh ended  *)
(* with its file, is never held again, by a restart or a power loss.       *)
EndedStays == [][sess = "ended" => sess' = "ended"]_vars
=============================================================================
