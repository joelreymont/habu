----------------------------- MODULE BearerRows -----------------------------
\* BEARER's kept rows and its pool of CURL handles (src/lib/net/bearer.f), as
\* tasks calling CURRENT move them. A task calls CURRENT on a key, the
\* client's own scope or a person's assertion, any number of times.
\* ENTRY-FOR, under ENTRIES-LOCK, finds the key's row and hands it out, a user
\* gained; a key no row has gets a new row, linked, with one user, and a
\* person's new key first unlinks and frees every idle person row whose token
\* STALE? finds stale (ADDED). GUARDED reads the row's asks count with atomic@,
\* then takes the row's lock, and under it WAITED throws the failure of an ask
\* that ended after that read, FRESH asks again when STALE?, and the quotation
\* runs on the kept token. HELD's end releases the row's lock and runs LET-GO
\* under ENTRIES-LOCK, the user lost. An ask is TOKEN's EXCHANGE: TAKEN pops an
\* idle handle under POOL-LOCK (IDLE-HANDLE) or makes one (NEW-HANDLE), the
\* transfer answers or fails, and GIVEN-BACK resets an answered handle and
\* pushes it on the pool under POOL-LOCK, or cleans it up when RESET or growing
\* the pool fails; a failed transfer's handle is cleaned up. KEEP and ENDED then
\* record the ask's outcome under the row's lock.
\*
\* Each step below is one atomic step of an interleaving. A step under a lock
\* that no other task's step reads apart from the lock is folded into the
\* lock's take or release: ENTRY-FOR and LET-GO are each one step, ENTRIES-LOCK
\* taken and released in it; IDLE-HANDLE is one step under POOL-LOCK; WAITED
\* and FRESH's STALE? fold into the row lock's take, the quotation into its
\* release, KEEP and ENDED into the step that ends EXCHANGE. A WAITED that
\* throws takes and releases the row's lock in one step. GIVEN-BACK's push
\* reads the pool's count in one step and writes the cell and count in the
\* next, so a push outside POOL-LOCK interleaves with another pool access.
\*
\* The asks count is a natural; GUARDED compares it with the count read
\* before the lock only to learn whether an ask ended since, which ended
\* holds. A kept token goes stale at any time (Expire), when its life
\* passes, and a token may be stale when kept, its ask outlasting its life
\* or the life LEEWAY-S or less: every clock and life does one of these, so
\* neither is held. CLIENT!'s DROP-KEPT, the key set's fetch,
\* IDENTITY-TOKEN's and USER-IDENTITY-TOKEN's rows, which ENTRY-FOR, GUARDED
\* and LET-GO treat as own rows, and the HTTP slot tables are left out.
EXTENDS Naturals, FiniteSets

\* Two tasks, the own key and two person keys, and two CURL handles. Every
\* property's race is between two tasks: a sweep against a user of the row
\* it frees, a waiter against a failed ask, a later call against that
\* failure, two pushes, two asks at once. Two handles let two asks on
\* different rows hold one each. CURL:INIT may fail at any
\* ask. Two person keys let one person's new key free another's idle stale
\* row. A key has one row at most, linked under ENTRIES-LOCK, so the rows are
\* indexed by key; a row freed while a task still held it would be one
\* FreedIdle rejects at the step that frees it.
Tasks == {"t1", "t2"}
Own == "own"
Persons == {"p1", "p2"}
Keys == {Own} \cup Persons
Handles == {"h1", "h2"}
Rows == Keys
Cells == 1..(Cardinality(Handles) + 1)
Nobody == "none"
NoRow == "no row"

\* A task's place in a call: idle between calls; rows before ENTRY-FOR; read
\* before GUARDED's atomic@ of asks; lock waiting on the row's lock; pop
\* before IDLE-HANDLE; new in NEW-HANDLE; xfer in the transfer; push and
\* push2 in GIVEN-BACK's push; quote in the quotation; letgo before LET-GO.
Places == {"idle", "rows", "read", "lock", "pop", "new", "xfer", "push",
           "push2", "quote", "letgo"}

\* The places where the next step takes ENTRIES-LOCK.
RowsPlaces == {"rows", "letgo"}

\* pc, key, row: each task's place, its call's key and the row ENTRY-FOR
\* handed it, NoRow outside ENTRY-FOR..LET-GO. ended: an ask on its row ended
\* since GUARDED read the asks count. hand: the handle its ask holds. cnt:
\* the pool count its push read.
\* poolLock: POOL-LOCK's holder.
\* alloc, users, lock: each key has a linked row, its users and its lock's
\* holder. state and fresh: whether a token is kept or the last ask failed,
\* and whether a kept token is not yet stale. The code a failed ask kept is
\* the row's alone: only ENDED writes it, so a throw of the row's failure is
\* that ask's.
\* cell, len: the pool's cells and count. gone: the handles not made or
\* cleaned up.
VARIABLES pc, key, row, ended, hand, cnt,
          poolLock,
          alloc, users, lock, state, fresh,
          cell, len, gone

task == <<pc, key, row, ended, hand, cnt>>
rows == <<alloc, users, lock, state, fresh>>
pool == <<poolLock, cell, len, gone>>
vars == <<task, rows, pool>>

Init ==
    /\ pc = [t \in Tasks |-> "idle"]
    /\ key = [t \in Tasks |-> Nobody]
    /\ row = [t \in Tasks |-> NoRow]
    /\ ended = [t \in Tasks |-> FALSE]
    /\ hand = [t \in Tasks |-> Nobody]
    /\ cnt = [t \in Tasks |-> 0]
    /\ poolLock = Nobody
    /\ alloc = [r \in Rows |-> FALSE]
    /\ users = [r \in Rows |-> 0]
    /\ lock = [r \in Rows |-> Nobody]
    /\ state = [r \in Rows |-> "empty"]
    /\ fresh = [r \in Rows |-> FALSE]
    /\ cell = [i \in Cells |-> Nobody]
    /\ len = 0
    /\ gone = Handles

\* STALE?: no token kept, the last ask failed, or the kept one's life passed.
Stale(r) == state[r] # "kept" \/ ~fresh[r]

\* The person rows ADDED frees for a person's new key: idle and stale.
Swept == {r \in Persons : alloc[r] /\ users[r] = 0 /\ Stale(r)}

\* ---- CURRENT, ENTRY-FOR and GUARDED

Begin(t) ==
    /\ pc[t] = "idle"
    /\ \E k \in Keys : key' = [key EXCEPT ![t] = k]
    /\ pc' = [pc EXCEPT ![t] = "rows"]
    /\ UNCHANGED <<row, ended, hand, cnt, rows, pool>>

\* ENTRIES-LOCK taken, ENTRY-FOR run and ENTRIES-LOCK released: FOUND, else
\* ADDED (a person's sweep, then LINKED), then HANDED.
RowFor(t) ==
    LET k == key[t] IN
    /\ pc[t] = "rows"
    /\ pc' = [pc EXCEPT ![t] = "read"]
    /\ row' = [row EXCEPT ![t] = k]
    /\ IF alloc[k]
       THEN /\ users' = [users EXCEPT ![k] = @ + 1]
            /\ UNCHANGED <<alloc, lock, state, fresh>>
       ELSE LET freed == IF k \in Persons THEN Swept ELSE {}
                New(q) == q = k \/ q \in freed
            IN /\ alloc' = [q \in Rows |->
                                q = k \/ (alloc[q] /\ q \notin freed)]
               /\ users' = [users EXCEPT ![k] = 1]
               /\ state' = [q \in Rows |->
                                IF New(q) THEN "empty" ELSE state[q]]
               /\ fresh' = [q \in Rows |->
                                IF New(q) THEN FALSE ELSE fresh[q]]
               /\ UNCHANGED lock
    /\ UNCHANGED <<key, ended, hand, cnt, pool>>

\* GUARDED's atomic@ of the row's asks, before its lock.
Read(t) ==
    /\ pc[t] = "read"
    /\ pc' = [pc EXCEPT ![t] = "lock"]
    /\ UNCHANGED <<key, row, ended, hand, cnt, rows, pool>>

\* The row's lock taken; WAITED throws a failed ask that ended since the
\* read, the lock released at once; else FRESH asks when STALE?, or the
\* quotation follows.
Lock(t) ==
    LET r == row[t] IN
    /\ pc[t] = "lock"
    /\ lock[r] = Nobody
    /\ ended' = [ended EXCEPT ![t] = FALSE]
    /\ IF ended[t] /\ state[r] = "failed"
       THEN /\ pc' = [pc EXCEPT ![t] = "letgo"]
            /\ UNCHANGED lock
       ELSE /\ lock' = [lock EXCEPT ![r] = t]
            /\ pc' = [pc EXCEPT ![t] = IF Stale(r) THEN "pop" ELSE "quote"]
    /\ UNCHANGED <<key, row, hand, cnt,
                   alloc, users, state, fresh, pool>>

\* The quotation runs on the kept token; the row's lock is released.
Quote(t) ==
    /\ pc[t] = "quote"
    /\ lock' = [lock EXCEPT ![row[t]] = Nobody]
    /\ pc' = [pc EXCEPT ![t] = "letgo"]
    /\ UNCHANGED <<key, row, ended, hand, cnt,
                   alloc, users, state, fresh, pool>>

\* ENTRIES-LOCK taken, LET-GO run and ENTRIES-LOCK released: the row loses its
\* user.
LetGo(t) ==
    /\ pc[t] = "letgo"
    /\ users' = [users EXCEPT ![row[t]] = @ - 1]
    /\ row' = [row EXCEPT ![t] = NoRow]
    /\ key' = [key EXCEPT ![t] = Nobody]
    /\ pc' = [pc EXCEPT ![t] = "idle"]
    /\ UNCHANGED <<ended, hand, cnt,
                   alloc, lock, state, fresh, pool>>

\* ---- The ask: TAKEN, the transfer, GIVEN-BACK, then KEEP and ENDED

\* KEEP and ENDED under the row's lock: an answer is kept, fresh or already
\* stale; a failure is kept. Every task that read the asks count and waits
\* on the lock learns an ask ended. A failure is thrown, the row's lock
\* released; an answer goes on to the quotation.
Ends(t, ok) ==
    LET r == row[t] IN
    /\ state' = [state EXCEPT ![r] = IF ok THEN "kept" ELSE "failed"]
    /\ \E f \in BOOLEAN : fresh' = [fresh EXCEPT ![r] = ok /\ f]
    /\ ended' = [u \in Tasks |-> IF pc[u] = "lock" /\ row[u] = r THEN TRUE
                                 ELSE ended[u]]
    /\ IF ok
       THEN /\ pc' = [pc EXCEPT ![t] = "quote"]
            /\ UNCHANGED lock
       ELSE /\ pc' = [pc EXCEPT ![t] = "letgo"]
            /\ lock' = [lock EXCEPT ![r] = Nobody]

\* IDLE-HANDLE: under POOL-LOCK, the last handle taken and the count
\* lowered, or none.
Pop(t) ==
    /\ pc[t] = "pop"
    /\ poolLock = Nobody
    /\ IF len = 0
       THEN /\ pc' = [pc EXCEPT ![t] = "new"]
            /\ UNCHANGED <<hand, cell, len>>
       ELSE /\ hand' = [hand EXCEPT ![t] = cell[len]]
            /\ cell' = [cell EXCEPT ![len] = Nobody]
            /\ len' = len - 1
            /\ pc' = [pc EXCEPT ![t] = "xfer"]
    /\ UNCHANGED <<key, row, ended, cnt, rows, poolLock, gone>>

\* NEW-HANDLE: CURL:INIT makes a handle, or fails and the ask fails.
New(t) ==
    /\ pc[t] = "new"
    /\ \/ \E h \in gone :
             /\ hand' = [hand EXCEPT ![t] = h]
             /\ gone' = gone \ {h}
             /\ pc' = [pc EXCEPT ![t] = "xfer"]
             /\ UNCHANGED <<ended, lock, state, fresh>>
       \/ /\ Ends(t, FALSE)
          /\ UNCHANGED <<hand, gone>>
    /\ UNCHANGED <<key, row, cnt, alloc, users, poolLock, cell, len>>

\* The transfer fails and its handle is cleaned up; or it answers and
\* GIVEN-BACK's RESET fails, the handle cleaned up; or it answers and the
\* handle is to be pushed.
Xfer(t) ==
    /\ pc[t] = "xfer"
    /\ \/ /\ \E ok \in BOOLEAN : Ends(t, ok)
          /\ hand' = [hand EXCEPT ![t] = Nobody]
          /\ gone' = gone \cup {hand[t]}
       \/ /\ pc' = [pc EXCEPT ![t] = "push"]
          /\ UNCHANGED <<ended, hand, lock, state, fresh, gone>>
    /\ UNCHANGED <<key, row, cnt, alloc, users, poolLock, cell, len>>

\* GIVEN-BACK's push: POOL-LOCK taken and the count read.
Push(t) ==
    /\ pc[t] = "push"
    /\ poolLock = Nobody
    /\ poolLock' = t
    /\ cnt' = [cnt EXCEPT ![t] = len]
    /\ pc' = [pc EXCEPT ![t] = "push2"]
    /\ UNCHANGED <<key, row, ended, hand, rows, cell, len, gone>>

\* The handle stored past the count read and the count raised, the ask
\* answered; or making or growing the vector fails, the handle is cleaned
\* up and the ask fails. POOL-LOCK released.
Push2(t) ==
    LET c == cnt[t] IN
    /\ pc[t] = "push2"
    /\ poolLock' = Nobody
    /\ cnt' = [cnt EXCEPT ![t] = 0]
    /\ hand' = [hand EXCEPT ![t] = Nobody]
    /\ \/ /\ cell' = [cell EXCEPT ![c + 1] = hand[t]]
          /\ len' = c + 1
          /\ Ends(t, TRUE)
          /\ UNCHANGED gone
       \/ /\ gone' = gone \cup {hand[t]}
          /\ Ends(t, FALSE)
          /\ UNCHANGED <<cell, len>>
    /\ UNCHANGED <<key, row, alloc, users>>

\* ---- Time

\* A kept token's life passes.
Expire(r) ==
    /\ state[r] = "kept"
    /\ fresh[r]
    /\ fresh' = [fresh EXCEPT ![r] = FALSE]
    /\ UNCHANGED <<task, alloc, users, lock, state, pool>>

Step(t) ==
    \/ RowFor(t) \/ Read(t) \/ Lock(t) \/ Quote(t) \/ LetGo(t)
    \/ Pop(t) \/ New(t) \/ Xfer(t) \/ Push(t) \/ Push2(t)

Next == (\E r \in Rows : Expire(r)) \/ \E t \in Tasks : Begin(t) \/ Step(t)

\* A task may stop calling; once in a call, each of its steps is weakly fair,
\* and a lock's take strongly fair: a waiter on a mutex that is free again
\* and again gets it. Weak fairness alone lets another task's calls overtake
\* a waiter on POOL-LOCK or a row's lock forever, each push holding the lock
\* for a step, which TASK:GET's mutex does not rule out.
Spec ==
    /\ Init /\ [][Next]_vars
    /\ \A t \in Tasks : /\ WF_vars(Step(t))
                        /\ SF_vars(Lock(t)) /\ SF_vars(Pop(t))
                        /\ SF_vars(Push(t))

TypeOK ==
    /\ pc \in [Tasks -> Places]
    /\ key \in [Tasks -> Keys \cup {Nobody}]
    /\ row \in [Tasks -> Rows \cup {NoRow}]
    /\ ended \in [Tasks -> BOOLEAN]
    /\ hand \in [Tasks -> Handles \cup {Nobody}]
    /\ cnt \in [Tasks -> 0..Cardinality(Handles)]
    /\ poolLock \in Tasks \cup {Nobody}
    /\ alloc \in [Rows -> BOOLEAN]
    /\ users \in [Rows -> 0..Cardinality(Tasks)]
    /\ lock \in [Rows -> Tasks \cup {Nobody}]
    /\ state \in [Rows -> {"empty", "kept", "failed"}]
    /\ fresh \in [Rows -> BOOLEAN]
    /\ cell \in [Cells -> Handles \cup {Nobody}]
    /\ len \in 0..Cardinality(Handles)
    /\ gone \subseteq Handles

\* No handle is held by two tasks, and every handle is in exactly one place:
\* an ask's, the pool's first len cells, or cleaned up (gone). TAKEN and
\* GIVEN-BACK under POOL-LOCK lose and share none.
HandleOnce ==
    /\ \A i \in 1..len : cell[i] \in Handles
    /\ \A h \in Handles :
           Cardinality({t \in Tasks : hand[t] = h})
         + Cardinality({i \in 1..len : cell[i] = h})
         + (IF h \in gone THEN 1 ELSE 0) = 1

\* A handed-out row is linked, the task's key's, and counts the task among
\* its users; a row's lock is held by one of its users. HANDED and LET-GO
\* keep users exact.
RowsHeld ==
    /\ \A t \in Tasks : row[t] # NoRow => alloc[row[t]] /\ row[t] = key[t]
    /\ \A r \in Rows : alloc[r] =>
           users[r] = Cardinality({t \in Tasks : row[t] = r})
    /\ \A r \in Rows : lock[r] # Nobody => row[lock[r]] = r

\* A freed row has no users, and no task holds, waits on or is about to take
\* its lock: ADDED frees only idle rows.
FreedIdle ==
    [][\A r \in Rows : alloc[r] /\ ~alloc'[r] =>
           /\ users[r] = 0
           /\ lock[r] = Nobody
           /\ \A t \in Tasks : row[t] # r]_vars

\* ENTRIES-LOCK and POOL-LOCK are never held by one task together, and a task
\* takes ENTRIES-LOCK only while it holds no row's lock: ENTRY-FOR and LET-GO
\* run outside GUARDED, EXCHANGE inside it. A task holds one row's lock at most.
LockOrder ==
    /\ \A t \in Tasks : pc[t] \in RowsPlaces =>
           /\ poolLock # t
           /\ \A r \in Rows : lock[r] # t
    /\ \A t \in Tasks : Cardinality({r \in Rows : lock[r] = t}) <= 1

\* While a call runs, some call can take a step: no task waits on a lock in a
\* cycle.
NoDeadlock ==
    (\E t \in Tasks : pc[t] # "idle") =>
        \E t \in Tasks : pc[t] # "idle" /\ ENABLED Step(t)

\* The quotation runs under the row's lock on a token kept for its own key;
\* a token FRESH did not ask for was not stale when FRESH checked it.
QuoteFresh ==
    [][\A t \in Tasks : pc[t] = "quote" /\ pc'[t] = "letgo" =>
           LET r == row[t] IN
           /\ lock[r] = t
           /\ state[r] = "kept"
           /\ r = key[t]]_vars
FreshFound ==
    [][\A t \in Tasks : pc[t] = "lock" /\ pc'[t] = "quote" =>
           state[row[t]] = "kept" /\ fresh[row[t]]]_vars

\* WAITED throws only to a task that waited on a failed ask, the failure of
\* the last ask that ended after its read of asks; a call that read asks
\* after a failure ended takes the lock and asks again.
WaitThrows ==
    [][\A t \in Tasks : pc[t] = "lock" /\ pc'[t] = "letgo" =>
           /\ ended[t]
           /\ state[row[t]] = "failed"]_vars
AsksAgain ==
    [][\A t \in Tasks :
           pc[t] = "lock" /\ pc'[t] # "lock" /\ ~ended[t]
           /\ state[row[t]] = "failed" => pc'[t] = "pop"]_vars

\* Every call ends.
CallsEnd == \A t \in Tasks : pc[t] # "idle" ~> pc[t] = "idle"
=============================================================================
