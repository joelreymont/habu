-------------------------------- MODULE Pool --------------------------------
\* The pool of entries (src/lib/pool.f) as tasks claim, open, find, use,
\* retire and release entries. An entry is FREE (on the free stack or never
\* claimed), HELD (by one task), OPEN (findable by its handle) or SPENT.
\* CLAIM pops the free stack or, with the stack empty, takes the entry
\* numbered `unused`; OPEN, at most once per CLAIM, makes the claimed entry
\* OPEN; RETIRE makes an OPEN entry HELD by the task whose atomic-cas wins,
\* which only RELEASEs it; RELEASE makes a HELD entry FREE and pushes it, or
\* leaves it SPENT when its next odd generation would pass GenMax, GEN-MAX
\* in the code, so no handle has a generation past GenMax. OPEN once per
\* CLAIM is the callers' contract, which no step checks.
\*
\* An entry's state is one cell, its generation times Half (2^32 in the code)
\* plus its count of users. The generation is even while the entry is FREE or
\* HELD and odd while it is OPEN; a handle is an entry and an odd generation.
\* OPEN adds Half; FIND loads the cell and answers the entry when its
\* generation is the handle's; USE adds 1 and, when the value the add
\* answers shows the handle's generation, counts the task a user until DONE
\* adds -1, else adds -1 at once; RETIRE loads the cell, atomic-cas's it to
\* the next generation while the generation is the handle's, and the winner
\* waits until the users read 0. A stale USE thus only moves the users up
\* and back down, and the RETIRE that wins returns only once no user of its
\* generation is left.
\*
\* Entries sit in chunks that are only ever linked, chunk c holding
\* ChunkEntries * 2^(c-1) entries. A fresh take reads `unused`, links the
\* chunk holding that entry by atomic-cas when none is linked, then
\* atomic-cas's `unused` one up, so every entry below `unused` is in a linked
\* chunk. The stack's head is its top entry (0: empty) and a count modulo
\* TagMod, the code's 2^32, that every pop and push adds one to. A pop reads
\* the head, then the top entry's next, then atomic-cas's the head to that
\* next; a push reads the head and stores its top as the entry's next, then
\* atomic-cas's the head to the entry; a lost atomic-cas starts again from
\* the head.
\*
\* Each step below is one atomic step of an interleaving: atomic-add is
\* LDADDAL on arm64 and lock xadd on x86-64, atomic-cas CASAL and lock
\* cmpxchg, atomic@ LDAR and a plain load under TSO, so these accesses are
\* sequentially consistent with each other. A lost atomic-cas changes
\* nothing, so it joins the load that follows it. A push's store of next is
\* plain, released by its atomic-cas, and joins its read of the head; no
\* reader of the entry's next can tell. RELEASE's load of its own cell joins
\* the push's first step, since only OPEN and RETIRE move a generation and
\* neither moves a HELD entry's. FIND's compare of the entry with `unused`
\* joins its load of the cell, since `unused` only grows. What an entry holds
\* beyond its state cell, a library's fill and teardown, is left out.
EXTENDS Naturals, FiniteSets

\* Tasks: the tasks. ChunkEntries: the entries of the first chunk. Chunks:
\* the chunks that may be linked. Claims: the claims of all entries; a lost
\* pop needs another task's claim or push, so a claim's retries end within
\* them. GenMax: the largest generation a handle holds, odd. Half: the users
\* a state cell tells apart, above the count of Tasks. TagMod: the counts the
\* stack's head tells apart; above twice Claims, the most pops and pushes, it
\* never wraps within one pop.
CONSTANTS Tasks, ChunkEntries, Chunks, Claims, GenMax, Half, TagMod

MaxEntry == ChunkEntries * (2^Chunks - 1)
Entries == 1..MaxEntry
Empty == [top |-> 0, cnt |-> 0]
Heads == [top : 0..MaxEntry, cnt : 0..(TagMod - 1)]
NoHandle == [entry |-> 0, gen |-> 0, n |-> 0]

Gen(c) == c \div Half
Users(c) == c % Half
Odd(g) == g % 2 = 1

ChunkOf == [r \in Entries |->
              CHOOSE c \in 1..Chunks :
                  /\ ChunkEntries * (2^(c - 1) - 1) < r
                  /\ r <= ChunkEntries * (2^c - 1)]

\* Each task's place: idle in its own code; claim before a pop reads the
\* head, below before it reads the top's next, take before its atomic-cas;
\* fresh before a fresh take reads `unused`, link before it links the
\* chunk, bump before its atomic-cas of `unused`; pushcas before a push's
\* atomic-cas; unuse before a USE that found another generation adds -1;
\* work between a USE that counted the task and its work, done before its
\* DONE; rcas before RETIRE's atomic-cas, wait while the winner waits for
\* the users.
Claiming == {"claim", "below", "take", "fresh", "link", "bump"}
Places == {"idle", "pushcas", "unuse", "work", "done", "rcas", "wait"}
              \cup Claiming

\* dir: each chunk's directory cell, 1 once linked. cell: each entry's state
\* cell. next: each entry's next, the entry below it on the stack. head: the
\* free stack's head. unused: the first entry never claimed.
\* History the code does not hold: status, each entry's state; held, the
\* entries each task holds; unopened, the entries held since a CLAIM and not
\* opened since; seq, the claims of each entry; opened, the
\* generation each entry's last OPEN answered; issued, the handles OPEN
\* answered, any of which any task may hold; retd, the handles whose
\* RETIRE returned an entry; claims, the claims of all entries.
\* pc: each task's place. tgt: the entry a fresh take reads or a push
\* pushes. seen, below: the head a pop or push read and the next a pop
\* read. hd: the handle a USE or RETIRE works on, with the entry's claims
\* when a USE counted the task. rv: the cell RETIRE last read.
VARIABLES dir, cell, next, head, unused,
          status, held, unopened, seq, opened, issued, retd, claims,
          pc, tgt, seen, below, hd, rv

pool == <<dir, cell, next, head, unused>>
ghost == <<status, held, unopened, seq, opened, issued, retd, claims>>
task == <<pc, tgt, seen, below, hd, rv>>
vars == <<pool, ghost, task>>

Linked == {r \in Entries : dir[ChunkOf[r]] = 1}

TypeOK ==
    /\ dir \in [1..Chunks -> {0, 1}]
    /\ cell \in [Entries -> Nat]
    /\ next \in [Entries -> 0..MaxEntry]
    /\ head \in Heads
    /\ unused \in 1..(MaxEntry + 1)
    /\ status \in [Entries -> {"FREE", "HELD", "OPEN", "SPENT"}]
    /\ held \in [Tasks -> SUBSET Entries]
    /\ unopened \subseteq Entries
    /\ seq \in [Entries -> 0..Claims]
    /\ opened \in [Entries -> Nat]
    /\ issued \subseteq [entry : Entries, gen : Nat]
    /\ retd \subseteq issued
    /\ claims \in 0..Claims
    /\ pc \in [Tasks -> Places]
    /\ tgt \in [Tasks -> 0..(MaxEntry + 1)]
    /\ seen \in [Tasks -> Heads]
    /\ below \in [Tasks -> 0..MaxEntry]
    /\ hd \in [Tasks -> [entry : 0..MaxEntry, gen : Nat, n : 0..Claims]]
    /\ rv \in [Tasks -> Nat]

Init ==
    /\ dir = [c \in 1..Chunks |-> 0]
    /\ cell = [r \in Entries |-> 0]
    /\ next = [r \in Entries |-> 0]
    /\ head = Empty
    /\ unused = 1
    /\ status = [r \in Entries |-> "FREE"]
    /\ held = [t \in Tasks |-> {}]
    /\ unopened = {}
    /\ seq = [r \in Entries |-> 0]
    /\ opened = [r \in Entries |-> 0]
    /\ issued = {}
    /\ retd = {}
    /\ claims = 0
    /\ pc = [t \in Tasks |-> "idle"]
    /\ tgt = [t \in Tasks |-> 0]
    /\ seen = [t \in Tasks |-> Empty]
    /\ below = [t \in Tasks |-> 0]
    /\ hd = [t \in Tasks |-> NoHandle]
    /\ rv = [t \in Tasks |-> 0]

Go(t, p) == pc' = [pc EXCEPT ![t] = p]

\* The head with top r, its count one more.
Bump(r) == [top |-> r, cnt |-> (head.cnt + 1) % TagMod]

\* FIND of the handle of entry r and generation g answers the entry.
Finds(r, g) == r < unused /\ Gen(cell[r]) = g /\ Odd(g)

\* Task t's claim wins entry r: HELD, t's and not yet opened.
Claimed(t, r) ==
    /\ status' = [status EXCEPT ![r] = "HELD"]
    /\ held' = [held EXCEPT ![t] = @ \cup {r}]
    /\ unopened' = unopened \cup {r}
    /\ seq' = [seq EXCEPT ![r] = @ + 1]
    /\ claims' = claims + 1
    /\ Go(t, "idle")

-----------------------------------------------------------------------------
\* CLAIM

\* The pop reads the head; an empty one sends CLAIM to a fresh take. An
\* idle task starts a claim only while one is left.
ReadHead(t) ==
    /\ \/ pc[t] = "claim"
       \/ pc[t] = "idle" /\ claims < Claims
    /\ IF head.top = 0
       THEN /\ Go(t, "fresh")
            /\ UNCHANGED seen
       ELSE /\ seen' = [seen EXCEPT ![t] = head]
            /\ Go(t, "below")
    /\ UNCHANGED <<pool, ghost, tgt, below, hd, rv>>

ReadNext(t) ==
    /\ pc[t] = "below"
    /\ below' = [below EXCEPT ![t] = next[seen[t].top]]
    /\ Go(t, "take")
    /\ UNCHANGED <<pool, ghost, tgt, seen, hd, rv>>

\* The pop's atomic-cas of the head it read to the next it read.
Take(t) ==
    /\ pc[t] = "take" /\ claims < Claims
    /\ IF head = seen[t]
       THEN /\ head' = Bump(below[t])
            /\ Claimed(t, seen[t].top)
       ELSE /\ Go(t, "claim")
            /\ UNCHANGED <<head, status, held, unopened, seq, claims>>
    /\ seen' = [seen EXCEPT ![t] = Empty]
    /\ below' = [below EXCEPT ![t] = 0]
    /\ UNCHANGED <<dir, cell, next, unused, opened, issued, retd,
                   tgt, hd, rv>>

\* A fresh take reads `unused`; past the last entry CLAIM throws E-FULL.
Fresh(t) ==
    /\ pc[t] = "fresh"
    /\ IF unused > MaxEntry
       THEN /\ Go(t, "idle")
            /\ UNCHANGED tgt
       ELSE /\ tgt' = [tgt EXCEPT ![t] = unused]
            /\ Go(t, "link")
    /\ UNCHANGED <<pool, ghost, seen, below, hd, rv>>

\* The atomic-cas that links the chunk holding the entry read, when none is;
\* a loser unmaps its own chunk, which nothing names.
Link(t) ==
    /\ pc[t] = "link"
    /\ dir' = [dir EXCEPT ![ChunkOf[tgt[t]]] = 1]
    /\ Go(t, "bump")
    /\ UNCHANGED <<cell, next, head, unused, ghost, tgt, seen, below, hd, rv>>

\* The atomic-cas of `unused` from the entry read to one more.
FreshCas(t) ==
    /\ pc[t] = "bump" /\ claims < Claims
    /\ IF unused = tgt[t]
       THEN /\ unused' = unused + 1
            /\ Claimed(t, tgt[t])
       ELSE /\ Go(t, "fresh")
            /\ UNCHANGED <<unused, status, held, unopened, seq, claims>>
    /\ tgt' = [tgt EXCEPT ![t] = 0]
    /\ UNCHANGED <<dir, cell, next, head, opened, issued, retd,
                   seen, below, hd, rv>>

\* The bound: no claim is left. Stands for a claim that goes on into
\* claims the bound leaves out.
Bound(t) ==
    /\ pc[t] \in Claiming /\ claims = Claims
    /\ Go(t, "idle")
    /\ tgt' = [tgt EXCEPT ![t] = 0]
    /\ seen' = [seen EXCEPT ![t] = Empty]
    /\ below' = [below EXCEPT ![t] = 0]
    /\ UNCHANGED <<pool, ghost, hd, rv>>

ClaimStep(t) ==
    ReadHead(t) \/ ReadNext(t) \/ Take(t) \/ Fresh(t) \/ Link(t)
        \/ FreshCas(t) \/ Bound(t)

-----------------------------------------------------------------------------
\* OPEN, USE and DONE

\* OPEN's atomic-add of one generation on an entry t claimed and has not
\* opened since; it answers the handle.
Open(t, r) ==
    LET g == Gen(cell[r]) + 1 IN
    /\ pc[t] = "idle" /\ r \in held[t] /\ r \in unopened
    /\ cell' = [cell EXCEPT ![r] = @ + Half]
    /\ status' = [status EXCEPT ![r] = "OPEN"]
    /\ held' = [held EXCEPT ![t] = @ \ {r}]
    /\ unopened' = unopened \ {r}
    /\ opened' = [opened EXCEPT ![r] = g]
    /\ issued' = issued \cup {[entry |-> r, gen |-> g]}
    /\ UNCHANGED <<dir, next, head, unused, seq, retd, claims, task>>

\* USE's atomic-add of 1; the value it answers shows the generation.
Use(t, h) ==
    /\ pc[t] = "idle" /\ h \in issued
    /\ cell' = [cell EXCEPT ![h.entry] = @ + 1]
    /\ IF Gen(cell[h.entry]) = h.gen
       THEN /\ hd' = [hd EXCEPT ![t] = [entry |-> h.entry, gen |-> h.gen,
                                        n |-> seq[h.entry]]]
            /\ Go(t, "work")
       ELSE /\ hd' = [hd EXCEPT ![t] = [entry |-> h.entry, gen |-> h.gen,
                                        n |-> 0]]
            /\ Go(t, "unuse")
    /\ UNCHANGED <<dir, next, head, unused, ghost, tgt, seen, below, rv>>

\* USE's atomic-add of -1 when the generation was not the handle's.
Unuse(t) ==
    /\ pc[t] = "unuse"
    /\ cell' = [cell EXCEPT ![hd[t].entry] = @ - 1]
    /\ hd' = [hd EXCEPT ![t] = NoHandle]
    /\ Go(t, "idle")
    /\ UNCHANGED <<dir, next, head, unused, ghost, tgt, seen, below, rv>>

\* A user's work on the entry and generation in hd.
Work(t) ==
    /\ pc[t] = "work"
    /\ Go(t, "done")
    /\ UNCHANGED <<pool, ghost, tgt, seen, below, hd, rv>>

\* DONE's atomic-add of -1.
Done(t) ==
    /\ pc[t] = "done"
    /\ cell' = [cell EXCEPT ![hd[t].entry] = @ - 1]
    /\ hd' = [hd EXCEPT ![t] = NoHandle]
    /\ Go(t, "idle")
    /\ UNCHANGED <<dir, next, head, unused, ghost, tgt, seen, below, rv>>

-----------------------------------------------------------------------------
\* RETIRE. A load that finds another generation answers 0 and changes
\* nothing, so only a load that finds the handle's is a step.

Retire(t, h) ==
    /\ pc[t] = "idle" /\ h \in issued
    /\ Gen(cell[h.entry]) = h.gen
    /\ rv' = [rv EXCEPT ![t] = cell[h.entry]]
    /\ hd' = [hd EXCEPT ![t] = [entry |-> h.entry, gen |-> h.gen, n |-> 0]]
    /\ Go(t, "rcas")
    /\ UNCHANGED <<pool, ghost, tgt, seen, below>>

\* The atomic-cas of the cell read to the next generation. A lost one
\* tries again while the generation is the handle's, else answers 0.
RetireCas(t) ==
    LET r == hd[t].entry IN
    /\ pc[t] = "rcas"
    /\ IF cell[r] = rv[t]
       THEN /\ cell' = [cell EXCEPT ![r] = @ + Half]
            /\ status' = [status EXCEPT ![r] = "HELD"]
            /\ held' = [held EXCEPT ![t] = @ \cup {r}]
            /\ Go(t, "wait")
            /\ UNCHANGED <<unopened, hd, rv>>
       ELSE /\ UNCHANGED <<cell, status, held, unopened>>
            /\ IF Gen(cell[r]) = hd[t].gen
               THEN /\ rv' = [rv EXCEPT ![t] = cell[r]]
                    /\ UNCHANGED <<pc, hd>>
               ELSE /\ rv' = [rv EXCEPT ![t] = 0]
                    /\ hd' = [hd EXCEPT ![t] = NoHandle]
                    /\ Go(t, "idle")
    /\ UNCHANGED <<dir, next, head, unused, seq, opened, issued, retd,
                   claims, tgt, seen, below>>

\* The winner's wait: a load that reads users is a step only when they are
\* 0, and RETIRE then answers the entry.
RetireEnd(t) ==
    LET r == hd[t].entry IN
    /\ pc[t] = "wait" /\ Users(cell[r]) = 0
    /\ retd' = retd \cup {[entry |-> r, gen |-> hd[t].gen]}
    /\ hd' = [hd EXCEPT ![t] = NoHandle]
    /\ rv' = [rv EXCEPT ![t] = 0]
    /\ Go(t, "idle")
    /\ UNCHANGED <<pool, status, held, unopened, seq, opened, issued,
                   claims, tgt, seen, below>>

-----------------------------------------------------------------------------
\* RELEASE

\* SPENT when the next odd generation would pass GenMax; else FREE, and the
\* push reads the head and stores its top as the entry's next.
Release(t, r) ==
    /\ pc[t] = "idle" /\ r \in held[t]
    /\ held' = [held EXCEPT ![t] = @ \ {r}]
    /\ unopened' = unopened \ {r}
    /\ IF Gen(cell[r]) + 1 > GenMax
       THEN /\ status' = [status EXCEPT ![r] = "SPENT"]
            /\ UNCHANGED <<next, pc, tgt, seen>>
       ELSE /\ status' = [status EXCEPT ![r] = "FREE"]
            /\ next' = [next EXCEPT ![r] = head.top]
            /\ seen' = [seen EXCEPT ![t] = head]
            /\ tgt' = [tgt EXCEPT ![t] = r]
            /\ Go(t, "pushcas")
    /\ UNCHANGED <<dir, cell, head, unused, seq, opened, issued, retd,
                   claims, below, hd, rv>>

\* The push's atomic-cas of the head it read to the entry; a lost one reads
\* the head again and stores its top as the entry's next.
PushCas(t) ==
    LET r == tgt[t] IN
    /\ pc[t] = "pushcas"
    /\ IF head = seen[t]
       THEN /\ head' = Bump(r)
            /\ seen' = [seen EXCEPT ![t] = Empty]
            /\ tgt' = [tgt EXCEPT ![t] = 0]
            /\ Go(t, "idle")
            /\ UNCHANGED next
       ELSE /\ next' = [next EXCEPT ![r] = head.top]
            /\ seen' = [seen EXCEPT ![t] = head]
            /\ UNCHANGED <<head, pc, tgt>>
    /\ UNCHANGED <<dir, cell, unused, ghost, below, hd, rv>>

\* The run's end: no claim is left and no task holds or works on an entry.
Ended ==
    /\ claims = Claims
    /\ \A t \in Tasks : pc[t] = "idle" /\ held[t] = {}
    /\ UNCHANGED vars

-----------------------------------------------------------------------------

Next ==
    \/ Ended
    \/ \E t \in Tasks :
           \/ ClaimStep(t)
           \/ Unuse(t) \/ Work(t) \/ Done(t) \/ RetireCas(t) \/ RetireEnd(t)
           \/ PushCas(t)
           \/ \E r \in Entries : Open(t, r) \/ Release(t, r)
           \/ \E h \in issued : Use(t, h) \/ Retire(t, h)

\* A claim's steps are weakly fair; a task's other steps are not.
Spec == Init /\ [][Next]_vars /\ \A t \in Tasks : WF_vars(ClaimStep(t))

-----------------------------------------------------------------------------
\* Properties

\* A HELD entry has one holder, and no other entry any.
OneHolder ==
    \A r \in Entries :
        Cardinality({t \in Tasks : r \in held[t]})
            = IF status[r] = "HELD" THEN 1 ELSE 0

\* FIND answers an entry only for the generation of its current OPEN, and an
\* OPEN entry's generation is one a handle holds.
HandleNamesOne ==
    \A r \in Entries :
        /\ Finds(r, Gen(cell[r])) =>
               status[r] = "OPEN" /\ opened[r] = Gen(cell[r])
        /\ status[r] = "OPEN" => opened[r] <= GenMax

\* An entry's generation is odd exactly while it is OPEN.
OddIsOpen == \A r \in Entries : Odd(Gen(cell[r])) <=> status[r] = "OPEN"

\* At most one RETIRE answers an entry for each handle.
RetireOnce ==
    [][\A t \in Tasks :
           pc[t] = "wait" /\ pc'[t] = "idle"
               => [entry |-> hd[t].entry, gen |-> hd[t].gen] \notin retd]_vars

\* Between a USE that counted the task and its DONE, no RETIRE of that
\* handle has returned, and the entry is neither released nor claimed again.
UseOpen ==
    \A t \in Tasks :
        pc[t] \in {"work", "done"} =>
            /\ [entry |-> hd[t].entry, gen |-> hd[t].gen] \notin retd
            /\ status[hd[t].entry] \in {"OPEN", "HELD"}
            /\ seq[hd[t].entry] = hd[t].n

\* Entries are only ever added, and a chunk's entries are FREE and unclaimed
\* until it is linked.
EntriesAdded == [][\A c \in 1..Chunks : dir[c] = 1 => dir'[c] = 1]_vars

UnlinkedFree ==
    \A r \in Entries \ Linked : status[r] = "FREE" /\ seq[r] = 0

\* The entries on the stack, from the head down through next; k bounds a
\* cycle's walk.
RECURSIVE Chain(_, _)
Chain(r, k) == IF r = 0 \/ k = 0 THEN {} ELSE {r} \cup Chain(next[r], k - 1)

OnStack == Chain(head.top, MaxEntry)

\* Every entry on the stack is FREE.
StackFree == \A r \in OnStack : status[r] = "FREE"

\* Every entry taken and FREE is on the stack or in a push that has not won:
\* no claim passes a FREE entry over.
FreeKept ==
    \A r \in 1..(unused - 1) :
        status[r] = "FREE" =>
            \/ r \in OnStack
            \/ \E t \in Tasks : pc[t] = "pushcas" /\ tgt[t] = r

\* Every entry below `unused`, which a pop, FIND, USE or RETIRE may read, is
\* in a linked chunk.
MappedReads == \A r \in 1..(unused - 1) : r \in Linked

\* Every CLAIM returns.
ClaimEnds == \A t \in Tasks : pc[t] \in Claiming ~> pc[t] \notin Claiming
=============================================================================
