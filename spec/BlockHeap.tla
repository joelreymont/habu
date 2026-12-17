----------------------------- MODULE BlockHeap -----------------------------
(* The block heap's claims, releases and remote frees: one heap record per *)
(* region (src/core/block-heap.f's per-region heaps). A thread here stands *)
(* for the region it runs, one region per thread at a time. A region's     *)
(* first take claims a record: it pops the free stack of released records, *)
(* or takes the record numbered `unused` when the stack is empty. A        *)
(* record's CLAIM is FREE or HELD, and its REMOTE is a stack of the blocks *)
(* other threads freed. A block belongs to one record, its INDEX, and is   *)
(* in one place: live (held by a thread), on its record's lists, or on its *)
(* record's REMOTE. A record taken is in one place: a region's own, on the *)
(* free stack, set aside by a claim, popped and not yet claimed, or being  *)
(* released; records are never unmapped, and a released record keeps its   *)
(* lists for the next claimer but no empty region: its let-go, the drain   *)
(* that ends a release or a settle, unmaps the region its lists kept.      *)
(*                                                                         *)
(* Each step below is one atomic step of an interleaving. CLAIM moves      *)
(* FREE to HELD by atomic-cas and HELD to FREE by atomic!. REMOTE is one   *)
(* head cell: a push stores the head in the block's first payload cell,    *)
(* then atomic-cas moves the head to the block, retried until it wins; a   *)
(* drain atomic-cas'es the head to 0, retried until it wins, then walks    *)
(* the chain it took, which no other thread reaches; Settle's test is an   *)
(* atomic@ of the head. A failed atomic-cas changes nothing, so only the   *)
(* winning one is a step. On arm64 atomic-cas is CASAL, atomic! STLR and   *)
(* atomic@ LDAR, and ARMv8 orders a load-acquire after every earlier       *)
(* store-release of the same thread (the Arm ARM, B2.3, "Load-Acquire,     *)
(* Store-Release": RCsc). On x86-64 atomic-cas is lock cmpxchg and atomic! *)
(* xchg, both full barriers, and atomic@ a plain load, which TSO keeps     *)
(* after every earlier locked store. On both, Unclaim's store of CLAIM     *)
(* then load of REMOTE and a push's atomic-cas of REMOTE then load of      *)
(* CLAIM are not reordered, and these accesses are sequentially consistent *)
(* with each other. A record's lists are plain cells that change only      *)
(* between a claim's atomic-cas, which acquires, and the release store of  *)
(* FREE, by the holder alone (OnlyHolder): the next holder's acquire sees  *)
(* every write the last made, so each of the holder's steps on them is one *)
(* atomic step. A push's link store is released by its atomic-cas and      *)
(* acquired by the drain's.                                                *)
(*                                                                         *)
(* The free stack's head is one cell, a count and the top record's index   *)
(* (0: empty); every pop and push adds one to the count, modulo TagMod     *)
(* here and 2^32 in the code. A pop reads the head by atomic@, then the    *)
(* top's link by a plain load, then atomic-cas'es the head to that link; a *)
(* push reads the head, stores its top in the record's link by a plain     *)
(* store, then atomic-cas'es the head to the record; a lost atomic-cas     *)
(* starts again from the head. A link is written by a push before the      *)
(* atomic-cas that releases it, or by a claim that popped the record and   *)
(* sets it aside; the pop's atomic@ of the head acquires the link of the   *)
(* push that put its top there. A link load that races another thread's    *)
(* store (the top popped and set aside, or pushed again, since the head    *)
(* was read) answers the old cell or the new, an aligned cell being        *)
(* single-copy atomic, and the head has moved, so its count differs and    *)
(* the pop's atomic-cas fails: a link is used only when the head is still  *)
(* the one the pop read. So the link load is one step. TagMod is above     *)
(* every pop and push a run makes, so the count never wraps between a      *)
(* pop's read and its atomic-cas. A fresh take reads `unused`, links the   *)
(* chunk holding that record when none is, then atomic-cas'es `unused` up  *)
(* by one, so every record below `unused`, which the stack, an aside list  *)
(* or a block may name, is in a linked chunk; the chunks are left out. The *)
(* fresh record's index and HELD are plain stores that join the            *)
(* atomic-cas: no other thread reaches the record before its holder hands  *)
(* out a block of it.                                                      *)
(*                                                                         *)
(* Every step that changes a record's lists is guarded by its thread       *)
(* holding that record, as its region's (own) or while it settles it       *)
(* (aux); OnlyHolder checks that no two threads hold a record at once.     *)
EXTENDS Naturals, FiniteSets, Sequences

(* Threads, Records, Blocks: the threads, the records `unused` may reach   *)
(* and the blocks. Pops: the pops of all claims; a lost pop or push needs  *)
(* another thread's pop or push, and a record is pushed only after a pop   *)
(* or a fresh take, so a claim's retries end within them. TagMod: the      *)
(* counts the head tells apart, above 3 * Pops + Records so the count      *)
(* never wraps within a run.                                               *)
(*                                                                         *)
(* The protocol has every switch TRUE. Five mutants must each break a      *)
(* property: PushSettles = FALSE ends a push without Settle; ClaimCas =    *)
(* FALSE makes every claim, a claim's of a popped record and Settle's, a   *)
(* plain read of FREE and then a store of HELD; PushBack = FALSE ends a    *)
(* claim without pushing back the records it set aside, which its aside    *)
(* list forgets; BumpCount = FALSE leaves the head's count alone at every  *)
(* pop and push; UnmapKept = FALSE leaves a let-go's kept region on its    *)
(* lists.                                                                  *)
CONSTANTS Threads, Records, Blocks, Pops, TagMod,
          PushSettles, ClaimCas, PushBack, BumpCount, UnmapKept

Recs == 1..Records
None == 0
Empty == [top |-> 0, cnt |-> 0]
Heads == [top : 0..Records, cnt : 0..(TagMod - 1)]

(* unused: the first record never taken. claim: each record's CLAIM;       *)
(* remote: its REMOTE; lists: its free lists; link: its link, the record   *)
(* below it on the free stack or on a claim's aside list. head: the free   *)
(* stack's head. home: each block's INDEX, None while no mapped region     *)
(* holds it; live: the blocks each thread holds; own: the record of the    *)
(* thread's region (its own cell); aux: the record it holds while it       *)
(* settles; tgt: the record it settles, popped, or takes fresh; rel: the   *)
(* record it releases, from its unclaim to its push; aside: the records    *)
(* its claim set aside, newest first; seen, below: the head a pop or push  *)
(* read and the link a pop read; pc: its place. keep: each record's kept   *)
(* region, a block on its lists standing for a region that is one free     *)
(* block, or None. History the code does not hold: pops, the pops of all   *)
(* claims.                                                                 *)
VARIABLES unused, claim, remote, lists, link, head, home, live, own, aux,
          tgt, rel, aside, seen, below, pc, pops, keep

vars == <<unused, claim, remote, lists, link, head, home, live, own, aux,
          tgt, rel, aside, seen, below, pc, pops, keep>>

(* A claim's places: pop before it reads the head, below before it reads   *)
(* the top's link, take before its atomic-cas, grab before CLAIM? of the   *)
(* record popped and gstore before the mutant's store of HELD; back before *)
(* a push of an aside record reads the head and bcas before its            *)
(* atomic-cas, then run; fback and fbcas the same, then fresh; fresh       *)
(* before a fresh take reads `unused` and fcas before its atomic-cas.      *)
Claiming == {"pop", "below", "take", "grab", "gstore", "back", "bcas",
             "fback", "fbcas", "fresh", "fcas"}

Places == {"run", "rel", "look", "claim", "sstore", "drain", "free",
           "rpush", "rcas"} \cup Claiming

TypeOK ==
    /\ unused \in 1..(Records + 1)
    /\ claim \in [Recs -> {"FREE", "HELD"}]
    /\ remote \in [Recs -> SUBSET Blocks]
    /\ lists \in [Recs -> SUBSET Blocks]
    /\ link \in [Recs -> 0..Records]
    /\ head \in Heads
    /\ home \in [Blocks -> Recs \cup {None}]
    /\ live \in [Threads -> SUBSET Blocks]
    /\ own \in [Threads -> Recs \cup {None}]
    /\ aux \in [Threads -> Recs \cup {None}]
    /\ tgt \in [Threads -> Recs \cup {None}]
    /\ rel \in [Threads -> Recs \cup {None}]
    /\ aside \in [Threads -> Seq(Recs)]
    /\ seen \in [Threads -> Heads]
    /\ below \in [Threads -> 0..Records]
    /\ pc \in [Threads -> Places]
    /\ pops \in 0..Pops
    /\ keep \in [Recs -> Blocks \cup {None}]

Init ==
    /\ unused = 1
    /\ claim = [r \in Recs |-> "FREE"]
    /\ remote = [r \in Recs |-> {}]
    /\ lists = [r \in Recs |-> {}]
    /\ link = [r \in Recs |-> 0]
    /\ head = Empty
    /\ home = [b \in Blocks |-> None]
    /\ live = [t \in Threads |-> {}]
    /\ own = [t \in Threads |-> None]
    /\ aux = [t \in Threads |-> None]
    /\ tgt = [t \in Threads |-> None]
    /\ rel = [t \in Threads |-> None]
    /\ aside = [t \in Threads |-> <<>>]
    /\ seen = [t \in Threads |-> Empty]
    /\ below = [t \in Threads |-> 0]
    /\ pc = [t \in Threads |-> "run"]
    /\ pops = 0
    /\ keep = [r \in Recs |-> None]

Go(t, p) == pc' = [pc EXCEPT ![t] = p]

Holds(t) == pc[t] = "run" /\ own[t] /= None

(* The head with top r, its count one more. *)
Bump(r) == [top |-> r,
            cnt |-> IF BumpCount THEN (head.cnt + 1) % TagMod ELSE head.cnt]

(* The claim goes on to p, run or fresh, once it has pushed back the       *)
(* records it set aside; the mutant's aside list forgets them.             *)
Leave(t, p) ==
    IF aside[t] = <<>>
    THEN Go(t, p) /\ UNCHANGED aside
    ELSE IF PushBack
    THEN Go(t, IF p = "run" THEN "back" ELSE "fback") /\ UNCHANGED aside
    ELSE Go(t, p) /\ aside' = [aside EXCEPT ![t] = <<>>]

-----------------------------------------------------------------------------
(* A region's steps, at any time and none fair: a region may stop between  *)
(* any two.                                                                *)

(* A region's first take starts CLAIM. *)
Start(t) ==
    /\ pc[t] = "run" /\ own[t] = None
    /\ Go(t, "pop")
    /\ UNCHANGED <<unused, claim, remote, lists, link, head, home, live, own,
                   aux, tgt, rel, aside, seen, below, pops, keep>>

(* TAKE from the holder's lists, or from a region it maps, whose blocks    *)
(* carry its index.                                                        *)
TakeList(t, b) ==
    /\ Holds(t) /\ b \in lists[own[t]]
    /\ lists' = [lists EXCEPT ![own[t]] = @ \ {b}]
    /\ live' = [live EXCEPT ![t] = @ \cup {b}]
    /\ keep' = [keep EXCEPT ![own[t]] = IF @ = b THEN None ELSE @]
    /\ UNCHANGED <<unused, claim, remote, link, head, home, own, aux, tgt,
                   rel, aside, seen, below, pc, pops>>

Map(t, b) ==
    /\ Holds(t) /\ home[b] = None
    /\ home' = [home EXCEPT ![b] = own[t]]
    /\ live' = [live EXCEPT ![t] = @ \cup {b}]
    /\ UNCHANGED <<unused, claim, remote, lists, link, head, own, aux, tgt,
                   rel, aside, seen, below, pc, pops, keep>>

(* A region that is one free block again is unmapped, unless the lists     *)
(* keep it.                                                                *)
Unmap(t, b) ==
    /\ Holds(t) /\ b \in lists[own[t]] /\ keep[own[t]] /= b
    /\ lists' = [lists EXCEPT ![own[t]] = @ \ {b}]
    /\ home' = [home EXCEPT ![b] = None]
    /\ UNCHANGED <<unused, claim, remote, link, head, live, own, aux, tgt,
                   rel, aside, seen, below, pc, pops, keep>>

(* The lists keep a region that is one free block again when they keep     *)
(* none.                                                                   *)
Keep(t, b) ==
    /\ Holds(t) /\ b \in lists[own[t]] /\ keep[own[t]] = None
    /\ keep' = [keep EXCEPT ![own[t]] = b]
    /\ UNCHANGED <<unused, claim, remote, lists, link, head, home, live, own,
                   aux, tgt, rel, aside, seen, below, pc, pops>>

(* FREE of a block of the record the thread holds: onto its lists. *)
FreeOwn(t, b) ==
    /\ Holds(t) /\ b \in live[t] /\ home[b] = own[t]
    /\ lists' = [lists EXCEPT ![own[t]] = @ \cup {b}]
    /\ live' = [live EXCEPT ![t] = @ \ {b}]
    /\ UNCHANGED <<unused, claim, remote, link, head, home, own, aux, tgt,
                   rel, aside, seen, below, pc, pops, keep>>

(* The holder's drain of its REMOTE onto its lists, when FIND misses. *)
Drain(t) ==
    /\ Holds(t) /\ remote[own[t]] /= {}
    /\ lists' = [lists EXCEPT ![own[t]] = @ \cup remote[own[t]]]
    /\ remote' = [remote EXCEPT ![own[t]] = {}]
    /\ UNCHANGED <<unused, claim, link, head, home, live, own, aux, tgt, rel,
                   aside, seen, below, pc, pops, keep>>

(* FREE of a block of a record the thread does not hold, its region        *)
(* holding another record or none: onto that record's REMOTE, then Settle. *)
Push(t, b) ==
    /\ pc[t] = "run" /\ b \in live[t] /\ home[b] /= own[t]
    /\ remote' = [remote EXCEPT ![home[b]] = @ \cup {b}]
    /\ live' = [live EXCEPT ![t] = @ \ {b}]
    /\ IF PushSettles
       THEN /\ tgt' = [tgt EXCEPT ![t] = home[b]]
            /\ Go(t, "look")
       ELSE UNCHANGED <<tgt, pc>>
    /\ UNCHANGED <<unused, claim, lists, link, head, home, own, aux, rel,
                   aside, seen, below, pops, keep>>

(* LET-GO, by a holder of record r, up to its release store: REMOTE        *)
(* drained onto the lists, the drain's frees unmapping each block that is  *)
(* a region of one free block again (gone, kept first or not), then the    *)
(* kept region unmapped.                                                   *)
LetGo(r) ==
    LET k == IF UnmapKept THEN keep[r] ELSE None IN
    \E gone \in SUBSET remote[r] :
        /\ lists' = [lists EXCEPT ![r] = ((@ \cup remote[r]) \ gone) \ {k}]
        /\ remote' = [remote EXCEPT ![r] = {}]
        /\ home' = [b \in Blocks |->
                       IF b \in gone \/ b = k THEN None ELSE home[b]]
        /\ keep' = [keep EXCEPT ![r] = IF UnmapKept THEN None ELSE @]

(* BLOCK-HEAP:RELEASE at the region's end lets go of its record. Blocks    *)
(* the region took stay live.                                              *)
Tidy(t) ==
    /\ Holds(t)
    /\ LetGo(own[t])
    /\ Go(t, "rel")
    /\ UNCHANGED <<unused, claim, link, head, live, own, aux, tgt, rel,
                   aside, seen, below, pops>>

-----------------------------------------------------------------------------
(* CLAIM, run on to its end once begun: weakly fair. *)

(* The pop reads the head; an empty one sends CLAIM, its aside records     *)
(* pushed back, to a fresh take.                                           *)
ReadHead(t) ==
    /\ pc[t] = "pop"
    /\ IF head.top = 0
       THEN /\ Leave(t, "fresh")
            /\ UNCHANGED seen
       ELSE /\ seen' = [seen EXCEPT ![t] = head]
            /\ Go(t, "below")
            /\ UNCHANGED aside
    /\ UNCHANGED <<unused, claim, remote, lists, link, head, home, live, own,
                   aux, tgt, rel, below, pops, keep>>

(* The pop's plain load of the top's link. *)
ReadNext(t) ==
    /\ pc[t] = "below"
    /\ below' = [below EXCEPT ![t] = link[seen[t].top]]
    /\ Go(t, "take")
    /\ UNCHANGED <<unused, claim, remote, lists, link, head, home, live, own,
                   aux, tgt, rel, aside, seen, pops, keep>>

(* The pop's atomic-cas of the head it read to the link it read. *)
Take(t) ==
    /\ pc[t] = "take" /\ pops < Pops
    /\ IF head = seen[t]
       THEN /\ head' = Bump(below[t])
            /\ pops' = pops + 1
            /\ tgt' = [tgt EXCEPT ![t] = seen[t].top]
            /\ Go(t, "grab")
       ELSE /\ Go(t, "pop")
            /\ UNCHANGED <<head, pops, tgt>>
    /\ seen' = [seen EXCEPT ![t] = Empty]
    /\ below' = [below EXCEPT ![t] = 0]
    /\ UNCHANGED <<unused, claim, remote, lists, link, home, live, own, aux,
                   rel, aside, keep>>

(* CLAIM? of the record popped: a load of CLAIM, then its atomic-cas when  *)
(* FREE, one step as only a winning atomic-cas changes CLAIM. A HELD       *)
(* record's settler holds it: the claim chains it onto its aside list      *)
(* through its link and pops again. With ClaimCas = FALSE this reads FREE  *)
(* and GStore stores HELD.                                                 *)
Grab(t) ==
    LET r == tgt[t] IN
    /\ pc[t] = "grab"
    /\ IF claim[r] = "HELD"
       THEN /\ link' = [link EXCEPT ![r] =
                           IF aside[t] = <<>> THEN 0 ELSE Head(aside[t])]
            /\ aside' = [aside EXCEPT ![t] = <<r>> \o @]
            /\ tgt' = [tgt EXCEPT ![t] = None]
            /\ Go(t, "pop")
            /\ UNCHANGED <<claim, own>>
       ELSE IF ClaimCas
       THEN /\ claim' = [claim EXCEPT ![r] = "HELD"]
            /\ own' = [own EXCEPT ![t] = r]
            /\ tgt' = [tgt EXCEPT ![t] = None]
            /\ Leave(t, "run")
            /\ UNCHANGED link
       ELSE /\ Go(t, "gstore")
            /\ UNCHANGED <<claim, own, tgt, link, aside>>
    /\ UNCHANGED <<unused, remote, lists, head, home, live, aux, rel, seen,
                   below, pops, keep>>

(* The mutant's store of HELD after its read. *)
GStore(t) ==
    /\ pc[t] = "gstore"
    /\ claim' = [claim EXCEPT ![tgt[t]] = "HELD"]
    /\ own' = [own EXCEPT ![t] = tgt[t]]
    /\ tgt' = [tgt EXCEPT ![t] = None]
    /\ Leave(t, "run")
    /\ UNCHANGED <<unused, remote, lists, link, head, home, live, aux, rel,
                   seen, below, pops, keep>>

(* A push of the newest aside record reads the head and stores its top as  *)
(* the record's link.                                                      *)
Back(t) ==
    LET r == Head(aside[t]) IN
    /\ pc[t] \in {"back", "fback"}
    /\ link' = [link EXCEPT ![r] = head.top]
    /\ seen' = [seen EXCEPT ![t] = head]
    /\ Go(t, IF pc[t] = "back" THEN "bcas" ELSE "fbcas")
    /\ UNCHANGED <<unused, claim, remote, lists, head, home, live, own, aux,
                   tgt, rel, aside, below, pops, keep>>

(* Its atomic-cas of the head it read to the record; a lost one reads the  *)
(* head again and stores its top as the record's link. The last aside      *)
(* record pushed, the claim goes on to run or fresh.                       *)
BackCas(t) ==
    LET r == Head(aside[t])
        rest == Tail(aside[t])
    IN
    /\ pc[t] \in {"bcas", "fbcas"}
    /\ IF head = seen[t]
       THEN /\ head' = Bump(r)
            /\ aside' = [aside EXCEPT ![t] = rest]
            /\ seen' = [seen EXCEPT ![t] = Empty]
            /\ Go(t, IF rest /= <<>>
                     THEN IF pc[t] = "bcas" THEN "back" ELSE "fback"
                     ELSE IF pc[t] = "bcas" THEN "run" ELSE "fresh")
            /\ UNCHANGED link
       ELSE /\ link' = [link EXCEPT ![r] = head.top]
            /\ seen' = [seen EXCEPT ![t] = head]
            /\ UNCHANGED <<head, aside, pc>>
    /\ UNCHANGED <<unused, claim, remote, lists, home, live, own, aux, tgt,
                   rel, below, pops, keep>>

(* A fresh take reads `unused`; past the last record CLAIM rejects as a    *)
(* failed mapping and the region takes nothing.                            *)
Fresh(t) ==
    /\ pc[t] = "fresh"
    /\ IF unused > Records
       THEN /\ Go(t, "run")
            /\ UNCHANGED tgt
       ELSE /\ tgt' = [tgt EXCEPT ![t] = unused]
            /\ Go(t, "fcas")
    /\ UNCHANGED <<unused, claim, remote, lists, link, head, home, live, own,
                   aux, rel, aside, seen, below, pops, keep>>

(* The atomic-cas of `unused` from the record read to one more; the        *)
(* winner's record is HELD and its own.                                    *)
FreshCas(t) ==
    LET r == tgt[t] IN
    /\ pc[t] = "fcas"
    /\ IF unused = r
       THEN /\ unused' = unused + 1
            /\ claim' = [claim EXCEPT ![r] = "HELD"]
            /\ own' = [own EXCEPT ![t] = r]
            /\ Go(t, "run")
       ELSE /\ Go(t, "fresh")
            /\ UNCHANGED <<unused, claim, own>>
    /\ tgt' = [tgt EXCEPT ![t] = None]
    /\ UNCHANGED <<remote, lists, link, head, home, live, aux, rel, aside,
                   seen, below, pops, keep>>

(* The bound: no pop is left. Stands for a claim that goes on into pops    *)
(* the bound leaves out, its aside records pushed back first.              *)
Bound(t) ==
    /\ pc[t] \in {"pop", "below", "take"} /\ pops = Pops
    /\ seen' = [seen EXCEPT ![t] = Empty]
    /\ below' = [below EXCEPT ![t] = 0]
    /\ Leave(t, "run")
    /\ UNCHANGED <<unused, claim, remote, lists, link, head, home, live, own,
                   aux, tgt, rel, pops, keep>>

ClaimStep(t) ==
    \/ ReadHead(t) \/ ReadNext(t) \/ Take(t) \/ Grab(t) \/ GStore(t)
    \/ Back(t) \/ BackCas(t) \/ Fresh(t) \/ FreshCas(t) \/ Bound(t)

-----------------------------------------------------------------------------
(* Release and Settle, run on to their end once begun: weakly fair. *)

(* Unclaim: atomic! of FREE, then Settle, then the record's push. *)
Unclaim(t) ==
    /\ pc[t] = "rel"
    /\ claim' = [claim EXCEPT ![own[t]] = "FREE"]
    /\ own' = [own EXCEPT ![t] = None]
    /\ tgt' = [tgt EXCEPT ![t] = own[t]]
    /\ rel' = [rel EXCEPT ![t] = own[t]]
    /\ Go(t, "look")
    /\ UNCHANGED <<unused, remote, lists, link, head, home, live, aux, aside,
                   seen, below, pops, keep>>

(* Settle's end: back to the region, or on to a release's push. *)
Settled(t) ==
    /\ tgt' = [tgt EXCEPT ![t] = None]
    /\ Go(t, IF rel[t] = None THEN "run" ELSE "rpush")

(* Settle: while the record's REMOTE is not empty and a claim of it wins,  *)
(* let go of it and unclaim it.                                            *)
Look(t) ==
    /\ pc[t] = "look"
    /\ IF remote[tgt[t]] = {}
       THEN Settled(t)
       ELSE /\ Go(t, "claim")
            /\ UNCHANGED tgt
    /\ UNCHANGED <<unused, claim, remote, lists, link, head, home, live, own,
                   aux, rel, aside, seen, below, pops, keep>>

(* The claim: a load of CLAIM, then its atomic-cas when FREE, one step as  *)
(* only a winning atomic-cas changes CLAIM; a HELD record's holder drains  *)
(* it. With ClaimCas = FALSE this reads FREE and SStore stores HELD.       *)
SClaim(t) ==
    /\ pc[t] = "claim"
    /\ IF claim[tgt[t]] = "HELD"
       THEN /\ Settled(t)
            /\ UNCHANGED <<claim, aux>>
       ELSE IF ClaimCas
       THEN /\ claim' = [claim EXCEPT ![tgt[t]] = "HELD"]
            /\ aux' = [aux EXCEPT ![t] = tgt[t]]
            /\ Go(t, "drain")
            /\ UNCHANGED tgt
       ELSE /\ Go(t, "sstore")
            /\ UNCHANGED <<claim, aux, tgt>>
    /\ UNCHANGED <<unused, remote, lists, link, head, home, live, own, rel,
                   aside, seen, below, pops, keep>>

SStore(t) ==
    /\ pc[t] = "sstore"
    /\ claim' = [claim EXCEPT ![tgt[t]] = "HELD"]
    /\ aux' = [aux EXCEPT ![t] = tgt[t]]
    /\ Go(t, "drain")
    /\ UNCHANGED <<unused, remote, lists, link, head, home, live, own, tgt,
                   rel, aside, seen, below, pops, keep>>

SDrain(t) ==
    /\ pc[t] = "drain"
    /\ LetGo(tgt[t])
    /\ Go(t, "free")
    /\ UNCHANGED <<unused, claim, link, head, live, own, aux, tgt, rel,
                   aside, seen, below, pops>>

SFree(t) ==
    /\ pc[t] = "free"
    /\ claim' = [claim EXCEPT ![tgt[t]] = "FREE"]
    /\ aux' = [aux EXCEPT ![t] = None]
    /\ Go(t, "look")
    /\ UNCHANGED <<unused, remote, lists, link, head, home, live, own, tgt,
                   rel, aside, seen, below, pops, keep>>

(* The release's push reads the head and stores its top as the record's    *)
(* link.                                                                   *)
RPush(t) ==
    /\ pc[t] = "rpush"
    /\ link' = [link EXCEPT ![rel[t]] = head.top]
    /\ seen' = [seen EXCEPT ![t] = head]
    /\ Go(t, "rcas")
    /\ UNCHANGED <<unused, claim, remote, lists, head, home, live, own, aux,
                   tgt, rel, aside, below, pops, keep>>

(* Its atomic-cas of the head it read to the record; a lost one reads the  *)
(* head again and stores its top as the record's link.                     *)
RCas(t) ==
    /\ pc[t] = "rcas"
    /\ IF head = seen[t]
       THEN /\ head' = Bump(rel[t])
            /\ rel' = [rel EXCEPT ![t] = None]
            /\ seen' = [seen EXCEPT ![t] = Empty]
            /\ Go(t, "run")
            /\ UNCHANGED link
       ELSE /\ link' = [link EXCEPT ![rel[t]] = head.top]
            /\ seen' = [seen EXCEPT ![t] = head]
            /\ UNCHANGED <<head, rel, pc>>
    /\ UNCHANGED <<unused, claim, remote, lists, home, live, own, aux, tgt,
                   aside, below, pops, keep>>

Code(t) ==
    \/ ClaimStep(t)
    \/ Unclaim(t) \/ Look(t) \/ SClaim(t) \/ SStore(t) \/ SDrain(t)
    \/ SFree(t) \/ RPush(t) \/ RCas(t)

Region(t) ==
    \/ Start(t) \/ Drain(t) \/ Tidy(t)
    \/ \E b \in Blocks :
          TakeList(t, b) \/ Map(t, b) \/ Unmap(t, b) \/ Keep(t, b)
          \/ FreeOwn(t, b) \/ Push(t, b)

Next == \E t \in Threads : Region(t) \/ Code(t)

(* Each thread's Code is weakly fair: away from "run" some step of it is   *)
(* enabled and stays so until one is taken. A region's steps are not fair. *)
Fairness == \A t \in Threads : WF_vars(Code(t))

Spec == Init /\ [][Next]_vars /\ Fairness

-----------------------------------------------------------------------------
(* Properties *)

(* The places a block is in. *)
Count(b) ==
    Cardinality({t \in Threads : b \in live[t]})
    + Cardinality({r \in Recs : b \in lists[r]})
    + Cardinality({r \in Recs : b \in remote[r]})

(* Every block a region holds is in exactly one place: live, or its own    *)
(* record's lists or REMOTE; a block no region holds is in none.           *)
Partition ==
    \A b \in Blocks :
        IF home[b] = None THEN Count(b) = 0
        ELSE /\ Count(b) = 1
             /\ \/ \E t \in Threads : b \in live[t]
                \/ b \in lists[home[b]] \cup remote[home[b]]

(* At most one thread holds a record, and a held record's CLAIM is HELD. *)
OnlyHolder ==
    \A r \in Recs :
        LET holders == {t \in Threads : own[t] = r \/ aux[t] = r}
        IN  /\ Cardinality(holders) <= 1
            /\ holders /= {} => claim[r] = "HELD"

(* The records on the free stack, from the head down through link; k       *)
(* bounds a cycle's walk.                                                  *)
RECURSIVE Chain(_, _)
Chain(r, k) == IF r = 0 \/ k = 0 THEN {} ELSE {r} \cup Chain(link[r], k - 1)

OnStack == Chain(head.top, Records)

(* The places a record is in, each aside entry one. *)
PlacesOf(r) ==
    Cardinality({t \in Threads : own[t] = r})
    + (IF r \in OnStack THEN 1 ELSE 0)
    + Cardinality(UNION {{<<t, i>> : i \in {j \in 1..Len(aside[t]) :
                                               aside[t][j] = r}}
                         : t \in Threads})
    + Cardinality({t \in Threads : pc[t] \in {"grab", "gstore"}
                                   /\ tgt[t] = r})
    + Cardinality({t \in Threads : rel[t] = r})

(* Every record taken is in exactly one place: a region's own, on the free *)
(* stack, on a claim's aside list, popped and not yet claimed, or being    *)
(* released. No claim loses a record or takes one another region holds.    *)
Kept == \A r \in 1..(unused - 1) : PlacesOf(r) = 1

(* A record's kept region is on its lists, and a FREE record keeps none:   *)
(* every let-go unmaps it before the release store.                        *)
FreeKeepsNone ==
    \A r \in Recs :
        /\ keep[r] = None \/ keep[r] \in lists[r]
        /\ claim[r] = "FREE" => keep[r] = None

(* The code's PUSH-BACK walks a claim's aside list through link, reading   *)
(* each link before its push rewrites it; aside is that chain. Back has    *)
(* rewritten the newest record's link while its push is at bcas or fbcas.  *)
AsideLinked ==
    \A t \in Threads : \A i \in 1..Len(aside[t]) :
        \/ i = 1 /\ pc[t] \in {"bcas", "fbcas"}
        \/ link[aside[t][i]] = IF i < Len(aside[t]) THEN aside[t][i + 1] ELSE 0

(* A FREE record with blocks on its REMOTE has them drained or is held. *)
NoStranded ==
    \A r \in Recs :
        (claim[r] = "FREE" /\ remote[r] /= {})
            ~> (remote[r] = {} \/ claim[r] = "HELD")

(* A CLAIM returns once other threads stop beating it: it retries only     *)
(* after another thread's pop, push or fresh take won, which Pops and      *)
(* Records make finite here. The code's claim is lock-free, not wait-free. *)
ClaimEnds == \A t \in Threads : pc[t] \in Claiming ~> pc[t] \notin Claiming
=============================================================================
