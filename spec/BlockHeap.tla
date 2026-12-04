----------------------------- MODULE BlockHeap -----------------------------
(* The block heap's claims and remote frees: one heap record per region    *)
(* (src/core/block-heap.f's per-region heaps). A thread here stands for    *)
(* the region it runs, one region per thread at a time. A region's first   *)
(* take claims a record; a record's CLAIM is FREE or HELD, and its REMOTE  *)
(* is a stack of the blocks other threads freed. A block belongs to one    *)
(* heap, its INDEX, and is in one place: live (held by a thread), in its   *)
(* heap's bin, on its heap's lists, or on its heap's REMOTE.               *)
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
(* with each other. A heap's bins and lists are plain cells that change    *)
(* only between a claim's atomic-cas, which acquires, and the release      *)
(* store of FREE, by the holder alone (OnlyHolder): the next holder's      *)
(* acquire sees every write the last made, so each of the holder's steps   *)
(* on them is one atomic step. A push's link store is released by its      *)
(* atomic-cas and acquired by the drain's.                                 *)
(*                                                                         *)
(* Every step that changes a heap's bin or lists is guarded by its thread  *)
(* holding that heap, as its region's heap (own) or while it settles it    *)
(* (aux); OnlyHolder checks that no two threads hold a heap at once.       *)
EXTENDS Naturals, FiniteSets

(* The protocol is PushSettles = TRUE, ClaimCas = TRUE. Two mutants must   *)
(* each break a property: PushSettles = FALSE ends a push without Settle;  *)
(* ClaimCas = FALSE makes every claim, a region's and Settle's, a plain    *)
(* read of FREE and then a store of HELD.                                  *)
CONSTANTS PushSettles, ClaimCas

(* Two threads, two heaps, three blocks. Every race in the machine is      *)
(* between two parties on one heap: a holder or settler against one pusher *)
(* or claimant; a third thread adds a second pusher, whose atomic-cas on   *)
(* REMOTE is one step like the first's, and whose Settle is the same loop. *)
(* Two heaps let a thread hold its region's heap while it settles another, *)
(* the one case of a thread holding two, and let a block be foreign to a   *)
(* thread that holds a heap. Three blocks let a heap's holder keep a block *)
(* live across its release while two others are pushed onto that heap,    *)
(* one before its drain and one in the window between its drain and its   *)
(* release store, the window Settle closes.                                *)
Threads == {"t1", "t2"}
Heaps == 1..2
Blocks == {"b1", "b2", "b3"}
None == 0

(* made: the records published, slots 1..made of the index table; claim:  *)
(* each record's CLAIM; remote: its REMOTE; bin and lists: its bins and    *)
(* its free lists; home: each block's INDEX, None while no mapped region   *)
(* holds it; live: the blocks each thread holds; own: the heap of the      *)
(* thread's region (its band cell); aux: the heap it holds while it        *)
(* settles; tgt: the heap it settles, or claims by read then store; pc:    *)
(* its place.                                                              *)
VARIABLES made, claim, remote, bin, lists, home, live, own, aux, tgt, pc

vars == <<made, claim, remote, bin, lists, home, live, own, aux, tgt, pc>>

Places == {"run", "store", "rel", "look", "claim", "sstore", "drain", "free"}

TypeOK ==
    /\ made \in 0..Cardinality(Heaps)
    /\ claim \in [Heaps -> {"FREE", "HELD"}]
    /\ remote \in [Heaps -> SUBSET Blocks]
    /\ bin \in [Heaps -> SUBSET Blocks]
    /\ lists \in [Heaps -> SUBSET Blocks]
    /\ home \in [Blocks -> Heaps \cup {None}]
    /\ live \in [Threads -> SUBSET Blocks]
    /\ own \in [Threads -> Heaps \cup {None}]
    /\ aux \in [Threads -> Heaps \cup {None}]
    /\ tgt \in [Threads -> Heaps \cup {None}]
    /\ pc \in [Threads -> Places]

Init ==
    /\ made = 0
    /\ claim = [h \in Heaps |-> "FREE"]
    /\ remote = [h \in Heaps |-> {}]
    /\ bin = [h \in Heaps |-> {}]
    /\ lists = [h \in Heaps |-> {}]
    /\ home = [b \in Blocks |-> None]
    /\ live = [t \in Threads |-> {}]
    /\ own = [t \in Threads |-> None]
    /\ aux = [t \in Threads |-> None]
    /\ tgt = [t \in Threads |-> None]
    /\ pc = [t \in Threads |-> "run"]

Go(t, p) == pc' = [pc EXCEPT ![t] = p]

Holds(t) == pc[t] = "run" /\ own[t] /= None

-----------------------------------------------------------------------------
(* A region's steps, at any time and none fair: a region may stop between  *)
(* any two.                                                                *)

(* A region's first take claims a published record by atomic-cas of its    *)
(* CLAIM. With ClaimCas = FALSE it reads FREE here and stores HELD later.  *)
Claim(t, h) ==
    /\ pc[t] = "run" /\ own[t] = None
    /\ h <= made /\ claim[h] = "FREE"
    /\ IF ClaimCas
       THEN /\ claim' = [claim EXCEPT ![h] = "HELD"]
            /\ own' = [own EXCEPT ![t] = h]
            /\ UNCHANGED <<tgt, pc>>
       ELSE /\ tgt' = [tgt EXCEPT ![t] = h]
            /\ Go(t, "store")
            /\ UNCHANGED <<claim, own>>
    /\ UNCHANGED <<made, remote, bin, lists, home, live, aux>>

(* The mutant's store of HELD after its read. *)
Store(t) ==
    /\ pc[t] = "store"
    /\ claim' = [claim EXCEPT ![tgt[t]] = "HELD"]
    /\ own' = [own EXCEPT ![t] = tgt[t]]
    /\ tgt' = [tgt EXCEPT ![t] = None]
    /\ Go(t, "run")
    /\ UNCHANGED <<made, remote, bin, lists, home, live, aux>>

(* Or a new record, HELD before it is published by atomic-cas into the     *)
(* next empty slot of the index table; a lost slot is tried again at the   *)
(* next.                                                                   *)
New(t) ==
    /\ pc[t] = "run" /\ own[t] = None
    /\ made < Cardinality(Heaps)
    /\ made' = made + 1
    /\ claim' = [claim EXCEPT ![made + 1] = "HELD"]
    /\ own' = [own EXCEPT ![t] = made + 1]
    /\ UNCHANGED <<remote, bin, lists, home, live, aux, tgt, pc>>

(* TAKE from the holder's bin, from its lists, or from a region it maps,   *)
(* whose blocks carry its index.                                           *)
TakeBin(t, b) ==
    /\ Holds(t) /\ b \in bin[own[t]]
    /\ bin' = [bin EXCEPT ![own[t]] = @ \ {b}]
    /\ live' = [live EXCEPT ![t] = @ \cup {b}]
    /\ UNCHANGED <<made, claim, remote, lists, home, own, aux, tgt, pc>>

TakeList(t, b) ==
    /\ Holds(t) /\ b \in lists[own[t]]
    /\ lists' = [lists EXCEPT ![own[t]] = @ \ {b}]
    /\ live' = [live EXCEPT ![t] = @ \cup {b}]
    /\ UNCHANGED <<made, claim, remote, bin, home, own, aux, tgt, pc>>

Map(t, b) ==
    /\ Holds(t) /\ home[b] = None
    /\ home' = [home EXCEPT ![b] = own[t]]
    /\ live' = [live EXCEPT ![t] = @ \cup {b}]
    /\ UNCHANGED <<made, claim, remote, bin, lists, own, aux, tgt, pc>>

(* A region that is one free block again is unmapped. *)
Unmap(t, b) ==
    /\ Holds(t) /\ b \in lists[own[t]]
    /\ lists' = [lists EXCEPT ![own[t]] = @ \ {b}]
    /\ home' = [home EXCEPT ![b] = None]
    /\ UNCHANGED <<made, claim, remote, bin, live, own, aux, tgt, pc>>

(* FREE of a block of the heap the thread holds: onto its bin. A large     *)
(* block goes to the lists, which FreeOwn then Flush stands for.           *)
FreeOwn(t, b) ==
    /\ Holds(t) /\ b \in live[t] /\ home[b] = own[t]
    /\ bin' = [bin EXCEPT ![own[t]] = @ \cup {b}]
    /\ live' = [live EXCEPT ![t] = @ \ {b}]
    /\ UNCHANGED <<made, claim, remote, lists, home, own, aux, tgt, pc>>

(* The bins freed for real, onto the lists. *)
Flush(t) ==
    /\ Holds(t) /\ bin[own[t]] /= {}
    /\ lists' = [lists EXCEPT ![own[t]] = @ \cup bin[own[t]]]
    /\ bin' = [bin EXCEPT ![own[t]] = {}]
    /\ UNCHANGED <<made, claim, remote, home, live, own, aux, tgt, pc>>

(* The holder's drain of its REMOTE onto its lists, when FIND misses. *)
Drain(t) ==
    /\ Holds(t) /\ remote[own[t]] /= {}
    /\ lists' = [lists EXCEPT ![own[t]] = @ \cup remote[own[t]]]
    /\ remote' = [remote EXCEPT ![own[t]] = {}]
    /\ UNCHANGED <<made, claim, bin, home, live, own, aux, tgt, pc>>

(* FREE of a block of a heap the thread does not hold, its region holding  *)
(* another heap or none: onto that heap's REMOTE, then Settle.             *)
Push(t, b) ==
    /\ pc[t] = "run" /\ b \in live[t] /\ home[b] /= own[t]
    /\ remote' = [remote EXCEPT ![home[b]] = @ \cup {b}]
    /\ live' = [live EXCEPT ![t] = @ \ {b}]
    /\ IF PushSettles
       THEN /\ tgt' = [tgt EXCEPT ![t] = home[b]]
            /\ Go(t, "look")
       ELSE UNCHANGED <<tgt, pc>>
    /\ UNCHANGED <<made, claim, bin, lists, home, own, aux>>

(* BLOCK-HEAP:RELEASE at the region's end: the bins flushed and REMOTE     *)
(* drained onto the lists. Blocks the region took stay live.               *)
Tidy(t) ==
    /\ Holds(t)
    /\ lists' = [lists EXCEPT ![own[t]] = @ \cup bin[own[t]]
                                            \cup remote[own[t]]]
    /\ bin' = [bin EXCEPT ![own[t]] = {}]
    /\ remote' = [remote EXCEPT ![own[t]] = {}]
    /\ Go(t, "rel")
    /\ UNCHANGED <<made, claim, home, live, own, aux, tgt>>

-----------------------------------------------------------------------------
(* Steps the code runs on to their end once begun: weakly fair. *)

(* Unclaim: atomic! of FREE, then Settle. *)
Unclaim(t) ==
    /\ pc[t] = "rel"
    /\ claim' = [claim EXCEPT ![own[t]] = "FREE"]
    /\ own' = [own EXCEPT ![t] = None]
    /\ tgt' = [tgt EXCEPT ![t] = own[t]]
    /\ Go(t, "look")
    /\ UNCHANGED <<made, remote, bin, lists, home, live, aux>>

(* Settle: while the heap's REMOTE is not empty and a claim of it wins,    *)
(* drain it and unclaim it.                                                *)
Look(t) ==
    /\ pc[t] = "look"
    /\ IF remote[tgt[t]] = {}
       THEN /\ tgt' = [tgt EXCEPT ![t] = None]
            /\ Go(t, "run")
       ELSE /\ Go(t, "claim")
            /\ UNCHANGED tgt
    /\ UNCHANGED <<made, claim, remote, bin, lists, home, live, own, aux>>

(* The claim: a load of CLAIM, then its atomic-cas when FREE, one step as  *)
(* only a winning atomic-cas changes CLAIM; a HELD heap's holder drains    *)
(* it. With ClaimCas = FALSE this reads FREE and SStore stores HELD.       *)
SClaim(t) ==
    /\ pc[t] = "claim"
    /\ IF claim[tgt[t]] = "HELD"
       THEN /\ tgt' = [tgt EXCEPT ![t] = None]
            /\ Go(t, "run")
            /\ UNCHANGED <<claim, aux>>
       ELSE IF ClaimCas
       THEN /\ claim' = [claim EXCEPT ![tgt[t]] = "HELD"]
            /\ aux' = [aux EXCEPT ![t] = tgt[t]]
            /\ Go(t, "drain")
            /\ UNCHANGED tgt
       ELSE /\ Go(t, "sstore")
            /\ UNCHANGED <<claim, aux, tgt>>
    /\ UNCHANGED <<made, remote, bin, lists, home, live, own>>

SStore(t) ==
    /\ pc[t] = "sstore"
    /\ claim' = [claim EXCEPT ![tgt[t]] = "HELD"]
    /\ aux' = [aux EXCEPT ![t] = tgt[t]]
    /\ Go(t, "drain")
    /\ UNCHANGED <<made, remote, bin, lists, home, live, own, tgt>>

SDrain(t) ==
    /\ pc[t] = "drain"
    /\ lists' = [lists EXCEPT ![tgt[t]] = @ \cup remote[tgt[t]]]
    /\ remote' = [remote EXCEPT ![tgt[t]] = {}]
    /\ Go(t, "free")
    /\ UNCHANGED <<made, claim, bin, home, live, own, aux, tgt>>

SFree(t) ==
    /\ pc[t] = "free"
    /\ claim' = [claim EXCEPT ![tgt[t]] = "FREE"]
    /\ aux' = [aux EXCEPT ![t] = None]
    /\ Go(t, "look")
    /\ UNCHANGED <<made, remote, bin, lists, home, live, own, tgt>>

Code(t) ==
    Store(t) \/ Unclaim(t) \/ Look(t) \/ SClaim(t) \/ SStore(t) \/ SDrain(t)
    \/ SFree(t)

Region(t) ==
    \/ New(t) \/ Flush(t) \/ Drain(t) \/ Tidy(t)
    \/ \E h \in Heaps : Claim(t, h)
    \/ \E b \in Blocks :
          TakeBin(t, b) \/ TakeList(t, b) \/ Map(t, b) \/ Unmap(t, b)
          \/ FreeOwn(t, b) \/ Push(t, b)

Next == \E t \in Threads : Region(t) \/ Code(t)

(* Each thread's Code is weakly fair: away from "run" exactly one of its   *)
(* steps is enabled, and stays so until it is taken. A region's steps are  *)
(* not fair.                                                               *)
Fairness == \A t \in Threads : WF_vars(Code(t))

Spec == Init /\ [][Next]_vars /\ Fairness

-----------------------------------------------------------------------------
(* Properties *)

(* The places a block is in. *)
Count(b) ==
    Cardinality({t \in Threads : b \in live[t]})
    + Cardinality({h \in Heaps : b \in bin[h]})
    + Cardinality({h \in Heaps : b \in lists[h]})
    + Cardinality({h \in Heaps : b \in remote[h]})

(* Every block a region holds is in exactly one place: live, or its own    *)
(* heap's bin, lists or REMOTE; a block no region holds is in none.        *)
Partition ==
    \A b \in Blocks :
        IF home[b] = None THEN Count(b) = 0
        ELSE /\ Count(b) = 1
             /\ \/ \E t \in Threads : b \in live[t]
                \/ b \in bin[home[b]] \cup lists[home[b]]
                         \cup remote[home[b]]

(* At most one thread holds a heap, and a held heap's CLAIM is HELD. *)
OnlyHolder ==
    \A h \in Heaps :
        LET holders == {t \in Threads : own[t] = h \/ aux[t] = h}
        IN  /\ Cardinality(holders) <= 1
            /\ holders /= {} => claim[h] = "HELD"

(* A FREE heap with blocks on its REMOTE has them drained or is held. *)
NoStranded ==
    \A h \in Heaps :
        (claim[h] = "FREE" /\ remote[h] /= {})
            ~> (remote[h] = {} \/ claim[h] = "HELD")
=============================================================================
