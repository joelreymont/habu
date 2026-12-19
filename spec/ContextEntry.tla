---------------------------- MODULE ContextEntry ----------------------------
(* One callback slot's entry and the tasks that bind and unbind it         *)
(* (src/lib/task.f CONTEXT-BIND and CONTEXT-UNBIND). The entry is the      *)
(* owner cell (CB-BINDING-OWNER: IDLE 0 or BUSY) and the region it names   *)
(* (CB-BINDING-REGION: 0 or a task's region). It is FREE when IDLE naming  *)
(* no region, BOUND when IDLE naming one, and BUSY while a mover, a bind   *)
(* or an unbind, reads or moves it. Each task binds the slot to its own    *)
(* region, may bind it again while its binding stands, and unbinds it only *)
(* after a bind of its own won, as task-test's BIND-PAIR and BIND-UNBIND   *)
(* do; FFI-CALLBACK:UNBIND leaves that to its callers.                     *)
(*                                                                         *)
(* A bind CASes the owner IDLE -> BUSY, else is rejected with nothing      *)
(* moved. Holding BUSY it reads the region: none, it names its own and     *)
(* hands the entry back, winning the binding; its own, it hands it back    *)
(* and wins; another's, it hands it back and is rejected. An unbind CASes  *)
(* the owner IDLE -> BUSY; meeting BUSY it yields and CASes again; holding *)
(* BUSY it names no region and hands the entry back.                       *)
(*                                                                         *)
(* OnBusy says what an unbind does when its CAS meets BUSY: "wait", the    *)
(* code; "reject", the code before the unbind waited, which threw          *)
(* E-TASK-STATE; "take", a mutant that goes on as though its CAS had taken *)
(* BUSY. A rejected unbind leaves its task at "dead": its binding stays.   *)
(*                                                                         *)
(* BindOrder says when a bind reads the region: "cas", the code, under the *)
(* BUSY its CAS took; "read", a mutant that reads it before the CAS and    *)
(* decides on that read.                                                   *)
(*                                                                         *)
(* Left out: a caller binding (CALLER n, made by CALLER-BIND) and INSIDE t *)
(* (a thread entered through the slot). CALLER-BIND takes BUSY only from   *)
(* IDLE and hands a bound entry back rejected, as a losing bind does; an   *)
(* unbind takes CALLER 0 by the same loop with `from` CALLER, and CALLER n *)
(* with n > 0 and INSIDE t reject it by design. Without them the unbind's  *)
(* CAS always expects IDLE (its `from` is 0). Also left out: a task's end  *)
(* (ENTRY-END), which takes BUSY by the same CAS from IDLE and only clears *)
(* an entry naming the ending task's region; and the yield between CASes,  *)
(* which moves nothing.                                                    *)
(*                                                                         *)
(* Also left out: an unbind by a task whose binding it is not, which       *)
(* CONTEXT-UNBIND does not refuse, and binds of the main region by several *)
(* tasks, which CONTEXT-CHECK allows and which all win one binding.        *)
(* BindingKept is stated per task and covers neither.                      *)
(*                                                                         *)
(* Each step below is one atomic step of an interleaving. On arm64         *)
(* atomic-cas is CASAL, atomic@ LDAR and atomic! STLR; on x86-64           *)
(* atomic-cas is lock cmpxchg and atomic! xchg, both full barriers. These  *)
(* accesses are therefore sequentially consistent with each other.         *)
EXTENDS Naturals

CONSTANTS Tasks, OnBusy, BindOrder

ASSUME OnBusy \in {"wait", "reject", "take"}
ASSUME BindOrder \in {"cas", "read"}

None == "none"

(* owner: the owner cell; holder: the mover whose CAS took BUSY, a ghost   *)
(* the code does not keep; region: the region the entry names; pc: each    *)
(* task's place.                                                           *)
VARIABLES owner, holder, region, pc
vars == <<owner, holder, region, pc>>

(* The places where a task holds the entry BUSY by its own CAS.            *)
Holding == {"bread", "bname", "bwin", "blose", "uname", "ufree"}
(* Where a "read" bind waits for its CAS, by the region it read: none, its *)
(* own or another's.                                                       *)
Peeked == {"pnone", "pmine", "pother"}
Places == {"idle", "owns", "ucas", "dead"} \cup Holding \cup Peeked

TypeOK ==
    /\ owner \in {"idle", "busy"}
    /\ holder \in Tasks \cup {None}
    /\ region \in Tasks \cup {None}
    /\ pc \in [Tasks -> Places]

Init ==
    /\ owner = "idle"
    /\ holder = None
    /\ region = None
    /\ pc = [t \in Tasks |-> "idle"]

(* ---- CONTEXT-BIND of the task's own region ------------------------------ *)
(* The CAS from IDLE; one that meets BUSY is rejected and moves nothing.   *)
BindCas(t) ==
    /\ BindOrder = "cas" /\ pc[t] \in {"idle", "owns"} /\ owner = "idle"
    /\ owner' = "busy" /\ holder' = t
    /\ pc' = [pc EXCEPT ![t] = "bread"]
    /\ UNCHANGED region

(* "read": the region read before the CAS; then the CAS, which decides on  *)
(* that read, or meets BUSY and is rejected.                               *)
BindPeek(t) ==
    /\ BindOrder = "read" /\ pc[t] = "idle"
    /\ pc' = [pc EXCEPT ![t] =
                 IF region = None THEN "pnone"
                 ELSE IF region = t THEN "pmine" ELSE "pother"]
    /\ UNCHANGED <<owner, holder, region>>

BindPeekCas(t) ==
    /\ pc[t] \in Peeked
    /\ \/ /\ owner = "idle"
          /\ owner' = "busy" /\ holder' = t
          /\ pc' = [pc EXCEPT ![t] =
                       IF pc[t] = "pnone" THEN "bname"
                       ELSE IF pc[t] = "pmine" THEN "bwin" ELSE "blose"]
       \/ /\ owner = "busy"
          /\ pc' = [pc EXCEPT ![t] = "idle"]
          /\ UNCHANGED <<owner, holder>>
    /\ UNCHANGED region

BindRead(t) ==
    /\ pc[t] = "bread"
    /\ pc' = [pc EXCEPT ![t] =
                 IF region = None THEN "bname"
                 ELSE IF region = t THEN "bwin" ELSE "blose"]
    /\ UNCHANGED <<owner, holder, region>>

(* ENTRY-NAME!: the region, then its count, which nothing here reads.      *)
BindName(t) ==
    /\ pc[t] = "bname"
    /\ region' = t
    /\ pc' = [pc EXCEPT ![t] = "bwin"]
    /\ UNCHANGED <<owner, holder>>

BindWin(t) ==
    /\ pc[t] = "bwin"
    /\ owner' = "idle" /\ holder' = None
    /\ pc' = [pc EXCEPT ![t] = "owns"]
    /\ UNCHANGED region

BindLose(t) ==
    /\ pc[t] = "blose"
    /\ owner' = "idle" /\ holder' = None
    /\ pc' = [pc EXCEPT ![t] = "idle"]
    /\ UNCHANGED region

(* ---- CONTEXT-UNBIND by the task whose binding it is --------------------- *)
UnbindStart(t) ==
    /\ pc[t] = "owns"
    /\ pc' = [pc EXCEPT ![t] = "ucas"]
    /\ UNCHANGED <<owner, holder, region>>

(* The CAS from IDLE takes BUSY. One that meets BUSY under "wait" moves    *)
(* nothing: the code yields and CASes again.                               *)
UnbindCas(t) ==
    /\ pc[t] = "ucas"
    /\ \/ /\ owner = "idle"
          /\ owner' = "busy" /\ holder' = t
          /\ pc' = [pc EXCEPT ![t] = "uname"]
       \/ /\ owner = "busy" /\ OnBusy = "reject"
          /\ pc' = [pc EXCEPT ![t] = "dead"]
          /\ UNCHANGED <<owner, holder>>
       \/ /\ owner = "busy" /\ OnBusy = "take"
          /\ pc' = [pc EXCEPT ![t] = "uname"]
          /\ UNCHANGED <<owner, holder>>
    /\ UNCHANGED region

UnbindName(t) ==
    /\ pc[t] = "uname"
    /\ region' = None
    /\ pc' = [pc EXCEPT ![t] = "ufree"]
    /\ UNCHANGED <<owner, holder>>

UnbindFree(t) ==
    /\ pc[t] = "ufree"
    /\ owner' = "idle" /\ holder' = None
    /\ pc' = [pc EXCEPT ![t] = "idle"]
    /\ UNCHANGED region

(* The steps of a bind or unbind under way, which no caller stops.         *)
Moving(t) ==
    BindRead(t) \/ BindName(t) \/ BindWin(t) \/ BindLose(t)
    \/ UnbindName(t) \/ UnbindFree(t)

Next ==
    \E t \in Tasks :
        BindCas(t) \/ BindPeek(t) \/ BindPeekCas(t) \/ UnbindStart(t) \/ UnbindCas(t) \/ Moving(t)

(* A bind or unbind under way goes on. A task need not bind, nor unbind    *)
(* what it won. The unbind's CAS is strongly fair, an assumption: other    *)
(* tasks' binds can keep taking BUSY, but each hands it back, so the entry *)
(* keeps coming back IDLE, and the unbind is assumed to CAS during one of  *)
(* those IDLE spells in the end.                                           *)
Spec ==
    /\ Init /\ [][Next]_vars
    /\ \A t \in Tasks : WF_vars(Moving(t)) /\ SF_vars(UnbindCas(t))

(* A mover reads and stores the entry only while BUSY is its own: no       *)
(* unbind releases an entry another mover holds.                           *)
OneMover ==
    \A t \in Tasks : pc[t] \in Holding => owner = "busy" /\ holder = t

(* A binding a task won names its region until that task unbinds it: no    *)
(* other task's bind renames it.                                           *)
BindingKept ==
    \A t \in Tasks : pc[t] \in {"owns", "ucas", "dead"} => region = t

(* An unbind that started unbinds the entry and returns: no other mover's  *)
(* BUSY rejects it.                                                        *)
UnbindEnds == \A t \in Tasks : pc[t] = "ucas" ~> pc[t] = "idle"
=============================================================================
