----------------------------- MODULE PtyTarget ------------------------------
(* One owner task's PTY targets (src/lib/process-pty-handle.f and          *)
(* src/lib/process-pty-io.f) with one record per child, as WITH-TARGET and *)
(* WITH-TTY-TARGET run them through IO-WITH. A scope RESERVEs a record     *)
(* before the spawn; a failed spawn reaps any child it started             *)
(* (IO-SPAWN-CLEAN) and CANCELs the record; a spawn that succeeds COMMITs  *)
(* the child's pid and descriptors into the record, LIVE, and IO-ENTER     *)
(* saves IO-SCOPE in the record's `outer` and points IO-SCOPE at it. The   *)
(* body may open scopes of its own, nested on a stack, and may close a     *)
(* descriptor its handle holds, clearing the record's cell (END-INPUT).    *)
(* Whether the body returns or throws, the finally runs IO-LEAVE:          *)
(* it reads the record IO-SCOPE names, restores IO-SCOPE from its `outer`, *)
(* and TAKE-RAW makes it DRAINING; IO-RETIRE takes and closes the watch,   *)
(* kills and reaps the child, takes and closes each other descriptor, and  *)
(* TEARDOWN-DONE frees the record. A taken cell holds -1, which            *)
(* IO-CLOSE-FD skips. Spawn, commit and teardown run as the code orders    *)
(* them: only one task owns its scopes. RESERVE's own failure, allocation, *)
(* throws before any record or child exists and leaves nothing to model.   *)
(* IO-RUN-BODY's check that the body handed back its own handle throws as  *)
(* the body's end, which BodyEnd stands for. The staged descriptors        *)
(* IO-SPAWN-CLEAN closes never reach the record. Addresses: malloc may     *)
(* hand a freed record's address out again, so a RESERVE takes any free    *)
(* address of Depth + 1, one more than the live records the stack can      *)
(* hold. Bounds: Depth nested scopes, Fds descriptors per record, the      *)
(* first of them the watch.                                                *)
EXTENDS Naturals, Sequences

CONSTANTS Depth, Fds

ASSUME Depth \in Nat \ {0} /\ Fds \in Nat \ {0}

Addrs == 1..(Depth + 1)
F == 1..Fds
PCs == {"spawn", "commit", "body", "leave", "watch", "reap", "fds", "free",
        "over"}

(* stack: the owner's open scopes, innermost last. A scope's pc is where   *)
(* IO-WITH is in it; own the record it reserved; raw the record IO-LEAVE   *)
(* read from IO-SCOPE; before IO-SCOPE as the scope began; k the           *)
(* descriptor IO-RETIRE takes next. scope: IO-SCOPE, 0 for none. rec: each *)
(* address's record, "free" when no record is allocated there. outer: a    *)
(* record's `outer` field. child: its child, "none" till spawned. cell:    *)
(* the record holds descriptor f open. closes, frees: the closes of each   *)
(* descriptor of the record's child and the frees of the record, since the *)
(* RESERVE that allocated it.                                              *)
VARIABLES stack, scope, rec, outer, child, cell, closes, frees

vars == <<stack, scope, rec, outer, child, cell, closes, frees>>

Frame == [pc : PCs, own : Addrs, raw : 0..(Depth + 1),
          before : 0..(Depth + 1), k : 1..(Fds + 1)]

TypeOK ==
    /\ stack \in Seq(Frame)
    /\ Len(stack) <= Depth
    /\ scope \in 0..(Depth + 1)
    /\ rec \in [Addrs -> {"free", "reserved", "live", "draining"}]
    /\ outer \in [Addrs -> 0..(Depth + 1)]
    /\ child \in [Addrs -> {"none", "live", "reaped"}]
    /\ cell \in [Addrs -> [F -> BOOLEAN]]
    /\ closes \in [Addrs -> [F -> 0..2]]
    /\ frees \in [Addrs -> 0..2]

Init ==
    /\ stack = <<>>
    /\ scope = 0
    /\ rec = [a \in Addrs |-> "free"]
    /\ outer = [a \in Addrs |-> 0]
    /\ child = [a \in Addrs |-> "none"]
    /\ cell = [a \in Addrs |-> [f \in F |-> FALSE]]
    /\ closes = [a \in Addrs |-> [f \in F |-> 0]]
    /\ frees = [a \in Addrs |-> 0]

Top == stack[Len(stack)]

At(p) == stack # <<>> /\ Top.pc = p

SetTop(r) == stack' = [stack EXCEPT ![Len(stack)] = r]

(* IO-RETIRE's take and close of descriptor f: a cell already taken holds  *)
(* -1, which IO-CLOSE-FD skips.                                            *)
TakeClose(a, f) ==
    /\ cell' = [cell EXCEPT ![a][f] = FALSE]
    /\ closes' = [closes EXCEPT ![a][f] = IF cell[a][f] THEN @ + 1 ELSE @]

(* ---- A scope's steps                                                    *)

(* The owner, between scopes or in a body, opens a scope.                  *)
Reserve ==
    /\ Len(stack) < Depth
    /\ stack = <<>> \/ At("body")
    /\ \E a \in Addrs :
        /\ rec[a] = "free"
        /\ rec' = [rec EXCEPT ![a] = "reserved"]
        /\ outer' = [outer EXCEPT ![a] = 0]
        /\ child' = [child EXCEPT ![a] = "none"]
        /\ cell' = [cell EXCEPT ![a] = [f \in F |-> FALSE]]
        /\ closes' = [closes EXCEPT ![a] = [f \in F |-> 0]]
        /\ frees' = [frees EXCEPT ![a] = 0]
        /\ stack' = Append(stack, [pc |-> "spawn", own |-> a, raw |-> 0,
                                   before |-> scope, k |-> 1])
    /\ UNCHANGED scope

SpawnOk ==
    /\ At("spawn")
    /\ child' = [child EXCEPT ![Top.own] = "live"]
    /\ SetTop([Top EXCEPT !.pc = "commit"])
    /\ UNCHANGED <<scope, rec, outer, cell, closes, frees>>

(* The build threw, before or after the spawn: IO-SPAWN-CLEAN reaps any    *)
(* child, CANCEL frees the record, and the throw leaves IO-WITH.           *)
SpawnFail ==
    /\ At("spawn")
    /\ \E c \in {"none", "reaped"} : child' = [child EXCEPT ![Top.own] = c]
    /\ rec' = [rec EXCEPT ![Top.own] = "free"]
    /\ frees' = [frees EXCEPT ![Top.own] = @ + 1]
    /\ SetTop([Top EXCEPT !.pc = "over"])
    /\ UNCHANGED <<scope, outer, cell, closes>>

(* COMMIT fills the record with the child's descriptors, then IO-ENTER.    *)
(* Descriptor 1, the watch, is absent when the child had already exited.   *)
Commit ==
    /\ At("commit")
    /\ LET a == Top.own IN
        /\ rec' = [rec EXCEPT ![a] = "live"]
        /\ \E watch \in BOOLEAN :
            cell' = [cell EXCEPT ![a] = [f \in F |-> f # 1 \/ watch]]
        /\ outer' = [outer EXCEPT ![a] = scope]
        /\ scope' = a
    /\ SetTop([Top EXCEPT !.pc = "body"])
    /\ UNCHANGED <<child, closes, frees>>

(* END-INPUT through any open scope's handle: the body may hold            *)
(* the handles of the scopes around it. The watch stays with the record.   *)
BodyClose ==
    /\ At("body")
    /\ \E i \in 1..Len(stack), f \in F \ {1} :
        /\ cell[stack[i].own][f]
        /\ TakeClose(stack[i].own, f)
    /\ UNCHANGED <<stack, scope, rec, outer, child, frees>>

BodyEnd ==
    /\ At("body")
    /\ SetTop([Top EXCEPT !.pc = "leave"])
    /\ UNCHANGED <<scope, rec, outer, child, cell, closes, frees>>

(* IO-LEAVE: the record IO-SCOPE names, IO-SCOPE restored from its         *)
(* `outer`, then TAKE-RAW.                                                 *)
Take ==
    /\ At("leave")
    /\ LET raw == scope IN
        /\ scope' = outer[raw]
        /\ rec' = [rec EXCEPT ![raw] = "draining"]
        /\ SetTop([Top EXCEPT !.pc = "watch", !.raw = raw])
    /\ UNCHANGED <<outer, child, cell, closes, frees>>

(* The watch first, then, after KillReap, each other descriptor in turn.   *)
CloseFd ==
    /\ At("watch") \/ At("fds")
    /\ TakeClose(Top.raw, Top.k)
    /\ SetTop([Top EXCEPT
                !.pc = CASE Top.pc = "watch" -> "reap"
                         [] Top.k = Fds -> "free"
                         [] OTHER -> "fds",
                !.k = Top.k + 1])
    /\ UNCHANGED <<scope, rec, outer, child, frees>>

KillReap ==
    /\ At("reap")
    /\ child' = [child EXCEPT ![Top.raw] = "reaped"]
    /\ SetTop([Top EXCEPT !.pc = IF Fds = 1 THEN "free" ELSE "fds"])
    /\ UNCHANGED <<scope, rec, outer, cell, closes, frees>>

(* TEARDOWN-DONE.                                                          *)
Free ==
    /\ At("free")
    /\ rec' = [rec EXCEPT ![Top.raw] = "free"]
    /\ frees' = [frees EXCEPT ![Top.raw] = @ + 1]
    /\ SetTop([Top EXCEPT !.pc = "over"])
    /\ UNCHANGED <<scope, outer, child, cell, closes>>

(* IO-WITH returns or rethrows into the scope around it.                   *)
Return ==
    /\ At("over")
    /\ stack' = SubSeq(stack, 1, Len(stack) - 1)
    /\ UNCHANGED <<scope, rec, outer, child, cell, closes, frees>>

Code == SpawnOk \/ SpawnFail \/ Commit \/ Take \/ CloseFd \/ KillReap
        \/ Free \/ Return

Next == Code \/ Reserve \/ BodyClose \/ BodyEnd

(* The code's steps are weakly fair. Every body ends: strongly fair at     *)
(* each depth, since a body that opens a scope is not enabled to end       *)
(* until that scope returns. Opening a scope and a body's closes are not   *)
(* fair.                                                                   *)
Fairness ==
    /\ WF_vars(Code)
    /\ \A d \in 1..Depth : SF_vars(BodyEnd /\ Len(stack) = d)

Spec == Init /\ [][Next]_vars /\ Fairness

-----------------------------------------------------------------------------
(* Properties                                                              *)

ClosedOnce == \A a \in Addrs, f \in F : closes[a][f] <= 1

(* No record is freed with its child unreaped.                             *)
ReapedBeforeFree == \A a \in Addrs : rec[a] = "free" => child[a] # "live"

(* No record is freed still holding a descriptor.                          *)
DrainedBeforeFree ==
    \A a \in Addrs, f \in F : rec[a] = "free" => ~cell[a][f]

FreedOnce == \A a \in Addrs : frees[a] <= 1

(* As a scope returns, IO-SCOPE is what it was as the scope began.         *)
ScopeRestored == At("over") => scope = Top.before

(* Every record allocated is freed.                                        *)
Freed == \A a \in Addrs : rec[a] # "free" ~> rec[a] = "free"
=============================================================================
