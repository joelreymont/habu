----------------------------- MODULE DoesFrame ------------------------------
(* One `create … does>` definer's open checker frame as the native         *)
(* compiler drives it, one compile unit after another, under the DOES-FRAME *)
(* table (idle, open, split, finishing). The compile (t0.f COMPILE, RUN,   *)
(* SCAN, LOWER, PUBLISH-IT) sends the inputs: start when the head's check  *)
(* starts (CHECK-DOES-HEAD), which pushes the rollback frame (RBF-PUSH);   *)
(* head when the head's scan returns; clause when the clause's scan        *)
(* returns, carrying the created effect it certified, which the machine    *)
(* keeps; publish once the definer's record is appended                    *)
(* (PUBLISH-PENDING-DOES), which gives the effect to the definer's own     *)
(* symbol and writes its facts text; commit, which keeps the frame's       *)
(* entries (RBF-FINALIZE). SETTLE-UNIT sends withheld for a definer the    *)
(* compile withheld (E-COMP-RECOVERY) whose unit gave it a record, which   *)
(* keeps the definer's record marked as a recovery record, gives it the    *)
(* effect and keeps the frame's entries; and fail for every other rejected *)
(* end (any other throw, or a withheld definer its unit gave no record),   *)
(* which pops the frame (RBF-POP). A colon unit's settle sends withheld or *)
(* fail to an idle machine, which moves nothing. Every other pair is out   *)
(* of turn: the step dies (OOT). A scan may open a rollback scope of its   *)
(* own (a candidate scope, a verifier window), which its own finally       *)
(* closes, on a throw too, before the throw leaves it. Nothing between     *)
(* publish and commit throws (ndict-append dies), so finishing meets no    *)
(* fail. Bounds: Units compile units in sequence, each a colon word, a     *)
(* checked definer or a TRUSTED: definer; one inner scope per scan.        *)
EXTENDS Naturals, Sequences

CONSTANT Units

States == {"idle", "open", "split", "finishing"}
Inputs == {"start", "head", "clause", "publish", "commit", "withheld", "fail"}

(* The table: each row's state and input, and its next state.             *)
Rows == {<<"idle", "start">>, <<"idle", "withheld">>, <<"idle", "fail">>,
         <<"open", "head">>, <<"open", "fail">>,
         <<"split", "clause">>, <<"split", "publish">>,
         <<"split", "withheld">>, <<"split", "fail">>,
         <<"finishing", "commit">>}

Target(p) ==
    CASE p = <<"idle", "start">>       -> "open"
      [] p = <<"open", "head">>        -> "split"
      [] p = <<"split", "clause">>     -> "split"
      [] p = <<"split", "publish">>    -> "finishing"
      [] p = <<"finishing", "commit">> -> "idle"
      [] OTHER                         -> "idle"

Table == [p \in Rows |-> Target(p)]

(* Every pair is a row or named out of turn.                               *)
OutOfTurn == {<<"idle", "head">>, <<"idle", "clause">>,
              <<"idle", "publish">>, <<"idle", "commit">>,
              <<"open", "start">>, <<"open", "clause">>,
              <<"open", "publish">>, <<"open", "commit">>,
              <<"open", "withheld">>,
              <<"split", "start">>, <<"split", "head">>,
              <<"split", "commit">>,
              <<"finishing", "start">>, <<"finishing", "head">>,
              <<"finishing", "clause">>, <<"finishing", "publish">>,
              <<"finishing", "withheld">>, <<"finishing", "fail">>}

ASSUME /\ Rows \cap OutOfTurn = {}
       /\ Rows \cup OutOfTurn = States \X Inputs

Kinds == {"colon", "checked", "trusted"}
Ends == {"ok", "recovery", "error"}

(* frame: the machine's state. oot: a step met an out-of-turn pair. pc:    *)
(* where the unit's compile is. kind: the unit's. made: the unit gave the  *)
(* definer a record. rc: the code its compile ends with. rbf: the rollback *)
(* frames, "does" the definer's, "inner" a scan's own. used: the scan in   *)
(* hand opened its inner scope. rec: the definer's checker record: none    *)
(* before start, pending, then published, kept (withheld, a recovery       *)
(* record) or rolled (popped). settles: how often it was published, kept   *)
(* or rolled. eff: the created effect the machine holds. latched: the      *)
(* clause certified one. creates: the definer's symbol was given it.       *)
(* marked: its record is marked a recovery record by the machine. headRec, *)
(* clauseRec: the head's or the clause's scan bound a recovery record.     *)
(* pushes, closes: the definer frame's pushes and its pops or finalizes.   *)
(* badpop: a close took a frame not the definer's. unit: the compile unit  *)
(* in hand.                                                                *)
VARIABLES frame, oot, pc, kind, made, rc, rbf, used, rec, settles, eff,
          latched, creates, marked, headRec, clauseRec, pushes, closes,
          badpop, unit
vars == <<frame, oot, pc, kind, made, rc, rbf, used, rec, settles, eff,
          latched, creates, marked, headRec, clauseRec, pushes, closes,
          badpop, unit>>

Init ==
    /\ frame = "idle"
    /\ oot = FALSE
    /\ pc = "stage"
    /\ kind = "colon"
    /\ made = FALSE
    /\ rc = "ok"
    /\ rbf = <<>>
    /\ used = FALSE
    /\ rec = "none"
    /\ settles = 0
    /\ eff = 0
    /\ latched = FALSE
    /\ creates = FALSE
    /\ marked = FALSE
    /\ headRec = FALSE
    /\ clauseRec = FALSE
    /\ pushes = 0
    /\ closes = 0
    /\ badpop = FALSE
    /\ unit = 1

(* The machine's step on input i: a row moves it, any other pair dies.     *)
Move(i) ==
    IF <<frame, i>> \in Rows
       THEN /\ frame' = Table[<<frame, i>>]
            /\ oot' = oot
       ELSE /\ frame' = frame
            /\ oot' = TRUE

InnerOpen == rbf # <<>> /\ rbf[Len(rbf)] = "inner"

(* RBF-POP or RBF-FINALIZE of the definer's frame: both take the top one.  *)
Close ==
    /\ rbf # <<>>
    /\ badpop' = (badpop \/ rbf[Len(rbf)] # "does")
    /\ rbf' = SubSeq(rbf, 1, Len(rbf) - 1)
    /\ closes' = closes + 1

(* A throw out of a scan: the scan's own finally closes its inner scope.   *)
Unwind ==
    rbf' = IF InnerOpen THEN SubSeq(rbf, 1, Len(rbf) - 1) ELSE rbf

(* ---- The compile                                                        *)
Stage ==
    /\ pc = "stage"
    /\ \E k \in Kinds :
           /\ kind' = k
           /\ made' \in IF k = "colon" THEN {FALSE} ELSE BOOLEAN
           /\ pc' = IF k = "colon" THEN "body" ELSE "cut"
    /\ UNCHANGED <<frame, oot, rc, rbf, used, rec, settles, eff, latched,
                   creates, marked, headRec, clauseRec, pushes, closes,
                   badpop, unit>>

(* A colon unit's whole compile: the machine is not asked.                 *)
ColonBody ==
    /\ pc = "body"
    /\ \E r \in Ends : rc' = r
    /\ pc' = "settle"
    /\ UNCHANGED <<frame, oot, kind, made, rbf, used, rec, settles, eff,
                   latched, creates, marked, headRec, clauseRec, pushes,
                   closes, badpop, unit>>

(* DOES-CUT-CK rejects before the frame opens.                             *)
CutFail ==
    /\ pc = "cut"
    /\ rc' = "error"
    /\ pc' = "settle"
    /\ UNCHANGED <<frame, oot, kind, made, rbf, used, rec, settles, eff,
                   latched, creates, marked, headRec, clauseRec, pushes,
                   closes, badpop, unit>>

(* start: RBF-PUSH; the machine takes the pending record's index.          *)
Begin ==
    /\ pc = "cut"
    /\ Move("start")
    /\ rbf' = Append(rbf, "does")
    /\ pushes' = pushes + 1
    /\ rec' = "pending"
    /\ pc' = "head"
    /\ UNCHANGED <<kind, made, rc, used, settles, eff, latched, creates,
                   marked, headRec, clauseRec, closes, badpop, unit>>

(* A scan opens a rollback scope of its own and closes it.                 *)
InnerPush ==
    /\ pc \in {"head", "clause"}
    /\ ~used
    /\ rbf' = Append(rbf, "inner")
    /\ used' = TRUE
    /\ UNCHANGED <<frame, oot, pc, kind, made, rc, rec, settles, eff, latched,
                   creates, marked, headRec, clauseRec, pushes, closes,
                   badpop, unit>>

InnerPop ==
    /\ pc \in {"head", "clause"}
    /\ InnerOpen
    /\ rbf' = SubSeq(rbf, 1, Len(rbf) - 1)
    /\ UNCHANGED <<frame, oot, pc, kind, made, rc, used, rec, settles, eff,
                   latched, creates, marked, headRec, clauseRec, pushes,
                   closes, badpop, unit>>

HeadDone ==
    /\ pc = "head"
    /\ ~InnerOpen
    /\ Move("head")
    /\ \E h \in BOOLEAN : headRec' = h
    /\ used' = FALSE
    /\ pc' = "clause"
    /\ UNCHANGED <<kind, made, rc, rbf, rec, settles, eff, latched, creates,
                   marked, clauseRec, pushes, closes, badpop, unit>>

(* A rejected head or clause, or a throw out of either scan.               *)
ScanFail ==
    /\ pc \in {"head", "clause"}
    /\ Unwind
    /\ rc' = "error"
    /\ pc' = "settle"
    /\ UNCHANGED <<frame, oot, kind, made, used, rec, settles, eff, latched,
                   creates, marked, headRec, clauseRec, pushes, closes,
                   badpop, unit>>

(* clause: the machine keeps the effect the clause certified, or none.     *)
ClauseDone ==
    /\ pc = "clause"
    /\ ~InnerOpen
    /\ Move("clause")
    /\ \E c \in BOOLEAN, e \in {0, 1} :
           /\ clauseRec' = c
           /\ eff' = e
           /\ latched' = (e = 1)
    /\ used' = FALSE
    /\ pc' = "verdict"
    /\ UNCHANGED <<kind, made, rc, rbf, rec, settles, creates, marked,
                   headRec, pushes, closes, badpop, unit>>

(* VERDICT-CK after DECLARE-SIG: a recovering reader withholds a unit      *)
(* whose head or clause bound a recovery record, or a TRUSTED: one whose   *)
(* signature the checker rejected; any other reader goes on.               *)
Verdict ==
    /\ pc = "verdict"
    /\ \/ /\ headRec \/ clauseRec \/ kind = "trusted"
          /\ rc' = "recovery"
          /\ pc' = "settle"
       \/ /\ rc' = rc
          /\ pc' = "lower"
    /\ UNCHANGED <<frame, oot, kind, made, rbf, used, rec, settles, eff,
                   latched, creates, marked, headRec, clauseRec, pushes,
                   closes, badpop, unit>>

(* LOWER's checks and walks, and the publication's proofs before its       *)
(* record is appended.                                                     *)
Lower ==
    /\ pc = "lower"
    /\ \/ /\ rc' = "error"
          /\ pc' = "settle"
       \/ /\ rc' = rc
          /\ pc' = "publish"
    /\ UNCHANGED <<frame, oot, kind, made, rbf, used, rec, settles, eff,
                   latched, creates, marked, headRec, clauseRec, pushes,
                   closes, badpop, unit>>

(* publish: the definer's own symbol takes the effect and its facts text.  *)
Publish ==
    /\ pc = "publish"
    /\ Move("publish")
    /\ rec' = "published"
    /\ settles' = settles + 1
    /\ creates' = (eff = 1)
    /\ eff' = 0
    /\ pc' = "commit"
    /\ UNCHANGED <<kind, made, rc, rbf, used, latched, marked, headRec,
                   clauseRec, pushes, closes, badpop, unit>>

(* commit: RBF-FINALIZE keeps the frame's entries.                         *)
Commit ==
    /\ pc = "commit"
    /\ Move("commit")
    /\ Close
    /\ rc' = "ok"
    /\ pc' = "settle"
    /\ UNCHANGED <<kind, made, used, rec, settles, eff, latched, creates,
                   marked, headRec, clauseRec, pushes, unit>>

(* SETTLE-UNIT: a published unit sends nothing.                            *)
SettleOk ==
    /\ pc = "settle"
    /\ rc = "ok"
    /\ pc' = "done"
    /\ UNCHANGED <<frame, oot, kind, made, rc, rbf, used, rec, settles, eff,
                   latched, creates, marked, headRec, clauseRec, pushes,
                   closes, badpop, unit>>

(* withheld, a definer its unit gave a record: the record stays as a       *)
(* recovery record and takes the effect; RBF-FINALIZE. A colon unit's      *)
(* moves nothing.                                                          *)
SettleWithheld ==
    /\ pc = "settle"
    /\ rc = "recovery"
    /\ kind = "colon" \/ made
    /\ Move("withheld")
    /\ IF frame = "split"
          THEN /\ Close
               /\ rec' = "kept"
               /\ settles' = settles + 1
               /\ marked' = TRUE
               /\ creates' = (eff = 1)
               /\ eff' = 0
          ELSE UNCHANGED <<rbf, closes, badpop, rec, settles, marked,
                           creates, eff>>
    /\ pc' = "done"
    /\ UNCHANGED <<kind, made, rc, used, latched, headRec, clauseRec, pushes,
                   unit>>

(* fail, a rejected unit or a withheld definer its unit gave no record:    *)
(* RBF-POP takes back what the frame recorded and drops the effect. An     *)
(* idle machine (a colon unit, or a cut rejected before start) moves       *)
(* nothing.                                                                *)
SettleFail ==
    /\ pc = "settle"
    /\ \/ rc = "error"
       \/ rc = "recovery" /\ kind # "colon" /\ ~made
    /\ Move("fail")
    /\ IF frame \in {"open", "split"}
          THEN /\ Close
               /\ rec' = "rolled"
               /\ settles' = settles + 1
               /\ creates' = FALSE
               /\ eff' = 0
          ELSE UNCHANGED <<rbf, closes, badpop, rec, settles, creates, eff>>
    /\ pc' = "done"
    /\ UNCHANGED <<kind, made, rc, used, latched, marked, headRec, clauseRec,
                   pushes, unit>>

(* The next unit starts from what the last left: frame, oot, rbf, badpop.  *)
NextUnit ==
    /\ pc = "done"
    /\ unit < Units
    /\ unit' = unit + 1
    /\ pc' = "stage"
    /\ kind' = "colon"
    /\ made' = FALSE
    /\ rc' = "ok"
    /\ used' = FALSE
    /\ rec' = "none"
    /\ settles' = 0
    /\ latched' = FALSE
    /\ creates' = FALSE
    /\ marked' = FALSE
    /\ headRec' = FALSE
    /\ clauseRec' = FALSE
    /\ pushes' = 0
    /\ closes' = 0
    /\ UNCHANGED <<frame, oot, rbf, eff, badpop>>

Finished ==
    /\ pc = "done"
    /\ unit = Units
    /\ UNCHANGED vars

Next ==
    \/ Stage \/ ColonBody \/ CutFail \/ Begin \/ InnerPush \/ InnerPop
    \/ HeadDone \/ ScanFail \/ ClauseDone \/ Verdict \/ Lower \/ Publish
    \/ Commit \/ SettleOk \/ SettleWithheld \/ SettleFail \/ NextUnit
    \/ Finished

(* The compile is one thread that runs on: every step it may take is fair. *)
Spec == Init /\ [][Next]_vars /\ WF_vars(Next)

TypeOK ==
    /\ frame \in States
    /\ oot \in BOOLEAN
    /\ pc \in {"stage", "body", "cut", "head", "clause", "verdict", "lower",
               "publish", "commit", "settle", "done"}
    /\ kind \in Kinds
    /\ made \in BOOLEAN
    /\ rc \in Ends
    /\ rbf \in Seq({"does", "inner"})
    /\ used \in BOOLEAN
    /\ rec \in {"none", "pending", "published", "kept", "rolled"}
    /\ settles \in 0..2
    /\ eff \in {0, 1}
    /\ latched \in BOOLEAN
    /\ creates \in BOOLEAN
    /\ marked \in BOOLEAN
    /\ headRec \in BOOLEAN
    /\ clauseRec \in BOOLEAN
    /\ pushes \in 0..2
    /\ closes \in 0..2
    /\ badpop \in BOOLEAN
    /\ unit \in 1..Units

(* No step meets a pair outside the table.                                 *)
InTurn == ~oot

(* The definer's frame is on the stack exactly while the machine is not    *)
(* idle, and only once.                                                    *)
DoesCount == Len(SelectSeq(rbf, LAMBDA x : x = "does"))
OneFrame == DoesCount = IF frame = "idle" THEN 0 ELSE 1

(* Every close takes the definer's own frame, once per push.               *)
PopOnce ==
    /\ ~badpop
    /\ closes <= pushes
    /\ pushes - closes = IF frame = "idle" THEN 0 ELSE 1

(* Every exit returns to idle with nothing on the stack and no effect.     *)
ExitsIdle == pc \in {"stage", "done"} =>
    /\ frame = "idle"
    /\ rbf = <<>>
    /\ eff = 0

(* No effect outlives its frame.                                           *)
NoStaleEffect == frame = "idle" => eff = 0

(* The definer's record is published, kept or rolled back exactly once.    *)
SettledOnce ==
    /\ settles <= 1
    /\ (pc = "done" /\ rec # "none") => settles = 1
    /\ (pc = "done" /\ kind # "colon" /\ pushes = 1) =>
           rec \in {"published", "kept", "rolled"}

(* A kept or published definer's own symbol takes the effect its clause    *)
(* certified; a rolled one takes none. Only a definer its unit gave a      *)
(* record is kept, and it is marked a recovery record.                     *)
Created ==
    /\ (pc = "done" /\ rec \in {"published", "kept"}) => (creates <=> latched)
    /\ rec = "rolled" => ~creates
    /\ rec = "kept" => (marked /\ made)

(* Every unit ends.                                                        *)
UnitEnds == pc = "stage" ~> pc = "done"
=============================================================================
