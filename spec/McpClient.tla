----------------------------- MODULE McpClient ------------------------------
(* One entry of MCP's client table (src/lib/net/mcp.f) through the clients *)
(* its owner tasks open on it, with any other task free to REQUEST-STOP    *)
(* any client value it was given, a stale one included. Each step under    *)
(* LOCK is one step: CLAIM, REJECT-STOPPED, STOP@, HANDLE!, QUEUE (the     *)
(* check and CURL:STREAM-START in one hold), HANDLE-TAKE, RELEASE's hold   *)
(* and REQUEST-STOP (HELD-ENTRY, the stop and CANCEL-TRANSFER in one       *)
(* hold). RETIRE is one step: once HANDLE-TAKE has left the entry's handle *)
(* none, no other task reaches the handle it cancels, drains and cleans    *)
(* up. A CLAIM finds a free entry or GROWs one; the model has one entry,   *)
(* which an owner may open only while it is free, since other entries      *)
(* coordinate nothing with it. An owner OPENs (CLAIM, then FILL-ENTRY,     *)
(* whose failure RELEASEs the entry), asks (TOOLS, CALL, READ or REQUEST:  *)
(* REJECT-STOPPED, then each exchange's PREPARE, QUEUE, TRANSFER and       *)
(* SETTLE, TOOLS' next page straight from SETTLE to PREPARE), and CLOSEs.  *)
(* A halt is served at CURL:NEXT while the transfer is in flight, which    *)
(* gives the transfer up and leaves the handle in the entry, at PREPARE's  *)
(* HALT-UNWIND before each exchange, or at the owner's own PAUSE between   *)
(* calls; the owner then CLOSEs in its finally, as mcp.f's CLOSE says a    *)
(* caller that must survive a halt does, and ends. NEXT takes the reply of *)
(* a transfer that has ended, halted or not. CURL:CANCEL ends a transfer   *)
(* in flight unless it finished first, when NEXT still collects its reply. *)
(* A transfer with no limit may never end, so the loop's finish is not     *)
(* fair.                                                                   *)
(* Bounds: two owners and three OPENs.                                     *)
EXTENDS Naturals

Owners == {"o1", "o2"}
Opens == 3
PrepareIgnoresHalt == FALSE  \* Check: PREPARE serves no pending halt

Pcs == {"out", "opening", "ready", "checked", "initing", "prepared",
        "receiving", "replied", "settling", "closing", "releasing",
        "ended"}

(* gen: the entry's generation, 0 when free. drawn: GENERATION, the last   *)
(* generation drawn. run: the entry's run state. handle: whether the entry *)
(* holds a CURL handle. xfer: that handle's transfer: none, idle (made,    *)
(* not started), flight, finished (ended in the loop, its end not yet      *)
(* taken), cancelled (CURL:CANCEL ended it in flight), taken (NEXT took    *)
(* its end). cut: a REQUEST-STOP came while the transfer was in flight.    *)
(* pc, mine, halt: each owner's step, its client's generation, and         *)
(* whether a halt is pending on it. gives: how often each generation's     *)
(* entry was given back.                                                   *)
VARIABLES gen, drawn, run, handle, xfer, cut, pc, mine, halt, gives
vars == <<gen, drawn, run, handle, xfer, cut, pc, mine, halt, gives>>

Init ==
    /\ gen = 0
    /\ drawn = 0
    /\ run = "running"
    /\ handle = FALSE
    /\ xfer = "none"
    /\ cut = FALSE
    /\ pc = [o \in Owners |-> "out"]
    /\ mine = [o \in Owners |-> 0]
    /\ halt = [o \in Owners |-> FALSE]
    /\ gives = [g \in 1..Opens |-> 0]

Go(o, s, t) ==
    /\ pc[o] = s
    /\ pc' = [pc EXCEPT ![o] = t]

(* RETIRE: HANDLE-TAKE, then the taken handle's cancel, drain and cleanup. *)
Retire ==
    /\ handle' = FALSE
    /\ xfer' = "none"

(* ---- An owner                                                           *)
(* CLAIM: a new generation, the entry running and holding no handle.       *)
Open(o) ==
    /\ Go(o, "out", "opening")
    /\ gen = 0
    /\ drawn < Opens
    /\ drawn' = drawn + 1
    /\ gen' = drawn + 1
    /\ mine' = [mine EXCEPT ![o] = drawn + 1]
    /\ run' = "running"
    /\ handle' = FALSE
    /\ xfer' = "none"
    /\ UNCHANGED <<cut, halt, gives>>

Filled(o) ==
    /\ Go(o, "opening", "ready")
    /\ UNCHANGED <<gen, drawn, run, handle, xfer, cut, mine, halt, gives>>

(* FILL-ENTRY threw: OPEN RELEASEs the entry.                              *)
Unfilled(o) ==
    /\ Go(o, "opening", "releasing")
    /\ UNCHANGED <<gen, drawn, run, handle, xfer, cut, mine, halt, gives>>

(* REJECT-STOPPED: a stopped entry throws E-TRANSFER, sending nothing.     *)
Ask(o) ==
    /\ pc[o] = "ready"
    /\ ~halt[o]
    /\ IF run = "stopped"
          THEN UNCHANGED vars
          ELSE /\ pc' = [pc EXCEPT ![o] = "checked"]
               /\ UNCHANGED <<gen, drawn, run, handle, xfer, cut, mine,
                              halt, gives>>

Close(o) ==
    /\ Go(o, "ready", "closing")
    /\ ~halt[o]
    /\ UNCHANGED <<gen, drawn, run, handle, xfer, cut, mine, halt, gives>>

(* A halt served at the owner's own PAUSE: its finally CLOSEs.             *)
Unwind(o) ==
    /\ Go(o, "ready", "closing")
    /\ halt[o]
    /\ UNCHANGED <<gen, drawn, run, handle, xfer, cut, mine, halt, gives>>

(* PREPARE: a pending halt is served first (0 TASK:HALT-UNWIND), unwinding *)
(* to the finally's CLOSE with the entry's handle left; else its RETIRE    *)
(* and STOP@.                                                              *)
Check(o) ==
    /\ pc[o] = "checked"
    /\ IF halt[o] /\ ~PrepareIgnoresHalt
          THEN /\ pc' = [pc EXCEPT ![o] = "closing"]
               /\ UNCHANGED <<handle, xfer>>
          ELSE /\ Retire
               /\ pc' = [pc EXCEPT ![o] = IF run = "stopped" THEN "settling"
                                                             ELSE "initing"]
    /\ UNCHANGED <<gen, drawn, run, cut, mine, halt, gives>>

(* CURL:INIT and HANDLE!, or INIT's failure.                               *)
Made(o) ==
    /\ pc[o] = "initing"
    /\ \/ /\ pc' = [pc EXCEPT ![o] = "prepared"]
          /\ handle' = TRUE
          /\ xfer' = "idle"
       \/ /\ pc' = [pc EXCEPT ![o] = "settling"]
          /\ UNCHANGED <<handle, xfer>>
    /\ UNCHANGED <<gen, drawn, run, cut, mine, halt, gives>>

(* A setting of PREPARE's or NAMED-EXCHANGE's threw: a CHECK, or HEADER+'s *)
(* E-OPERAND for a header line holding CR or LF.                           *)
Unset(o) ==
    /\ Go(o, "prepared", "settling")
    /\ UNCHANGED <<gen, drawn, run, handle, xfer, cut, mine, halt, gives>>

(* QUEUE: a stopped entry throws E-TRANSFER, else the transfer starts.     *)
Queue(o) ==
    /\ pc[o] = "prepared"
    /\ IF run = "stopped"
          THEN /\ pc' = [pc EXCEPT ![o] = "settling"]
               /\ UNCHANGED <<xfer, cut>>
          ELSE /\ pc' = [pc EXCEPT ![o] = "receiving"]
               /\ xfer' = "flight"
               /\ cut' = FALSE
    /\ UNCHANGED <<gen, drawn, run, handle, mine, halt, gives>>

(* CURL:NEXT: a pending halt first while the record is not done, which     *)
(* gives the transfer up and unwinds to the finally's CLOSE, the handle    *)
(* left in the entry: a transfer in flight, or a cancelled one whose       *)
(* cancel the loop has not yet run; else, halted or not, the end of a      *)
(* finished transfer, a reply or a failure CURL-FAULT throws, or a         *)
(* cancelled one's failure, which CURL-FAULT, finding the entry stopped,   *)
(* throws as E-TRANSFER. Chunks before the end move nothing.               *)
Take(o) ==
    /\ pc[o] = "receiving"
    /\ \/ /\ halt[o]
          /\ xfer \in {"flight", "cancelled"}
          /\ pc' = [pc EXCEPT ![o] = "closing"]
          /\ xfer' = "none"
       \/ /\ xfer = "finished"
          /\ \E t \in {"replied", "settling"} : pc' = [pc EXCEPT ![o] = t]
          /\ xfer' = "taken"
       \/ /\ xfer = "cancelled"
          /\ pc' = [pc EXCEPT ![o] = "settling"]
          /\ xfer' = "taken"
    /\ UNCHANGED <<gen, drawn, run, handle, cut, mine, halt, gives>>

(* A throw in TRANSFER's loop, its transfer still out (BUF:ENSURE's).      *)
Fault(o) ==
    /\ Go(o, "receiving", "settling")
    /\ ~halt[o]
    /\ UNCHANGED <<gen, drawn, run, handle, xfer, cut, mine, halt, gives>>

(* SETTLE's RETIRE, then a throw passes on; after a reply the call         *)
(* returns or TOOLS asks for its next page.                                *)
Settle(o) ==
    /\ pc[o] \in {"replied", "settling"}
    /\ Retire
    /\ \E t \in IF pc[o] = "replied" THEN {"ready", "checked"}
                                      ELSE {"ready"} :
           pc' = [pc EXCEPT ![o] = t]
    /\ UNCHANGED <<gen, drawn, run, cut, mine, halt, gives>>

(* CLOSE: LIVE, then RETIRE.                                               *)
Shut(o) ==
    /\ pc[o] = "closing"
    /\ gen = mine[o]
    /\ Retire
    /\ pc' = [pc EXCEPT ![o] = "releasing"]
    /\ UNCHANGED <<gen, drawn, run, cut, mine, halt, gives>>

(* RELEASE: the entry's buffers go, then under LOCK the entry is free. A   *)
(* halted owner then ends.                                                 *)
Release(o) ==
    /\ pc[o] = "releasing"
    /\ gen' = 0
    /\ gives' = [gives EXCEPT ![mine[o]] = @ + 1]
    /\ pc' = [pc EXCEPT ![o] = IF halt[o] THEN "ended" ELSE "out"]
    /\ UNCHANGED <<drawn, run, handle, xfer, cut, mine, halt>>

(* ---- Other tasks and the loop                                           *)
(* TASK:HALT of an owner holding a client.                                 *)
Halt(o) ==
    /\ pc[o] \notin {"out", "ended"}
    /\ ~halt[o]
    /\ halt' = [halt EXCEPT ![o] = TRUE]
    /\ UNCHANGED <<gen, drawn, run, handle, xfer, cut, pc, mine, gives>>

(* REQUEST-STOP of a client value: E-STATE unless the entry holds its      *)
(* generation; else the entry stopped and CANCEL-TRANSFER's CURL:CANCEL,   *)
(* which ends a transfer in flight and is E-STATE, ignored, for one not.   *)
Stop(g) ==
    /\ IF gen # g
          THEN UNCHANGED vars
          ELSE /\ run' = "stopped"
               /\ xfer' = IF xfer = "flight" THEN "cancelled" ELSE xfer
               /\ cut' = (cut \/ xfer = "flight")
               /\ UNCHANGED <<gen, drawn, handle, pc, mine, halt, gives>>

(* The transfer ends in the loop, with a reply or a failure.               *)
Finish ==
    /\ xfer = "flight"
    /\ xfer' = "finished"
    /\ UNCHANGED <<gen, drawn, run, handle, cut, pc, mine, halt, gives>>

Run(o) ==
    \/ Filled(o) \/ Unfilled(o) \/ Unwind(o) \/ Check(o) \/ Made(o)
    \/ Unset(o) \/ Queue(o) \/ Take(o) \/ Fault(o) \/ Settle(o)
    \/ Shut(o) \/ Release(o)

Next ==
    \/ Finish
    \/ \E g \in 1..drawn : Stop(g)
    \/ \E o \in Owners : Run(o) \/ Open(o) \/ Ask(o) \/ Close(o) \/ Halt(o)

(* An owner's code runs on once begun; when it opens, asks or closes is    *)
(* its own. Halts, stops and the loop's finish are not fair.               *)
Spec == Init /\ [][Next]_vars /\ \A o \in Owners : WF_vars(Run(o))

TypeOK ==
    /\ gen \in 0..Opens
    /\ drawn \in 0..Opens
    /\ run \in {"running", "stopped"}
    /\ handle \in BOOLEAN
    /\ xfer \in {"none", "idle", "flight", "finished", "cancelled", "taken"}
    /\ cut \in BOOLEAN
    /\ pc \in [Owners -> Pcs]
    /\ mine \in [Owners -> 0..Opens]
    /\ halt \in [Owners -> BOOLEAN]
    /\ gives \in [1..Opens -> 0..2]

(* A stopped entry is never used: no transfer starts on it, and no reply   *)
(* of a transfer still in flight when the stop came is taken.              *)
Unused ==
    [][/\ xfer # "flight" /\ xfer' = "flight" => run = "running"
       /\ xfer = "finished" /\ xfer' = "taken" => ~cut]_vars

(* An entry is given back at most once per OPEN, holding no handle, and a  *)
(* free entry holds none.                                                  *)
GivenOnce ==
    /\ \A g \in 1..Opens : gives[g] <= 1
    /\ gen = 0 => ~handle

(* An owner that closes, or is halted, gives its entry back.               *)
GivenBack == \A o \in Owners :
    (pc[o] = "closing" \/ halt[o]) ~> pc[o] \in {"out", "ended"}
=============================================================================
