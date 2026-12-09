---------------------------- MODULE PgCancelSafety ----------------------------
\* PgCancel's safety run: View maps each variable written before it is read
\* to its initial value outside the places whose steps read it, so states
\* that differ only there are one state. TLC checks invariants alone with it
\* (PgCancelSafety.cfg); Finished is checked through PgCancel.cfg, with no view.
EXTENDS PgCancel

View ==
    <<cell, at, fin, made, est, gen, hold, flight, hint, opc, conn, sent,
      IF opc = "clearCas" THEN oread ELSE Bits(Empty),
      IF opc = "drop" THEN ogot ELSE Empty,
      IF opc = "hintHold" THEN ocell ELSE Empty,
      IF opc = "hintPost" THEN oname ELSE 0,
      dpc, calls,
      [d \in Dispatchers |->
          IF dpc[d] \in {"named", "takeRead", "takeCas", "holdStore",
                         "check", "park"}
          THEN dk[d] ELSE 1],
      [d \in Dispatchers |->
          IF dpc[d] = "takeCas" THEN dread[d] ELSE Bits(Empty)],
      [d \in Dispatchers |->
          IF dpc[d] \in Holding \cup {"giveCas", "giveFinish"}
          THEN dheld[d] ELSE Empty]>>
================================================================================
