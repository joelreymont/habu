---
title: Keep below a literal by the input it is handed
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T12:52:10.727564+01:00"
---

Problem: a literal or ticked word that runs an input naming its own tail keeps no cell below that tail, whatever quotation it is handed, because its edge is fixed where it closes: `variable BUF  : APPLY ( R [ R -- R ] -- R ) execute ;  : M ( -- n ) [: ;] [: ;] swap [: APPLY ;] execute {: q :} 5 [: drop q execute BUF ;] catch drop @ ;  M .` prints 0 on master and is rejected E-STALE-READ once the 4dd stack's soundness fix lands, although the run replaces nothing. Acceptance: M loads and prints 0; `: M2 [: ;] swap [: APPLY ;] execute {: q :} 5 [: drop q execute BUF ;] catch drop @ ;  : MAIN ( -- n ) [: drop [: BUF @ 0= if 5 throw then ;] ;] M2 ;  MAIN .`, whose handed quotation replaces the cell, stays rejected E-STALE-READ; catch-stale and checker-soundness pass. Depends: none. Claim: unassigned.
