---
title: Say that a quotation may never return
status: open
priority: 2
issue-type: task
created-at: "2026-11-25T20:46:50.566573+01:00"
---

Problem: the check takes a quotation as returning when its body ends on a call that may never return, so the check and the load disagree. After

    : GEN ( -- ) s" : MADE ( n -- n ) ;" evaluate-closed ;
    GEN
    : LATE ( -- ) 0 MADE drop s" x" 1 die ;
    : RUN2 ( R [ R -- S ] -- S ) execute ;

where --verify-only leaves LATE's body to the load:

- `: Q ( -- n ) [: LATE ;] execute 5 ;` is E-DEAD-CODE at `5` in the load; --verify-only says nothing of it.
- `: Q2 ( -- n ) [: LATE ;] execute ;` loads; --verify-only is E-MISMATCH at `execute`.
- `: Q3 ( -- n ) [: LATE ;] RUN2 1 ;` is E-DEAD-CODE in the load; --verify-only says nothing of it.
- `: Q4 ( -- n ) [: LATE ;] RUN2 ;` loads; --verify-only rejects it.
- `: Q5 ( -- n ) [: LATE ;] catch drop 1 ;` is E-DEAD-CODE at `drop` in the load; --verify-only says nothing of it.

Cause: src/core/checker.f:24446, `PATH-DEAD? XSET @ 0= and {: noret:bool :}`, knows only a body that never returns and one that does.

Acceptance: a quotation carries a may-never-return fact that `execute`, `catch` and a `[ R -- S ]` callee read. The check passes Q2 and Q4, and answers W-CHECK-DEFERRED at the code after the run in Q, Q3 and Q5. Diag-position cases hold them.

Depends: none. Claim: unassigned.
