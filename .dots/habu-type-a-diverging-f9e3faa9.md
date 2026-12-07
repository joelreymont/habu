---
title: Type a diverging quotation by its declared input
status: open
priority: 2
issue-type: task
created-at: "2026-11-06T20:17:10.715075+02:00"
---

Problem: a quotation whose body never returns is typed by its last callee's declared result or by what its dead path left, so it is rejected where any quotation would do. `: STUCK ( -- n ) 5 throw ; : TAKES ( [ -- ] -- ) drop ; : GO ( -- ) [: STUCK ;] TAKES ;` is E-MISMATCH at TAKES (takes `[ -- ]`, found `[ -- n ]`), while a colon word with that body may declare `( -- )`. `: MKQ [: 1 >r 5 throw ;] ; : USE ( -- ) MKQ drop ;` gives W-EFFECT-NOT-RECORDED for MKQ, then E-UNDEFINED at MKQ in USE: src/core/checker.f QUOT-RSEAL (:23434) skips a body that never returns (CHECK-RETURNS? :23427), which keeps the dead path's return row. Acceptance: a quotation whose body ends in a call that never returns (`die`, `throw`, an FSM call into a state that throws) puts no constraint on its output rows and takes the quotation type its use expects; GO, MKQ and USE load; a token after the call inside the quotation is still E-DEAD-CODE; a quotation that pushes a return cell and does return is still rejected; docs/forth.md "A word that never returns ends its branch" (:2249) says it covers quotations; test/checker-soundness-suite.f holds the admitted and the rejected cases. Depends: none. Claim: unassigned.
