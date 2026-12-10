---
title: Answer whether a call bound a variable in constant time
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:23:52.397337+01:00"
---

Problem: CALL-VAR? (src/core/checker.f) scans the trail from CALL-MARK for the variable's bind entry on every pair of a call's unification (from U-TYPE, U-VAR-TYPE, ROLE-VAR!, GROUP-PAIR?), so a call costs its pairs times its trail: in `: W ( a -- [ a a -- ] ) drop [: 2drop ;] ;  : PICK2 ( a a -- a ) drop ;  : Z ( -- ) [: ;] W W W W W W W W W W W W W W dup PICK2 drop ;` it holds 87% of the check, which takes 1.26 s. Acceptance: CALL-VAR? costs the same whatever the trail's height; that program checks in a fraction of the time; every answer unchanged. Depends: none. Claim: unassigned.
