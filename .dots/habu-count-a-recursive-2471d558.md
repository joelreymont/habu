---
title: "Charge a parameter's run by the quotation passed"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T12:27:56.444448+01:00"
---

Problem: a word that runs its parameter is charged a throw whatever its caller passes. `: PAPPLY ( R [ R -- S ] -- S ) execute ;  : W3 ( n -- n ) [: 1+ ;] PAPPLY ;  : C3 ( -- n ) 3 ['] W3 catch drop ;  C3 .` never throws, yet C3 is rejected E-STALE-READ on the installed engine and the 4dd stack: W3 is charged PAPPLY's run of its input although the quotation it passes throws nothing. A RECURSE inside the passed literal (`: W2 ( n -- n ) dup 0 > if 1- [: RECURSE ;] PAPPLY 1+ then ;`) is the same case. Acceptance: both programs load and print 4 and 3; counterparts whose passed quotation throws stay rejected E-STALE-READ; catch-stale and checker-soundness pass. Depends: none. Claim: unassigned.
