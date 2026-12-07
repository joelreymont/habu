---
title: "Test a locals capture of an open layout beside a wide one"
status: open
priority: 3
issue-type: task
created-at: "2026-11-10T18:01:19.833528+02:00"
---

Problem: no test holds the rejection of a locals capture that takes an open layout beside a wide one. With `STRUCTURE rvbox<a> FIELD v a ;STRUCTURE` and `STRUCTURE pr2 FIELD x n FIELD y n ;STRUCTURE`, `: X ( rvbox<a> pr2 a -- n ) {: x y z :} 0 ;` is E-MISMATCH at `:}`, which takes `b` where the stack holds `rvbox<a>`, as `: X ( rvbox<a> -- n ) {: x :} 0 ;` is. The wide layout sends the capture down another path, which can lose the reason without a test failing. The nearest test is OPEN-WIDTH-LOCALS (test/checker-soundness-suite.f:616).

Acceptance: test/diag-position-test.f holds both programs: the same code, token, expected and found.

Depends: none. Claim: unassigned.
