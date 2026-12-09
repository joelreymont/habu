---
title: "Count a recursive literal's throws as its word's"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T12:27:56.444448+01:00"
---

Problem: /tmp/jerry-4ddm/r1.f, : W2 ( n -- n ) dup 0 > if 1- [: RECURSE ;] PAPPLY 1+ then ; with PAPPLY ( R [ R -- S ] -- S ) execute, never throws, yet C2's 3 ['] W2 catch drop is rejected E-STALE-READ (installed engine and the 4dd stack alike): the RECURSE inside a literal passed to a row callee is charged a throw edge its word does not have. Acceptance: r1 loads and prints 3; a counterpart whose W2 throws stays rejected E-STALE-READ; catch-stale and checker-soundness pass. Depends: none. Claim: unassigned.
