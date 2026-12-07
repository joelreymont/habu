---
title: "Keep a passed-through cell's type after a failure"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T23:43:47.911944+01:00"
---

Problem: after a call, `execute` or `catch` whose inputs do not fit, the inferred line gives its outputs the callee's own type variables, since the failed match took back every bind, the good ones too. With PV a TYPED-VARIABLE of str, `PV true [: over drop 1 + ;] execute` infers `-- a n`, where the cell it passes through is still `^str`; `catch` there infers `-- a n n`. Cause: JUDGED-ROW (src/core/checker.f) splices the output terms as they stand. Acceptance: each input cell that fits on its own types the variables it alone binds, so both lines show `^str`; the rejection's own text, expected, found and help, is unchanged; a generic named word's failed call does the same; each is a whole inferred line asserted beside the PDC cases in test/program-diagnostics-test.f. Depends: none. Claim: unassigned.
