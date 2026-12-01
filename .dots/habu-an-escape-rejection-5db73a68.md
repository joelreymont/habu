---
title: An escape rejection names the local it reads
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T21:48:29.322999+01:00"
---

Problem: E-LOCAL-ESCAPE prints the caller's declared and inferred effects, which read the same and say nothing of the escape, and does not name the local the quotation reads: `TYPED-VARIABLE HELD [ -- ]  : STASH ( [ -- ] -- ) HELD ! ;  : T ( n -- ) {: x:n :} [: x drop ;] STASH ;` gives `= declared: n --` / `= inferred: n --` and the help line only. Acceptance: the rejection prints no effect notes and a note naming the local the quotation reads, covered in test/diag-position-test.f TEST-LOCAL-ESCAPE-ROWS. Depends: none.
