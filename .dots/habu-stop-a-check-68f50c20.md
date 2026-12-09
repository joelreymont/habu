---
title: Stop a check whose skipped word moves the reader
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T13:55:27.819829+01:00"
---

Problem: hb --check reads on after a step it does not run, taking the text that follows as what the load reads. It is not: the skipped step may store into the reader's state (INP-CELL, INE-CELL, INB-CELL, SOURCE-CELL, a saved outer reader), remap memory, parse a token, or exit; an own word that runs after it may read a file the skipped word did not write. Each makes --check pass a program --load rejects (reproducers r1, r2, r4 in /tmp/jerry-inpd), or reject one it accepts (r6). Acceptance: before any rejection, a step the check does not run ends the check (E-CHECK-STOPPED, status 1, at that step's token) unless nothing of the program's text is left to read after it; after a rejection the check reads on as now to list further rejections; r1, r2, r4, r6 are cases in test/check-run-test.f; check-run.f's header and docs/architecture.md, docs/forth.md and docs/forth-card.md say so. Depends: none. Claim: unassigned.
