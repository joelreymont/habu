---
title: Join the cells two quotations leave intact
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:27:32.260786+01:00"
---

Problem: where two paths meet, QUOT-PAIR (src/core/checker.f) joins the two quotations' facts but not the cells each leaves intact when it throws, so a `catch` of the joined quotation trusts one path's. With one arm's quotation overwriting a cell before it throws, the cell read after the `catch` prints the overwritten value, 8, though the word loads; which arm comes first decides it. A loop's back edge does the same. Acceptance: after a join a cell is intact only where both sides leave it so, and at a back edge where the start's does; both programs are rejected as a stale read, whichever arm comes first, and are cases in test/catch-stale-suite.f. Depends: none. Claim: unassigned.
