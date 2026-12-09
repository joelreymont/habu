---
title: "Walk a sub-SELECT chain's nodes linearly"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T21:39:46.729676+01:00"
---

Problem: in a chain of n nested folding sub-SELECTs (2 triples and a FILTER per level), NODE-PARTS calls outside the reads scan grow with the square of n on master and on uwrymopq: 284, 952, 3440, 13024 for n = 4, 8, 16, 32 (rw2b-report, zen-load). The callers that make them are not known. Acceptance: NODE-PARTS calls in that chain linear in n; statements identical; no whole-call peak up more than one 64 KiB chunk; no accepted limit down. Depends: none. Claim: unassigned.
