---
title: Pass PG rows, not row indices, to slot accessors
status: closed
priority: 2
issue-type: task
created-at: "2026-12-04T14:50:04.906007+01:00"
closed-at: "2026-12-07T02:27:08.208244+01:00"
---

Problem: every PG slot accessor re-checks a row a validated handle already gave (src/lib/pg.f:333-544), against AGENTS.md's no runtime checks. Acceptance: accessors take the row CONN-SLOT answered; no accessor checks a row twice; pg tests pass. Depends: Grow PG's registry and readers without a configured count. Claim: unassigned.
