---
title: "Make a connection's reset mark a state of its exchange"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T07:28:38.960624+01:00"
---

Problem: src/lib/pg.f WAIT-FAILED (:1647-1650 at nyytokmv 39c60b8c) picks a failed wait's outcome by its code, and its third outcome sets the dirty mark (LEAVE-OPEN :1639), tested at :3347, :3364 and the pool's MARKED? (pg-pool.f:406): a flag outside the EXCHANGE machine (:482) and spec/Pg.tla (rv-pgend-report.md F9, maki tim/.out/lane, 2026-12-12). Acceptance: the mark is a named state of EXCHANGE with its transitions, the spec models it, and every reader asks the machine. Depends: nyytokmv landing. Claim: unassigned.
