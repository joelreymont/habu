---
title: Settle a two-cell value under a non-pointer top
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T03:08:06.323209+01:00"
---

Problem: a memory step rejected or failed over a two-cell value whose top cell is not a pointer leaves a wrong inferred effect: SPLICE-SHAPE (src/core/checker.f) counts the step's fresh pointee variable as one cell, so SPLICE-POP cannot take the wider value apart. With `STRUCTURE two FIELD x n FIELD y n ;STRUCTURE`, `: S ( two -- ) 5 ! ;` infers `A two -- B`, and a stale `two` under `5 !` after an earlier rejection infers `two -- stale<two> n`; the store takes both cells either way. Acceptance: each infers that the store takes its inputs, both cells of the record included; a test holds each. Depends: 343252f0. Claim: unassigned.
