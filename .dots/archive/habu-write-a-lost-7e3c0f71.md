---
title: "Write a lost session's warn line after the send gate"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T17:23:29.182436+01:00"
closed-at: "2026-12-22T17:37:37.744528+01:00"
---

Problem: src/lib/db.f PUT-OUT calls LOSE under OUTGOING's send gate and LOSE writes LOSS-LINE to stderr before the gate is released, so a halted task queued for the gate waits for another task's stderr write with no bound (halt RCA 2026-12-22: 100-400 ms journal stalls in db-serve-kill cases 118/125). Acceptance: the line is written after the gate is released, once; a test with a stderr nobody reads fails before and passes after; review passes. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-lossline.
