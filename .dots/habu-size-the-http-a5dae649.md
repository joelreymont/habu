---
title: Size the HTTP worker pool from MAX-WORKERS
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T00:43:50.276757+01:00"
---

Problem: src/lib/net/http.f:117-124 declares WORKER-0..7 and :137-144 fills WORKER-TCB rows 0-7 by hand, while MAX-WORKERS (src/lib/net/http-arena.f:42) sizes WORKER-TCB, TAKEN-ARG and TAKEN-RUN: with MAX-WORKERS 16, rows 8-15 are null and the server faults (E-MEMORY-FAULT at 0x50 in atomic@; reproduced by starting Zen's test/support/model-peer.f on such a tree). Acceptance: MAX-WORKERS alone sets how many workers start and serve; no hand-written per-worker lines. Depends: none. Claim: unassigned.
