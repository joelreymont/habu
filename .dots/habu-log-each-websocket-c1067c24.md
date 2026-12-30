---
title: Log each WebSocket that WS loses under 1006
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T07:56:49.502079+01:00"
blocks:
  - habu-keep-a-websocket-3b0e8091
---

Problem: src/lib/log.f:2-4 has the library that sees a failure caused outside the program log it once, but src/lib/net/ws.f logs none of its 1006 losses besides the stall the WS-queue lanes add: a hang-up without a close (:1047-1051), a failed read or write (:1064, :1229), an unanswered ping, an unanswered close. Acceptance: each such loss writes one warn line, tag ws, naming the socket and its cause; STOP's goodbyes write none. Depends: habu-keep-a-websocket-3b0e8091. Claim: unassigned.
