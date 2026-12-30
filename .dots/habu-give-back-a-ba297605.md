---
title: "Give back a WebSocket queue's mapping once it is written out"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T07:56:49.490268+01:00"
blocks:
  - habu-keep-a-websocket-3b0e8091
---

Problem: src/lib/net/ws.f ROOM (:447-455) grows a slot's queue mapping and only CLEAR-SLOT (:701) gives it back, so a socket that once queued a long frame holds that mapping for its life; once QUEUE-MAX is gone a backed socket can grow it past 4 MiB. Acceptance: a socket whose queue is written out holds no more than its first mapping (TX-CAP); a send that fits it costs no added syscall. Depends: habu-keep-a-websocket-3b0e8091. Claim: unassigned.
