---
title: Keep a WebSocket open while its peer reads
status: closed
priority: 2
issue-type: task
created-at: "2026-12-30T05:58:10.757752+01:00"
closed-at: "2026-12-30T17:14:11.586651+01:00"
---

Problem: src/lib/net/ws.f OVERFLOW? (:494-497) loses a socket under 1006 once QUEUE-MAX (:191, 4 MiB) unwritten bytes are queued, and a frame is never refused for its size, so a frame longer than QUEUE-MAX costs the next send its socket though the peer reads (bob, Ondo; Ondo keeps its own copy of 4194304). Acceptance: a socket whose peer reads stays open whatever its frames' sizes; a peer that stops reading is still dropped and logged; no sender needs the queue's size. Depends: none. Claim: agent=jerry-worker workspace=.jj-ws.noindex/jb-wshold (design /tmp/jerry-bugs/design-wsqueue-out.md).
