---
title: "Keep an ended WebSocket's close status"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T08:03:37.936702+01:00"
closed-at: "2027-01-01T08:13:11.310321+01:00"
---

Problem: src/lib/net/ws.f LOST stores 1006 whatever the phase, so a socket its peer closed under 1000 reports 1006 once its last frames cannot be written; the connection's close code is the one in the first close frame received (RFC 6455 section 7.1.5). Acceptance: src/lib/net/ws-test.f CLOSE-RESET-CASE, where a peer closes under 1000 and resets before the answer is written and the handler is told 1000. Depends: none. Claim: unassigned.
