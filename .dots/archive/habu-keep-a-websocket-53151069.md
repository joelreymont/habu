---
title: Keep a WebSocket queue as long as what waits
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T08:03:37.926328+01:00"
closed-at: "2027-01-01T08:10:06.121311+01:00"
---

Problem: src/lib/net/ws.f ROOM makes a full queue's next block twice the old one's length, though it copies only the waiting bytes, so a queue that never empties holds a block that follows all the bytes passed through it: after 360 MB it was 409,632,768 bytes for 34,635,213 waiting. Acceptance: src/lib/net/ws-test.f FLOW-CASE, where a hundred times the waiting bytes pass through a queue that never empties and its block stays within four times what waits. Depends: none. Claim: unassigned.
