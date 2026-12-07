---
title: Answer no 500 on an idle HTTP connection
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:59:38.020516+01:00"
---

Problem: SERVE-ONE (src/lib/net/http.f) makes the next request's buffers (SLOT-RESET, src/lib/net/http-arena.f) before any byte of that request arrives, so an allocation that fails there sends a 500 on an idle kept connection, which a client can take for the answer to a request it has yet to send. And after a 500 for want of memory, LINGER's first wait allocates the task's wait storage if the task has never waited: it throws, the connection closes without the drain, and a peer still sending can lose the 500. Both read from the code, not reproduced. Acceptance: a failed allocation with no byte of a request received closes the connection with no answer and one fault line; a 500 sent for want of memory is lingered on whether or not the task waited before; http-test.f's starved-read case covers both. Depends: none. Claim: unassigned.
