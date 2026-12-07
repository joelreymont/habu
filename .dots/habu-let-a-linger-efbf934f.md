---
title: Let a linger after a 500 make nothing
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:42:21.945450+01:00"
---

Problem: after AIO:RESERVE (dot habu-answer-no-500-6e7dd431), a connection's linger after a 500 for want of memory can still allocate in two cases: a record from the process-wide RECS pool that needs a new chunk (src/lib/aio.f:966), and a deadline heap a handler left full, which H-ROOM grows (:436); so a peer still sending can lose the answer. Acceptance: the linger's wait claims nothing that can fail for want of memory, whatever the handler did, shown by the starved case in src/lib/net/http-test.f with a full deadline heap and an exhausted record pool. Depends: habu-answer-no-500-6e7dd431. Claim: unassigned.
