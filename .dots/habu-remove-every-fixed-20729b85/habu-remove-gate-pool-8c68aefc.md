---
title: "Remove gate-pool's name and chunk caps"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T20:27:22.066702+01:00"
closed-at: "2027-01-02T10:51:24.023312+01:00"
---

Problem: test/gate-pool.f:124-125 GT-POOL-CHUNK-CAP $1000 and GT-POOL-NAME-CAP 64 size fixed buffers (GT-POOL-NAME-BUF :135, the child text's chunk slot :234) that the census missed (found by the runner cap lane, 2026-12-22; Joel 2026-12-22: "look for other caps and remove them if we don't need them"); GT-POOL-TAIL-CAP 32768 (:131) keeps a failure's output tail, a cut for a readable report. Acceptance: the name and chunk buffers hold what they are given, or each one shown to be a fact gets that fact in its comment; the tail's cut is stated in its comment; the pool's suite passes. Depends: habu-remove-the-test-769a427f. Claim: unassigned.
