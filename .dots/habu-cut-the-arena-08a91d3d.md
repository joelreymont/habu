---
title: Cut the arena upkeep in each SPARQL compile
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:26:11.355782+01:00"
---

Problem: a profile of 200 compiles of Tender's similar-lots query (one parse, each compile in the parse's arena) puts about 11.5% of samples in arena upkeep (CLEAR-SPANS, SPAN:FILL, HEAD, SPAN:AT, BUMP, munmap), reached from ARENA:MARK and ARENA:CHOP (src/lib/arena.f), which empty every class list, with an munmap on every compile. Cause unknown. Joel 2026-11-30: "you must be relentless in making this engine simple and efficient". Acceptance: the cause is named; a compile's arena work is only what its own allocations need, shown by the same profile; every emit-test compile's SQL unchanged; no heavy family's peak rises. Depends: none. Claim: unassigned.
