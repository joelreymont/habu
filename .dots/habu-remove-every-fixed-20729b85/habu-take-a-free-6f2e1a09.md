---
title: Take a free task record without walking held ones
status: closed
priority: 2
issue-type: task
created-at: "2026-12-04T19:31:43.627435+01:00"
closed-at: "2026-12-06T23:21:51.127668+01:00"
---

Problem: src/lib/task.f TCB-TAKE walks the TCB pool from its head and tries each record's claim, so with n tasks live every TASK-NEW passes all n held records first: starting n tasks costs about n^2 claims, as GENIO's CLAIM-ROW did before its claim hint (one task per HTTP connection makes n the connection count). Acceptance: starting a task costs the same with 1 and with 10,000 tasks live, measured; the TCBs are entries of a pool (src/lib/pool.f), as GENIO's devices and the task exit entries (src/lib/task.f RUN-ENTRIES) are, not a third copy. Depends: none. Claim: unassigned.
