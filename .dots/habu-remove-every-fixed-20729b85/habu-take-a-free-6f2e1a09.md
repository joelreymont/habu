---
title: Take a free task record without walking held ones
status: open
priority: 2
issue-type: task
blocks:
  - habu-close-only-the-b8ed2ba8
created-at: "2026-12-04T19:31:43.627435+01:00"
---

Problem: src/lib/task.f TCB-TAKE walks the TCB pool from its head and tries each record's claim, so with n tasks live every TASK-NEW passes all n held records first: starting n tasks costs about n^2 claims, as GENIO's CLAIM-ROW did before its claim hint (one task per HTTP connection makes n the connection count). Acceptance: starting a task costs the same with 1 and with 10,000 tasks live, measured; the pool uses the same row mechanism as GENIO and the task exit rows (dot 212f7060), not a third copy. Depends: Close only the GENIO open a handle names. Claim: unassigned.
