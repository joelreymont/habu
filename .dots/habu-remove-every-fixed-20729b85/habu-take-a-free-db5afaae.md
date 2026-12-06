---
title: Take a free semaphore without walking chunks
status: closed
priority: 2
issue-type: task
created-at: "2026-12-04T20:59:19.602382+01:00"
closed-at: "2026-12-06T20:53:14.727964+01:00"
---

Problem: src/lib/task.f's semaphore pool (:312-410, NEW-SEMAPHORE) walks its chunk chain to check an address and scans used cells for a free one, an eighth copy of the row pool. Acceptance: TASK:NEW-SEMAPHORE and TASK:FREE-SEMAPHORE take and give back ROWS rows; the chunk chain, SEM-CHUNK-CLAIM and SEM-POOL-SLOT are gone; task-test passes. Depends: none. Claim: unassigned.
