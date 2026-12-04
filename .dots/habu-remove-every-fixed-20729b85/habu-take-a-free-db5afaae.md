---
title: Take a free semaphore without walking chunks
status: open
priority: 2
issue-type: task
blocks:
  - habu-close-only-the-b8ed2ba8
created-at: "2026-12-04T20:59:19.602382+01:00"
---

Problem: src/lib/task.f's semaphore pool (:312-410, NEW-SEMAPHORE) walks its chunk chain to check an address and scans used cells for a free one, an eighth copy of the row pool. Acceptance: TASK:NEW-SEMAPHORE and TASK:FREE-SEMAPHORE take and give back ROWS rows; the chunk chain, SEM-CHUNK-CLAIM and SEM-POOL-SLOT are gone; task-test passes. Depends: Close only the GENIO open a handle names. Claim: unassigned.
