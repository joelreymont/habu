---
title: task-test NEW-WAIT only forwards to POLL
status: closed
priority: 2
issue-type: task
created-at: "2026-11-13T20:51:23.723850+01:00"
closed-at: "2026-12-08T10:02:42.673722+01:00"
close-reason: no one shown to meet it
---

Problem: src/lib/task-test.f:2567 NEW-WAIT only calls TEST-WAIT:POLL. Acceptance: its callers call TEST-WAIT:POLL and it is deleted; the tasking-threads suite passes. Depends: none. Claim: unassigned.
