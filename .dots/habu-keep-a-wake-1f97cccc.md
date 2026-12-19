---
title: Keep a wake posted before a task has its queue
status: open
priority: 2
issue-type: task
created-at: "2026-12-19T22:59:21.772723+01:00"
---

Problem: src/lib/task.f's TASK:QUEUE-WAKE says it ends the named task's wait on its queue, or its next, but a task makes its queue only at its first TASK:QUEUE, and QUEUE-POST returns without posting when the TCB's queue cell is still 0, so a wake posted before that is dropped and the task's next wait does not end. Evidence (code reading): QUEUE-WAKE reads TCB.QUEUE and calls QUEUE-POST, whose first line exits on 0; QUEUE stores a new queue only when the calling task asks for it. Consistent with it: src/lib/aio-test.f's CASE-WAKE-ENDS hung on Windows when TEST-WAIT:WAIT-BLOCKED was made to answer at once, so the wake could land before WAKE-WORK's first wait. Acceptance: a wake posted to a running task that has no queue yet ends its next wait on its queue, on Linux and Windows, or QUEUE-WAKE's contract says it is dropped and every caller is shown not to rely on it. Depends: none. Claim: unassigned.
