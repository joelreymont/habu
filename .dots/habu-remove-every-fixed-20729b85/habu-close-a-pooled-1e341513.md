---
title: "Close a pooled task's AIO descriptors when it ends"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-04T14:50:04.801605+01:00"
closed-at: "2026-12-04T20:36:20.255955+01:00"
---

Problem: a pooled TCB keeps its AIO queue's two descriptors for the process's life (src/lib/task.f:1505-1508, :1884-1886), so a process that ran many tasks holds descriptors no task uses. Acceptance: a task's AIO queue descriptors are closed when the task ends (or its TCB is reused without them), shown by a test counting open descriptors before and after 100 tasks that waited on AIO. Depends: none. Claim: unassigned.
