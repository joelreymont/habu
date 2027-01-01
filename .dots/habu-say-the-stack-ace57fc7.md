---
title: Say the stack size a task asked for
status: open
priority: 4
issue-type: task
created-at: "2027-01-01T17:50:04.732993+01:00"
---

Problem: when a task's stack cannot be made, OS-TASK:ALLOC-GUARDED's refusal (used at src/lib/task.f:1296) names the whole span with its guards, not the size the program asked for. Acceptance: the message names the size asked for. Depends: none. Claim: unassigned.
