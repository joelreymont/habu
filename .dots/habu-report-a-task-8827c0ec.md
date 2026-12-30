---
title: "Report a task's data-stack underflow as on the main thread"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T05:58:10.836829+01:00"
blocks:
  - habu-end-a-task-0286a241
---

Problem: a data-stack access below its base throws -9851 on the main thread but takes the stack-bounds case in a task or a stripped program, since FLOORREC-CELL is zero there (src/habu/layout.f:849-856; design-overflow-out.md section 8). Acceptance: the same code on every thread. Depends: habu-end-a-task-0286a241. Claim: unassigned.
