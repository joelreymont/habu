---
title: "Drop the task chain's cell no crash handler reads"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T05:58:10.824148+01:00"
---

Problem: TASK-CHAIN-PUBLISH (src/lib/task.f:1072-1075) stores the chain's head at TASK-CHAIN-CELL (src/habu/layout.f:953, data-claims.f:109) for the crash handler, but no handler reads it: src/arch/x86-64/fault.f:135-190 reads each base from the faulting thread's DATA; the comments task.f:1069-1071 and :1099-1101 say otherwise. Acceptance: no TASK-CHAIN-CELL, and task.f's comments say what the handlers read. Depends: none. Claim: unassigned.
