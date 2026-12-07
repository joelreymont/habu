---
title: "Specify a task's halt and context bind in TLA+"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:15:47.269603+01:00"
---

Problem: src/lib/task.f's HALT request (HALT reads the state, posts, then stores HALT-REQ; HALTED?, KILL and WAKE read it) and CONTEXT-BIND (reads ENTRY-REGION before its CAS to BUSY) coordinate threads, and spec/ has no spec of either; a CAS split into a load and a store cannot be caught by a test, since only a run's first HALT reads RUNNING and nothing between the load and the store blocks or wakes. Acceptance: spec/ holds a spec of the halt request and of CONTEXT-BIND and CONTEXT-UNBIND that TLC checks, failing on the split CAS and on the read-before-CAS orders TASK-TEST-HALT-RACE and TASK-TEST-BIND-PAIR catch. Depends: none.
