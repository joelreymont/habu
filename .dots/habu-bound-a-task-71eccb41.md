---
title: "Bound a task's park to one wake hint"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T03:37:38.513329+01:00"
---

Problem: src/lib/task.f TASK-WAKE posts the target's park semaphore on every TASK:WAKE or TASK:HALT (TASK-WAKE ~436-443, HALT ~1448) with no bound; a task woken while it waits on its queue or in AIO keeps every hint until PARK-DRAIN (~1332). Past SEM_VALUE_MAX the post fails and the waker's process ends (SEM-SIGNAL ends the process since change lvsnrtzy). Main's park is also made inside TASK:WAKE (MAIN-PARK-INIT), where a resource failure on macOS or Windows ends a waker's process. Acceptance: a park holds at most one hint (WAKE posts only when it moves a pending cell from 0 to 1; the waiter clears the cell before it re-checks its state, as WAKE's hint contract allows); WAKE never makes main's park (main makes it in PARK-SELF, and a WAKE before it exists records the hint); a TLA+ spec in spec/ models the park and TLC checks it; a test shows repeated wakes with no wait leave one post. Depends: change lvsnrtzy (broken task primitives end the process) on master. Claim: unassigned.
