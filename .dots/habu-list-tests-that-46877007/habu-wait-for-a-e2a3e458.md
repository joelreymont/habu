---
title: Wait for a task parked in a futex or poll in tests
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:42:13.443144+01:00"
---

Problem: src/lib/test/wait.f can only wait for a thread blocked in epoll_wait (FOR-EPOLL), so tests that need a task parked elsewhere sleep a guess instead: model-test's 800 ms WAKE-MS before a cancel or stop (RESTS-CANCELLED, STOP-REST fail if the task has not parked by then), task-test's STOP-PARK-MS (a TASK:WAIT parks in a futex), tcp4-test's FILL-MS (a writer blocked in poll). Acceptance: those sleeps are replaced by waits for the parked state, and no test sleeps to let a task reach a wait. Depends: none. Claim: unassigned.
