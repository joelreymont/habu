---
title: Wait on a parked task off Linux in task-test
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T15:48:34.728075+01:00"
---

Problem: src/lib/task-test.f TASK-PARKS has no reader of the call a thread is blocked in off Linux, so on macOS and Windows it sleeps STOP-PARK-MS and the task is only likely parked when its case goes on; a slow host passes the case without the park it claims to test (test/AGENTS.md: wait on a condition, never sleep). Acceptance: TASK-PARKS waits until the thread is blocked on macOS and Windows as it does on Linux, shown on a macOS and a Windows host; the grace is gone. Depends: a macOS and a Windows host to run task-test. Claim: unassigned.
