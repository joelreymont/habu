---
title: Race task wakes without spinning peers
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:31:44.821501+01:00"
---

Problem: src/lib/task-test.f TASK-TEST-WAKE-RACE runs 20,000 rounds beside three peer tasks that loop without blocking, so on a busy machine the suite tasking-threads took 1,376 s of wall and 176 s of CPU against the five-minute limit. Acceptance: the case still throws where WAKE or HALT meets a released task, seen by breaking that order in task.f, and its time does not grow with the machine's load beyond its share of CPU. Depends: none.
