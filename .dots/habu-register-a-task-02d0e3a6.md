---
title: "Register a task's AIO cleanup before marking it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:42:21.931949+01:00"
---

Problem: src/lib/aio.f ENSURE-SCRUB (:912-916) sets AIO-REGISTERED before TASK:AT-EXIT, which can throw when it claims a run entry; a task that catches that throw and waits again is marked registered with no SCRUB, so its deadline heap, descriptor table and records outlive it. Acceptance: AT-EXIT runs first and the mark is set only once it returned; a task whose AT-EXIT failed and waits again registers then. Depends: none. Claim: unassigned.
