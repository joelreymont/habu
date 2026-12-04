---
title: Delete the QUEUE library
status: closed
priority: 2
issue-type: task
created-at: "2026-12-04T14:50:04.652531+01:00"
closed-at: "2026-12-04T15:14:31.608121+01:00"
---

Problem: src/lib/queue.f fixes queue and item counts and nothing outside its tests calls it. Acceptance: queue.f, queue-test.f and its suite gone; the build-save and exit-hook tests take a TASK semaphore as their subject; docs/forth.md's state-code example names a defined code. Depends: none. Claim: unassigned.
