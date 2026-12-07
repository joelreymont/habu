---
title: "Stop a capture's descriptors reaching another task's child"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T13:55:41.726579+01:00"
---

Problem: in the full suite on a loaded spark, src/lib/process-task-test.f PTT-NO-INHERIT ('a capture's descriptors never reach another task's child', :713) saw 2 inherited descriptors where 0 is required; standalone it passed 5 of 5. Acceptance: the cause named from evidence and fixed, so no capture descriptor reaches a child another task spawns, under load. Depends: none. Claim: unassigned.
