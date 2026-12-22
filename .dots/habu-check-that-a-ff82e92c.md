---
title: "Check that a task's vector gets its exit hook when TASK:AT-EXIT fails"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T17:23:29.193135+01:00"
---

Problem: src/lib/net/web-session.f TASK-MINE registers TASK-END with TASK:AT-EXIT once per still-empty cell (up to three times a task; harmless, GIVE-BACK runs safely more than once); if a task's first TASK-MINE fails inside TASK:AT-EXIT, a vector made later may have no TASK-END registered and leak its bytes, a refresh token among them (renewer clean-up lane 2026-12-22, by reading, unchecked). Acceptance: shown impossible by reading the code, or a test where the registration fails then a vector is made, and every vector is given back at the task's end. Depends: none. Claim: unassigned.
