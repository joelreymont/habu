---
title: "Detach a child on Windows with PROCESS:DETACHED"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T12:47:50.302373+01:00"
---

Problem: kiba's refresh must outlive its caller on Windows; SPAWN puts every child in a job of its own and on the caller's console. Acceptance: PROCESS:DETACHED ( PROCESS:request -- PROCESS:request ) (Joel 2026-12-03) spawns with DETACHED_PROCESS and CREATE_BREAKAWAY_FROM_JOB, again without breakaway on ERROR_ACCESS_DENIED; a pulsar test shows the child has no console and outlives a breakaway-allowing kill-on-close job. POSIX joins habu-fork-only-to-59d3557e. Design /tmp/jerry-kai/kiba-design-out.md 3b. Depends: none. Claim: unassigned.
