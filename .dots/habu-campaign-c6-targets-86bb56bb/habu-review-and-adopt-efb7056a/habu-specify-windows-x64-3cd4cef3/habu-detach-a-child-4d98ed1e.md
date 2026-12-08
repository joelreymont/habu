---
title: "Detach a child on Windows with PROCESS:DETACHED"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-03T12:47:50.302373+01:00"
closed-at: "2026-12-08T10:02:41.072173+01:00"
close-reason: "stale: no longer applies"
---

Problem: kiba's refresh must outlive its caller on Windows; the breakaway path of PROCESS:DETACHED has not run. Acceptance: a pulsar test shows that a PROCESS:DETACHED child spawned by breakaway has no console and outlives a breakaway-allowing kill-on-close job. POSIX joins habu-fork-only-to-59d3557e. Design /tmp/jerry-kai/kiba-design-out.md 3b. Depends: none. Claim: unassigned.
