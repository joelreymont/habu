---
title: "Drop the time the test runner's child words take"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:38:48.665842+01:00"
---

Problem: GT-RUN, GE-RUN-ENV and GE-RUN-STDIN (src/lib/test/runner.f, test/gate-common-lib.f) take a time that every caller, about 45, passes as PROCESS:WAIT-FOREVER; a real one would throw without printing the child's output. Acceptance: the parameter is gone from the three words and their callers. Depends: none. Claim: unassigned.
