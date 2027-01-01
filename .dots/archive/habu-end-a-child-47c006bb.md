---
title: "End a child whose output's reader is halted"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T08:24:11.751779+01:00"
closed-at: "2027-01-01T08:35:27.220938+01:00"
---

Problem: READ-GROWING (src/lib/process.f) runs the caller's room callback under a catch but without HALT-ENDS, so a halt seen in it (a TASK:PAUSE in the callback) passes the catch and leaves the child running and its pipes open. Acceptance: a task halted in a growing capture's callback, and one halted in a sink, leave the child's pid gone and no descriptor open; each case fails with HALT-ENDS taken out of its word. Depends: none. Claim: unassigned.
