---
title: List tests that bound wall time from above
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:23:14.212883+01:00"
---

Problem: four tests failed on a loaded host because they asserted an operation finished within a wall-time bound (signal-test, aio-test, process-task-test, ws-test); a host may run any process late, so such an assertion fails without a defect. Acceptance: a list of every assertion in the suite's tests that bounds elapsed wall time from above (file:line, what it means to show, what observable state could show it instead), so each can be rewritten; then this dot's children carry the rewrites. Depends: none. Claim: unassigned.
