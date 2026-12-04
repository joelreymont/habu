---
title: "Keep a closed GENIO device out of other tasks' writes"
status: open
priority: 2
issue-type: task
blocks:
  - habu-close-only-the-b8ed2ba8
created-at: "2026-12-04T14:50:04.460622+01:00"
---

Problem: a task routed to a GENIO device that another task closes keeps calling the closed row's write handler, against whatever row sits there next; RETIRE-ROW (genio-core.f:376-383) clears only the closing task's cells. Acceptance: a write after another task's close never calls a retired or reused row's handler (a test with two tasks), and GenioRows' write property holds under TLC. Depends: Close only the GENIO open a handle names. Claim: unassigned.
