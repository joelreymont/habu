---
title: Name PTY harness argument errors apart from capacity
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T21:02:59.771228+01:00"
---

Problem: pty-harness throws E-PTY-CAPACITY for an empty needle and a watch that names none (src/lib/pty-harness.f, src/lib/error.f:820), which are bad arguments, not capacity. Acceptance: those two throw an error that says what was wrong; E-PTY-CAPACITY is thrown only for capacity. Depends: a name Joel approves, or an existing code that fits. Claim: unassigned.
