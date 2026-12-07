---
title: "Reject a constant's value passed as a role"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:42:13.518796+01:00"
---

Problem: the checker rejects a number literal passed where a role is taken (`: P ( -- ) 5 TASK:SLEEP ;` is E-MISMATCH: takes ms, holds n) but accepts the same value through a constant (`5 constant P-MS  : P ( -- ) P-MS TASK:SLEEP ;`), so a role widens from n, which docs/forth-card.md (roles never widen) forbids; task-test passed STOP-PARK-MS to TASK:SLEEP so. Reproducer: /tmp/jerry-kai/probe-role/a.f (accepted) and b.f (rejected) under tools/check.f --verify-only. The same hole lets a number constant pass as a bool or a pointer. Acceptance: a constant has its value's type in the load and in the check, so it passes where the value itself would and nowhere else, a constant made by an expression included; every Habu and consumer site that relies on the hole is converted. Depends: none. Claim: unassigned.
