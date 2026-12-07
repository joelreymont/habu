---
title: "Give httpc-test's requests no deadline they must beat"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-07T14:42:13.481021+01:00"
closed-at: "2026-12-07T14:48:37.580803+01:00"
---

Problem: src/lib/net/httpc-test.f hands most cases TOTAL-MS and STALL-MS (5000 ms) through HTTPC:DEADLINES! and expects them not to fire, so a host that runs a case late fails it without a defect. Acceptance: a case that expects a deadline not to fire sets none; a case that tests one asserts it fired and no sooner than it. Depends: none. Claim: unassigned.
