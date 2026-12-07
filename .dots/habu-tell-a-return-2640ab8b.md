---
title: Tell a return-row cycle from an unbalanced row
status: open
priority: 2
issue-type: task
created-at: "2026-11-18T14:04:03.365098+01:00"
---

Problem: `: G30 ( R [ R -- R | U -- U ] -- R ) dup >r execute r> drop ;` is rejected at `execute` because the return row would contain itself, but the record says "return stack: this takes nothing on the return stack, which holds [ -- ]", expected (nothing), found [ -- ]. The quotation takes any return row `U`, so that is false.

Cause: `RS-CAPTURE` (src/core/checker.f:6917) has no branch for `CYCLE-HIT`; the data row's capture has one (:6902, `MD-ROW-CYCLE`).

Acceptance: the record says the return row would contain itself, as the data row's record does; test/checker-soundness-suite.f:190 (`CS-K100`), which pins only the exit code, pins the message and fails first.

Depends: none. Claim: unassigned.
