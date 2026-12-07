---
title: "Show a rejected body's own rows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T23:25:49.365255+01:00"
---

Problem: after a rejection, CHECK-FRESH-OUTPUT (src/core/check-walk.f) still coerces the body's last row to the declared outputs (SUNI-COERCE), which binds the declared input base to the body's fresh tail plus its surplus cells, so the inferred line shows false inputs where a callee's width cannot be counted: `( n -- ) 5 EATOPT 7` with EATOPT `( option<a> -- n )` infers `n n n -- n n`. Acceptance: once a body is rejected its end coerces nothing, and the inferred line shows its own rows (a row letter where a width is open, never an input the word does not take). Depends: the fixes of a failed local bind (fb52c6d1) and of a failed execute, which keep the rows below their values. Claim: unassigned.
