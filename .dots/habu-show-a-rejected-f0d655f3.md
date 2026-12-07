---
title: "Show a rejected body's own rows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T23:25:49.365255+01:00"
---

Problem: after a rejection, CHECK-FRESH-OUTPUT (src/core/check-walk.f) still coerces the body's last row to the declared outputs (SUNI-COERCE), which binds the declared input base to the body's fresh tail plus its surplus cells, so the inferred line shows false inputs where a callee's width cannot be counted: `( n -- ) 5 EATOPT 7` with EATOPT `( option<a> -- n )` infers `n n n -- n n`. Acceptance: once a body is rejected its end coerces nothing, and the inferred line shows its own rows (a row letter where a width is open, never an input the word does not take). An untyped local bound past the body's last cell after a rejection takes a cell from the caller, and the line shows it: `( n -- n ) true + drop {: s :} s` infers `n -- n`, where the body's effect is `a n -- a`. Acceptance: that line reads `a n -- a`. Depends: none. Claim: unassigned.
