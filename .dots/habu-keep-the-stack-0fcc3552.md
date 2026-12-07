---
title: Keep the stack below a failed execute
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T23:25:49.334751+01:00"
---

Problem: when a judged `execute` fails its input step, RSEXEC (src/core/checker.f) still sets the stack to the quotation's output row over the quotation's own tail, so the rejection's inferred line shows inputs the word does not take: `( n -- ) true [: + ;] execute 7` infers `n n n -- n n`, where the body's effect is `n -- n n`. Cause: QUOT-STEP-IN drops its `fit` result. Acceptance: a failed execute leaves the row below the quotation less the cells its input takes with its outputs on top, as a failed judged call does (4c0bbd08), and that inferred line reads `n -- n n`. Depends: none. Claim: unassigned.
