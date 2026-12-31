---
title: Know that a quotation may never return
status: open
priority: 2
issue-type: task
created-at: "2026-12-31T18:39:54.054938+01:00"
---

Problem: a quotation that ends in a call which may never return (a word made by an undeclared evaluate) counts as returning (src/core/checker.f CF-SEMIQ takes only PATH-DEAD): ': V ( -- n ) [: LATE ;] execute 5 ;' is certified with no warning though the load rejects it when LATE throws, and ': V ( bool -- n ) if 5 else [: LATE ;] execute then ;' is rejected though it loads. Acceptance: execute and catch leave both to the run with the W-CHECK-DEFERRED warning. Depends: none. Claim: unassigned.
