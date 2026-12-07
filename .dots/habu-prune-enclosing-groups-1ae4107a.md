---
title: "Prune enclosing groups' items once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:45:42.772672+01:00"
---

Problem: PRUNE and DROP-UNFILLED (src/lib/sparql/emit-narrow.f) run again over the enclosing groups' items at every nested group, 11-19% of compile CPU on corpus queries zq-tender:1381, :1081 and 183, so the work grows with the nesting squared. Acceptance: each item is pruned once; statements unchanged; compile CPU measured before and after. Depends: none.
