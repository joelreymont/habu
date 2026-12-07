---
title: Form an expression once per scope
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:45:42.740653+01:00"
---

Problem: VALUE-OVER (src/lib/sparql/emit-alias.f:166) forms an expression to test VALUED?, drops it, and VALUE-OF forms it again (SPREAD-OVER in emit-aggregate.f likewise); SPREAD+ forms each operand again for every arm of a split (EXPRESSION+ emit-expression.f:1855, BOOLEAN+ :1591): NODE-FORM runs 1,584 times for 523 distinct (node, scope) pairs on corpus query zq-tender:1081, FORM-OF 27.8% of its compile CPU. Acceptance: a form is built once where its subtree reads no variable the arm binds differently; statements unchanged; compile CPU measured before and after. Depends: none.
