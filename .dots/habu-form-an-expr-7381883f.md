---
title: Form a split's arm once per shape
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:45:42.740653+01:00"
---

Problem: SPREAD+ forms a split's node again for every arm (EXPRESSION+ and BOOLEAN+ in src/lib/sparql/emit-expression.f): each part's shape twice, in the MARK-NATIVE trial and in the final CASE arm, and GENERIC twice; on corpus query zq-tender:1081 its 10 splits make 460 of the 1,219 NODE-FORM calls, for 523 distinct (node, scope) pairs. An arm's form reads only the shape bound to the split variable (VAR-FORM, RESOLVED, NATIVE-ARGUMENT). Acceptance: one form per (node, shape) within a split; statements unchanged; compile CPU measured before and after. Depends: none.
