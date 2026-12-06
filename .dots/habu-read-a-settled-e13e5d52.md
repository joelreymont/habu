---
title: "Read a settled IF's IN through its digest"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:36:04.877233+01:00"
---

Problem: FIXED-IN? and +IN-FIXED (src/lib/sparql/emit-filter.f) find an IN's native operand with NATIVE-VAR on its left side, which knows only a variable, so a settled IF there gets no digest IN: FILTER(IF(ISLITERAL(?n), ?n, 0) IN (5, 6)) on a hash_numeric notnull column writes no hash_numeric(t1.n) IN (...), while FILTER(IF(ISLITERAL(?n), ?n, 0) = 5) gets its digest compare. Acceptance: that IN writes the same digest IN as FILTER(?n IN (5, 6)), with an emit-test case that fails before. Depends: none. Claim: unassigned.
