---
title: "Cut a BIND's form back after testing it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T22:44:26.178428+01:00"
---

Problem: VALUE-OVER (src/lib/sparql/emit-alias.f:219) and SPREAD-OVER (src/lib/sparql/emit-aggregate.f:255) form an expression to test it and never cut the work arena back, so every BIND's form tree stays live while VALUE-OF forms it again. Acceptance: both cut back after the test, as FORM-SHAPE-OF does (emit-plan.f:582-585); a BIND's compile holds one form tree of it at a time; no SQL changes. Depends: none. Claim: unassigned.
