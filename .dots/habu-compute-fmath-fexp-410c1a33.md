---
title: "Compute FMATH:FEXP to within an ulp or two"
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T00:03:18.619206+01:00"
---

Problem: FMATH:FEXP is a degree-6 Taylor polynomial, off by about 1e-9 at -0.5 and up to about 1e-7 of its value, so every hyperbola point Maki evaluates (TRIM:CONIC-XY and its callers) inherits the error (Maki rowpoint-report.md; reproducer /tmp/tim-van/rowpoint-keep/fexp-repro.f). Acceptance: FEXP within 1 ulp over its domain (argument reduction by ln 2 and a minimax or exact-rounded kernel), a test against known values at the ends of its range and near 0, overflow and underflow named; FMATH's other transcendental words checked the same way and any found off dotted. Depends: none. Claim: unassigned.
