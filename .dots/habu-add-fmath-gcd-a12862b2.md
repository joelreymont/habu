---
title: "Add FMATH:GCD"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T21:00:30.414078+01:00"
---

Problem: kai stores SAP unit conversions in lowest terms (ML to L: 1000/1000000 is 1/1000) and Habu has no greatest common divisor (dave, kai, 2026-12-03). Acceptance: FMATH:GCD ( n n -- n ) answers the greatest common divisor of two cells at or above zero, gcd(a,0)=a, in src/lib/fmath.f, with tests in src/lib/fmath-test.f; installed. Depends: none. Claim: unassigned.
