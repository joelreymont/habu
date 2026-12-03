---
title: "Answer ATAN2's exponent-gap pairs without the loop"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T22:39:15.721039+01:00"
---

Problem: FMATH:ATAN2 (src/lib/fmath.f, 9efb39a2) sends every finite nonzero pair whose exponents are 53 or more apart to ATAN2-SLOW's big-natural loop: on spark (taskset 5-9,15-19) the 32 such rows of the hard cases take 4.8 to 61 us each, against 192 ns for a common call. Such pairs are common in CAD input (an angle of float noise, atan2(1e-17, 1.0)). There phi = c pi/4 + s atan w with w < 2^-51, where atan w = w - w^3/3 + ..., so a double-double ratio and pi decide nearly every pair. Acceptance: a stage before the loop answers a gap pair when its proven error bound leaves one double (the bound and its proof in fmath.f's header, as the other stages'), else the loop; ATAN2's bits unchanged on fmath-test.f's cases and the 32 gap rows; the 32 rows' time measured before and after. Depends: none. Claim: unassigned.
