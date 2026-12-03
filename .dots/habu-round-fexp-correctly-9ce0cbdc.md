---
title: Round FEXP correctly
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:36:58.899090+01:00"
---

Problem: FMATH:FEXP (src/lib/fmath.f FEXP-POLY, degree 6 with 10-digit coefficients) differs from the correctly rounded value on 1425 of 1997 measured inputs, by up to 1,028,541,764 ulps (x = ln2/2 answers 3FF6A09EA3CD8910, correct 3FF6A09E667F3BCC); .NET differs on 29, by 1 ulp. swai's Exp sites must answer as .NET does. Acceptance: FEXP answers the correctly rounded value for every finite input it accepts (a port of CORE-MATH's cr_exp), with hard cases pinned exactly in fmath-test.f; E-DOMAIN stays for NaN and infinities. Depends: habu-round-atan2-correctly-ae4d81b7 (its exact FMA word). Claim: unassigned.
