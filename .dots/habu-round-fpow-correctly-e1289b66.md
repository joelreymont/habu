---
title: Round FPOW correctly
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:36:58.974330+01:00"
---

Problem: FMATH:FPOW differs from the correctly rounded value on 1713 of 1995 measured pairs, by up to 507 ulps (390.13474464630104 ^ 46.230304967533684); .NET differs on 4, by 1 ulp. Acceptance: FPOW answers the correctly rounded value for every pair it accepts (a port of CORE-MATH's cr_pow), hard cases pinned exactly in fmath-test.f. Depends: habu-round-atan2-correctly-ae4d81b7. Claim: unassigned.
