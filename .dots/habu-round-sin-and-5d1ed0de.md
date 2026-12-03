---
title: Round SIN and COS correctly
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:36:59.011595+01:00"
---

Problem: FMATH:SIN and COS (fdlibm) differ from the correctly rounded value by 1 ulp on 41 and 50 of 1994 measured inputs each; ATAN2 is correctly rounded, so FMATH answers two standards. Acceptance: SIN and COS answer the correctly rounded value for every input they accept (ports of CORE-MATH's cr_sin and cr_cos), hard cases pinned exactly in fmath-test.f. Depends: habu-round-atan2-correctly-ae4d81b7. Claim: unassigned.
