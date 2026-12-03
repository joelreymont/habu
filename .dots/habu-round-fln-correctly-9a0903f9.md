---
title: Round FLN correctly
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:36:58.952112+01:00"
---

Problem: FMATH:FLN differs from the correctly rounded value on 668 of 1995 measured inputs, by up to 2 ulps (x = 1.0540182933982096 answers 3FAAEFAC2996648E, correct 3FAAEFAC29966490); .NET differs on 3, by 1 ulp. Acceptance: FLN answers the correctly rounded value for every input it accepts (a port of CORE-MATH's cr_log), hard cases pinned exactly in fmath-test.f. Depends: habu-round-atan2-correctly-ae4d81b7. Claim: unassigned.
