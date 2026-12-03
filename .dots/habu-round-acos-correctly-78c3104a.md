---
title: Round ACOS correctly
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:36:59.086437+01:00"
---

Problem: FMATH:ACOS (fdlibm) differs from the correctly rounded value by 1 ulp on 121 of 1994 measured inputs. Acceptance: ACOS answers the correctly rounded value for every input it accepts (a port of CORE-MATH's cr_acos), hard cases pinned exactly in fmath-test.f. Depends: habu-round-atan2-correctly-ae4d81b7. Claim: unassigned.
