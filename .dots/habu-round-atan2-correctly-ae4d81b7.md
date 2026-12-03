---
title: Round ATAN2 correctly
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:29:04.899987+01:00"
---

Problem: FMATH:ATAN2 (fdlibm's e_atan2.c) answers 1 ulp above the correctly rounded value in 5 of 68 cases (2 of 40 random pairs), where .NET's Math.Atan2 on pulsar equals the correctly rounded value in all 68; swai's 24 Atan2 sites must answer as .NET does. Acceptance: ATAN2 answers the correctly rounded binary64 value for every input (CORE-MATH's cr_atan2, whose proof covers every input), checked bit for bit against 80-digit references and .NET on the 68 cases and CORE-MATH's worst cases. Depends: none. Claim: unassigned.
