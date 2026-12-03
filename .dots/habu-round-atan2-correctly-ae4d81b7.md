---
title: Round ATAN2 correctly
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:29:04.899987+01:00"
---

Problem: FMATH:ATAN2 (FreeBSD msun's fdlibm e_atan2.c) answers 1 ulp above the correctly rounded value in 5 of 68 cases (2 of 40 random pairs), where .NET's Math.Atan2 on pulsar equals the correctly rounded value in all 68; swai's 24 Atan2 sites must answer as .NET does. Acceptance: ATAN2 answers the correctly rounded binary64 value for every input, those CORE-MATH's cr_atan2 cannot round included (its accurate path cannot decide y=0x1.8000000000003p-51, x=0x1.0000000000003p+0 and three variants, upstream atan2.c at 3c3a497), checked bit for bit against exact references and .NET on the 68 cases and atan2.wc's worst cases. Depends: none. Claim: unassigned.
