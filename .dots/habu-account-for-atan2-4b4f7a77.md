---
title: "Account for ATAN2's common-call time"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T22:39:15.735740+01:00"
---

Problem: correctly rounded FMATH:ATAN2 (9efb39a2) takes 192 ns per call on 100,000 random pairs against fdlibm's 56 ns (spark, X925 cores), and its fast stages call FMATH's FMA, musl's integer port, where arm64 has a fused multiply-add instruction. CORE-MATH's cr_atan2 fast path is a few dozen flops. Acceptance: a profile of the common call naming each part's share of the 192 ns (FMA, the table reduction, the first stage, the rounding test, calls and stack traffic), measured, and the cause of the gap to fdlibm stated with its evidence. Depends: none. Claim: unassigned.
