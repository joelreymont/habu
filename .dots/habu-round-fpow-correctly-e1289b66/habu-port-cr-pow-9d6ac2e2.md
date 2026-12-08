---
title: "Port cr_pow's first phase"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T13:50:30.326266+01:00"
---

Problem: FPOW (src/lib/fmath.f:625) is exp(exponent * ln base), off by up to 507 ulps. Acceptance: cr_pow's special cases, is_exact and double-double first phase (CORE-MATH pow.c:1508-1820, log_1, exp_1, q_1, p_1) answer FPOW; every one of 2000 random pairs and the dot's worst pair matches a 400-digit decimal reference except pairs the first phase cannot decide, which are listed; the fmath suite. Depends: none.
