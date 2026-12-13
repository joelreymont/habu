---
title: Make FEXP and FLN accurate to an ulp
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T08:22:38.007302+01:00"
---

Problem: src/lib/fmath.f FEXP (FEXP-POLY, :199; its comment: error ~ r^7/5040 ~ 1e-8) is only about 1e-7 relative accurate and its tests allow 1e-7; FLN is sampled only to 2e-12 absolute (FLN-ACC, :163), while FPOW, FSINH, FCOSH and FATANH answer within 1 ulp from the double-double EXP-FIRST and LOG-FIRST already in fmath.f. Found by Maki's fhyper lane, 2026-12-13. Acceptance: FEXP and FLN within 1 ulp across their range (sampled against correctly rounded references, as the hyperbolic words' test does), their tests tightened. Depends: none. Claim: unassigned.
