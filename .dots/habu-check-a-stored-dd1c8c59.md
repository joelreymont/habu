---
title: Check a stored value over a type variable in linear time
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T11:38:31.168385+01:00"
---

Problem: a store over n levels that each hold a declared type variable, `defer RV-SP3 ( a b -- ^rvsp<a,b> )` `: RV-GO2 ( b -- b ) 0 over RV-SP3 over RV-SP3 ... RV-BOX ! ;`, checks in time quadratic in n (installed engine: 836M / 994M / 1603M instructions at n = 80 / 160 / 320), because NO-SCOPE?*, NLINEAR-SPREAD* and the stored check walk the whole term at every level and a term holding an unbound variable gets no structure key (only a closed type gets one). Acceptance: a design (with an adversarial review before any build) for walking each such term once across levels by a rule that keeps every raise, then the check grows linearly to n = 320 with a WORK test that fails on master; every verdict and message unchanged on the 9351 programs; the Zen load not rising (Joel 2026-12-16, interview: real loads first: it lands only when the Zen load is no slower, instructions and cycles, else the quadratic stays; the built stack uuzxzvqr, vxzpmzsr, mypkwkzk, rnwozqyx is linear but for the taint scan, dot habu-find-a-hit-d5147868, and costs Zen +0.13% instructions, +0.73% cycles); the nine suites pass. Depends: none.
