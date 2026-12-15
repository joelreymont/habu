---
title: Check a stored value over a type variable in linear time
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T11:38:31.168385+01:00"
---

Problem: a store over n levels that each hold a declared type variable, `defer RV-SP3 ( a b -- ^rvsp<a,b> )` `: RV-GO2 ( b -- b ) 0 over RV-SP3 over RV-SP3 ... RV-BOX ! ;`, checks in time quadratic in n (installed engine: 836M / 994M / 1603M instructions at n = 80 / 160 / 320), because NO-SCOPE?*, NLINEAR-SPREAD* and the stored check walk the whole term at every level and a term holding an unbound variable gets no structure key (habu-spread-a-stored-7cf0bd4e covers closed types only). Acceptance: a design (with an adversarial review before any build) for walking each such term once across levels by a rule that keeps every raise, then the check grows linearly to n = 320 with a WORK test that fails on master; every verdict and message unchanged on the 9351 programs; the Zen load not rising; the nine suites pass. Depends: habu-spread-a-stored-7cf0bd4e.
