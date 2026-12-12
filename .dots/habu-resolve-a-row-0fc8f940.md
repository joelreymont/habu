---
title: Resolve a row cell once per step
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T00:19:21.500114+01:00"
---

Problem: 90% of R-RES and 95% of T-RES calls repeat a term already resolved in the same step, 80-89% with nothing bound in between. Chains: ROW-TERM-CELLS (src/core/checker.f:6399) resolves one cell three times (its T-RES, HIDDEN-PARAM? :6144, T-WIDTH :6136 via T-UNSTALE); ROW-COMMON (:10761) re-walks an unchanged tail four ways from EFF-APPLY (:19319); CAST-INTRO* (:5921) re-resolves 99.5% same-state; E-COPY* (:16899) 98%. Measured on Zen, tender and tenderd loads, master 251f97cc (/tmp/jb-real2/out). Acceptance: each chain resolves once per step where nothing binds between; the loads' instructions fall accordingly; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
