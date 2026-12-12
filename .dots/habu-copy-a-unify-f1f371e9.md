---
title: Copy a unify record only when it changed
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T00:19:21.489481+01:00"
---

Problem: U-TRIAL (src/core/checker.f:7896) runs UREC-COPY (:7868, 26 cells) on every trial, 1.46% inclusive on tenderd (1.85% on Zen); of 1,156,112 trials all but 3 copied a record identical to the previous copy; only UF-POSN is ever non-zero. Measured on Zen, tender and tenderd loads, master 251f97cc (/tmp/jb-real2/out). Acceptance: the record copied only when it changed, or kept as one block moved at once; the three loads' instructions fall by about that share; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
