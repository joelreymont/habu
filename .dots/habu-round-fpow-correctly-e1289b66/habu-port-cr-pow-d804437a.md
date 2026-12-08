---
title: "Port cr_pow's second phase"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T13:50:30.347854+01:00"
---

Problem: a pair cr_pow's first phase cannot decide is answered by that phase's value, not correctly rounded. Acceptance: the 128-bit dint arithmetic (pow/dint.h) with log_2, exp_2, dint_tod and exact_pow (pow.c:1821-1910) decide those pairs; exact and midpoint results exact; the pairs lane 1 listed match the reference. Depends: Port cr_pow's first phase.
