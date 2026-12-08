---
title: "Port cr_pow's third phase"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T13:50:30.361146+01:00"
---

Problem: a pair the second phase cannot decide still falls through. Acceptance: the 256-bit qint arithmetic (pow/qint.h) with log_3, exp_3 and qint_tod (pow.c:1910-1988); every pow.wc hard case pinned exactly in src/lib/fmath-test.f; the parent's acceptance met. Depends: Port cr_pow's second phase.
