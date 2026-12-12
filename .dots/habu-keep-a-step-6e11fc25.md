---
title: "Keep a step's stack count for the next step"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T00:19:21.479419+01:00"
---

Problem: LIN-DELTA (src/core/checker.f:10073) and LIN-EXPLICIT? (:9769) recount both whole stacks before and after every step, 2.0% inclusive; the before count equals the previous step's after count. Measured on Zen, tender and tenderd loads, master 251f97cc (/tmp/jb-real2/out). Acceptance: the count kept from the previous step where nothing changed it (a value with a stated life, not a flag read far away); the three loads' instructions fall by about that share; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
