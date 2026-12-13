---
title: "Count a callee's declared linear values once per effect"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T03:23:11.484286+01:00"
---

Problem: LIN-EXPLICIT? (src/core/checker.f near :9769) recounts the callee's declared input and output rows (din, dout) on every step, 0.8-0.9% of the Zen, tender and tenderd loads' instructions (/tmp/jb-rlin2 measurement), though a callee's declared rows do not change between its calls. Acceptance: the count taken once per effect (kept with the effect's record or the call's instance, its life stated) and reused at each call; instructions fall by about that share; every verdict and message unchanged on the 9351 checker programs; stage 3 = stage 4; the nine suites pass. Depends: none.
