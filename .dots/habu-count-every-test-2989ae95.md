---
title: Count every test failure T-RESET keeps
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T17:26:16.564498+01:00"
---

A runner that judges a file by the change in T-FAILURES (assert.f:39-40) misses failures a body erases with T-RESET (:31-34). Add T-FAIL-ALL# counted by T-FAIL+ and T-PROCESS-FAILURES ( -- n ) that T-RESET leaves alone. Full text: swai /tmp/stuart-trfold/review.md finding 2. Requested by swai, 2026-12-20.
