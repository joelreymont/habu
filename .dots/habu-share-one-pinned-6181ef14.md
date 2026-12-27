---
title: Share one pinned timing helper across the timing tests
status: open
priority: 2
issue-type: task
created-at: "2026-12-26T22:32:12.591229+01:00"
---

Problem: the pinned least-of-rounds timing helpers (pin to a CPU, read the thread CPU clock, least of N rounds) are copied in src/lib/task-test.f and src/lib/perf-test.f, beside the copy json-read-test.f and json-value-test.f now share under src/lib/test/ (JSON review L6, 2026-12-26). Acceptance: every timing test requires the one helper; no copy remains; their suites pass. Depends: the linear JSON walk change (zvulmvmovmyq) landing. Claim: unassigned.
