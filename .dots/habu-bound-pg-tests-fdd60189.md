---
title: Bound pg tests by events, not the wall clock
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T17:13:24.097023+01:00"
---

Problem: src/lib/pg-test.f asserts that waits finish within PROMPT-MS (1000 ms, :709) at :748 (DESCRIBE-CASES), :1801, :2055, :2088, :2095, :2113 and :2287. On a loaded machine a correct wait can take longer, so these checks can fail with no defect; the deadline cases had exactly this cause and now hold their statement on a lock instead (pgdead2, workspace pg-dead). Acceptance: no pg-test case decides pass or fail by elapsed time; each waits for its event with a deadline that only stops a hung run. Depends: none. Claim: unassigned.
