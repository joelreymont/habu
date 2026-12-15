---
title: "Answer a reap's CPU no less than the child counted, under load"
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T09:09:09.551942+01:00"
---

Problem: on neubau (12 cores, load 18-22) Habu f8dd3a4d's stdlib-process-fixtures failed 2 of 3 runs at src/lib/process-command-test.f:228, "the reap answers no less CPU than the shell counted": the CPU CMD:CPU-NS@ answers for /bin/sh (USAGE, :217-233) was below what the shell's own `times` printed; on spark, unloaded, it passes. Log neubau:/var/tmp/kevin-reap-fail.log. Either the reap reads CPU before the child's last time is counted, or the test compares two clocks that differ under load. Acceptance: the cause found and fixed where it arises (in process.f or the test, whichever is wrong), shown by the test passing 20 of 20 runs on neubau under its usual load, and a check that fails without the fix. Depends: none. Claim: agent=reaphunt workspace=.jj-ws.noindex/kevin-reaphunt.
