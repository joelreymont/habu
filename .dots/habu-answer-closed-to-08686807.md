---
title: Answer closed to a read parked when the master closes
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T22:03:41.070763+01:00"
---

Problem: src/lib/serial-test.f PARKED-HANGUP-CASE (:380) races under load: the parked read answers K-FAILED, not K-CLOSED, in about 2 of 48 parallel runs on neubau and spark engines alike (reproducer: 48 parallel 'bin/hb --load src/lib/serial-test.f', each with its own TMPDIR; grep TFAIL); passes alone; failed the full suite once. Acceptance: the cause found and fixed where it lies (the library if a hung-up port can answer failed, the test if it races itself); 0 of 480 parallel runs fail on spark. Depends: none.
