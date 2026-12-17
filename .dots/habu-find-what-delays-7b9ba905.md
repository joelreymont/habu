---
title: "Find what delays scrape-run's stop past a second"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T05:42:24.011541+01:00"
---

Problem: master batch 38 (7f12f45c, full suite under heavy load while Tender's suites ran) failed scrape-run's STOP-PAUSE-CASE check 'a stop ends a pause before the pause would have ended' (src/lib/scrape/run-test.f:331): close-to-join took >= 1000 ms though the request logged 'stopped in 302 ms', so the asker woke at the HALT and the >= 700 ms went to HALT (EACH-HALTED, RUN-HALTED's CURL:CANCEL under CURL-LOCK, HANDLE-LOCK) or to the asker's unwind before TASK:JOIN returned. Not reproduced in 268 runs (200 at 40 concurrent, 28 during a second full suite, 40 more): halt <= 1 ms, join <= 65 ms. Acceptance: the cause found from timestamps of HALT's phases and the asker's unwind on a reproducer (cores oversubscribed with taskset), and fixed at it, or shown to be scheduling alone with the measured stall, and the test then made to assert what the stop guarantees. Depends: none.
