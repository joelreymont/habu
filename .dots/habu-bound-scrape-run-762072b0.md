---
title: "Bound scrape-run's stop-pause case by events, not load"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T18:02:51.297957+01:00"
---

Problem: src/lib/scrape/run-test.f STOP-PAUSE-CASE asserts the stop lands within PAUSE-MS (1000 ms) of the close on a wall clock; Habu's full suite on spark failed it twice on 2026-12-11 at load 77+, and it passes alone. Either the test bounds an interval load stretches, or the stop's wake of the pause is really late. Acceptance: the cause named with evidence, and the case passes under a load that failed it before, with no wall-clock bound load can move. Depends: none. Claim: unassigned. Its merged change xrmskpys (8486c53e) is unlanded.
