---
title: Weigh profiler samples by thread CPU time
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T11:30:45.967397+01:00"
---

Problem: src/habu/profiler.f ~:937 weighs each sample by the intervals passed on the monotonic clock, so time the thread spent preempted is charged to the word that runs next: under load q1388's PART@ read 12.5% against 5.3% unloaded, q953's STR:< 16.2% against 3.9% (compile-hunt3-table.txt). Acceptance: a profile on a loaded machine gives the shares an idle one does (within noise); docs/debugging.md 'Sampling profiler' says what a sample measures. Depends: none.
