---
title: "Sleep a memory profiler lock's waiter"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T18:40:33.706950+01:00"
closed-at: "2026-12-22T18:51:20.134845+01:00"
---

Problem (tim, Maki many-import profile, 2026-12-22): src/habu/memory-profiler.f:183 LOCKED? is a ticket lock whose waiters spin; with more tasks than free cores it took 96% of the service's CPU samples and no import finished in 500 s in two runs. Acceptance: a waiter sleeps until the lock is free; a profiled program with more busy threads than CPUs runs at the speed of one without the profile's contention; the profiler's tests pass. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-proflock
