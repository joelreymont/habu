---
title: "Memory profiler: waiting threads sleep, not spin"
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T19:28:22.913340+01:00"
---

Problem: the memory profiler's hook takes one process-wide lock by spinning without yielding (comment src/habu/memory-profiler.f:83), so a program of 20 to 40 allocating threads stands still under it (carl, seen with zend; a Zen reading has thousands of threads). Acceptance: a thread waiting for the lock sleeps in the OS until the holder releases it; a many-task allocating program under the profiler runs with its CPU time no longer spent spinning (measured before and after); the profile's tables stay exact. Depends: none. Claim: unassigned.
