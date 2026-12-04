---
title: Fork a Habu child without copying the dictionary
status: open
priority: 3
issue-type: task
created-at: "2026-12-04T17:18:53.387910+01:00"
---

Problem: every PROC-FORK:RAW (src/lib/proc-fork.f, through the engine's FORK in src/habu/habu1.f) copies the dictionary and code into a fresh 35 MB shared mapping before the clone and unmaps it after: about 1.4 ms of CPU per fork on spark (strace: 0.76 ms median between the mprotect and the clone), which grows with the dictionary. The gate pool pays it once per test row for its reaper (GT-POOL-ARM-SPAWN-REAPER -> PROC-FORK:SPAWN-REAPER), more than half of a row start's 2.5 ms of CPU; the 20-43 ms row starts measured earlier were the host's CPU saturation (85-126 runnable tasks on 20 CPUs), not Habu work. Acceptance: a fork's CPU cost does not grow with the dictionary (the copy is gone or shown necessary, with its reason in FORK's comment), measured before and after on an idle host. Depends: none. Claim: unassigned.
