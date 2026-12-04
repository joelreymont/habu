---
title: Start a gate pool row in well under 20 ms
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T17:18:53.387910+01:00"
---

Problem: GT-POOL-START (test/gate-pool.f) costs 20-43 ms per row under load on spark (ocG2's measure: 300 starts took 6-12.9 s), and the pool takes no step while its caller starts rows, so this start phase, not the heartbeat, sets when the first rows drain. Cause not yet found (spawn of a large process, scratch and socket directory making, or the reaper fork). Acceptance: the cause named with a measurement, and 300 starts of /bin/true finish in a time set by the host's fork/exec cost, measured before and after. Depends: the gate pool stack (qwtvlmnm, rzwrsnxo, ozznvnnx) landing. Claim: unassigned.
