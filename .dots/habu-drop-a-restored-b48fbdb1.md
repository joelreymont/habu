---
title: "Drop a restored home's cell facts where the frame ends"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T05:17:04.295728+01:00"
---

Problem: src/habu/t0-emit.f EMIT-FRAME with made false restores the homes (x21-x24 on arm64) but leaves their cell facts in CACHED, against the cache's rule that every vreg write drops its facts (WRITES); today the homed local is out of scope after such a join, so no wrong value is known (case-arm fix 3ef8ebdd's finding). Acceptance: ending the frame drops every bound home's facts; the 9351 programs identical; stage 3 = stage 4. Depends: none.
