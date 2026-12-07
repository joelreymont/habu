---
title: Name a perf profile only from the hb that took it
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T21:05:47.659585+01:00"
---

Problem: tools/perf-map.f checks the map belongs to the hb that runs it, not to the hb perf profiled, so a profile taken before bin/hb was rebuilt prints wrong word names with no warning (docs/debugging.md asks to run the hb that was profiled, and nothing checks it). Acceptance: mapping a profile with an hb other than the profiled one ends with a message naming the mismatch and no names; a test holds it. Depends: none. Claim: unassigned.
