---
title: Name a perf profile only from the hb that took it
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T21:05:47.659585+01:00"
---

Problem: tools/perf-map.f checks the map belongs to the hb that runs it, not to the hb perf profiled, so a profile taken before bin/hb was rebuilt prints wrong word names with no warning (docs/debugging.md asks to run the hb that was profiled, and nothing checks it). Nothing in hb's file lets perf say which build it profiled: the ELF file has no build id. Acceptance: every ELF file the linker writes carries a GNU build id that differs whenever its bytes do, which perf records with the mapping; mapping a profile of another build, or one that records no build id, ends with a message saying so and prints no names; a test holds each. Depends: none. Claim: unassigned.
