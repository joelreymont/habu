---
title: Drop variable ids a check releases before reading them
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T11:51:56.668822+01:00"
---

Problem: when FV is lowered (NEW, TRIAL-REST, TOP-RELEASE, READ-LEAVE) some tables keep variable ids at or above the new FV and later read their cells: a probe engine (/tmp/jb-clrw2/probe.diff, engine /tmp/jb-clrw2/eng/probe-hb) that dies on any plane read of an id >= FV stops during the engine's own stage-2 build (loading src/core/combinators.f) with "TV-LINK read id 32 with FV 7", via KEY-TERM-RENEWS? (src/core/checker.f near :5353) < COPIES-TO (near :5357) < CWIN-RESET's `0 COPIES-TO` (near :23179) < REC-RESET (near :23509) < SCAN: the copy pairs outlive the variables they name, so the drop reads a dangling id (the sweeps that zero released ids make it read unbound; reusing the id makes it read another variable's link). Acceptance: every holder of a variable id drops or clears it where FV is lowered past it, at that cause; the probe runs clean over the engine build, the nine suites, the 9351 programs and the Zen load; every verdict and message unchanged on the 9351 programs; warm equals cold. Depends: none.
