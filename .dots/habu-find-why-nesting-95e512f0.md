---
title: Skip the occurs check where a bind cannot close a cycle
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T04:32:06.742473+01:00"
---
Problem: U-BIND (src/core/checker.f near :8747) checks each bind with TY-OCC? (near :8755-8779), which walks the whole type built so far through TYPE-VAR-WALK (near :4300): in RUN2, TK2 and EXE (generators /tmp/jb-nest128/t) the walks grow with the depth squared (TK2 4086 / 15334 / 59334 calls at 32 / 64 / 128 levels, about 80 instructions each), so TK2 grows 2.59x per doubling from 64 to 128 (RUN2 2.19x, EXE 2.25x) where the rest of the work is linear. (The TWINS shapes' larger square term, opening origin chains for two different sources, belongs to the paused dot habu-check-two-different-0674c57c.) Acceptance: a bind skips the walk where the type provably cannot hold the variable (e.g. the newest variable it reaches is older than the variable, through the existing NEWEST machinery), exact under trial undo; RUN2, TK2 and EXE grow at most 2.2x per doubling from 64 to 128 levels; every verdict and message unchanged on the 9351 checker programs; the nine suites pass. Depends: none.
