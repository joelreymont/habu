---
title: "Fold a symbol key's names faster"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T23:40:03.459089+01:00"
---

Problem: CHECK:HIDX-FOLD-KEY (src/core/checker.f near :16745) takes 1.35% of the Zen load's samples inclusive, mostly HIDX-FOLD$ (near :16726) folding the package and word names to lower case and FNV-hashing them a byte at a time (0.73% self), more than the chain walk it feeds (SYM-MATCH? 0.45%) (/tmp/jb-real6m/out/zen.words; the symbol index itself spreads evenly: /tmp/jb-symhash/stats.out). Acceptance: the exact instructions HIDX-FOLD-KEY and HIDX-FOLD$ spend on the Zen load counted, then cut at their cause (for example folding and hashing a word at a time, or folding a name once where it is interned), with every lookup's answer unchanged; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
