---
title: "Patch a does word's occurrences from its record upward"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T09:06:23.313978+01:00"
---

Problem: NDICT:does-patch's (DEF-OCC-BEFORE)/(DEF-OCC-AFTER) (src/habu/habu1.f:4719) scan every dictionary record twice for each word a does> creates, so self time in (DEF-OCC-MATCH) grows 0.07, 0.34, 2.53% of the Zen, tender and tenderd loads (0.3, 1.2, 7.9 samples per thousand definitions): quadratic in dictionary size. Acceptance: the scan covers only the records from the patched one upward (as CLEAR-KIND, src/habu/habu2.f:520, does), or the occurrences are found without a scan; (DEF-OCC-MATCH) falls to a constant share per definition; the engine's suites and a does>-heavy load give the same dictionary; stage 3 = stage 4. Depends: none.
