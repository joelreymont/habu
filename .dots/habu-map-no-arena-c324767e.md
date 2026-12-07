---
title: Map no arena bytes that hold nothing
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T08:43:26.101918+01:00"
---

Problem: src/lib/arena.f maps bytes no allocation holds. A request of ALONE-FROM or more that does not fit the newest chunk is mapped alone in whole 16 KiB granules (BUMP :226, ALONE :208: 17,992 bytes map 32,768) while the chunk keeps its room; a smaller one abandons the chunk's tail (GROW :195); a grown block below the top leaves its old bytes until a CUT (SELF-RESIZE :495); a CUT keeps a given-back chunk mapped (CUT-NEWEST :331). At the peaks of the 13 near-limit SPARQL compiles in /tmp/carl-msr/an5.txt these hold 335,672 (old blocks), 327,680 (kept chunks), 148,392 (tails) and 138,776 (rounding) of 11,468,800 mapped bytes, and a compile holding fewer bytes can map more: 16-byte parse nodes raise 8 emit-test heavy peaks, the statement region 3 (/tmp/carl-nd/rca, /tmp/carl-sr/rca). Acceptance: summed over those 13 compiles, the four kinds hold under half of 950,520 bytes; no emit-test heavy family's peak rises against master; arena-test passes; a cold and a warm Habu build are equal. Depends: none.
