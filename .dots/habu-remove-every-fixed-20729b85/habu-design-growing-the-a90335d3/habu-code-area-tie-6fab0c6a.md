---
title: "Code area: tie no data offset to the region size"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-23T10:32:51.720799+01:00"
closed-at: "2026-12-23T10:36:48.833050+01:00"
---

Problem: src/habu/layout.f:1331 XTCELL-N-CELL is USE-BAND-END + REGION/16, a saved DATA offset ($239CA0) read by the linker, link-copy, address-cells, data-claims, habu2 and the Wasm module linker, so the region's size moves the table; src/core/checker.f:22312 CODE-SPACE:RESERVE repeats layout.f:78's $4000. Census /tmp/jerry-bugs/census-code-area-out.md. Acceptance: XTCELL-N-CELL keeps $239CA0 without REGION; the checker's ceiling reads layout's one fact; the layout edit alone changes no engine byte but the build's identity (its note and source digests), and CODE-SPACE:CEILING, CODE-CEILING and XTCELL-N-CELL answer master's values at run time. Depends: none. Claim: unassigned.
