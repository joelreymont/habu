---
title: "Carry a row cell's resolved types through the pair stack"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T03:49:51.518615+01:00"
---

Problem: U-ROW (src/core/checker.f) resolves both cell types, then U-ROW-DESCEND pushes the raw P>TYPEs as a pair and U-DRAIN pops it at once and U-TYPE resolves them again: about 497K of U-TYPE's 578K repeated resolutions on the Zen load (master 7a096a0d+, change pwmkxtkzkvyl's measurement). Acceptance: a pair U-ROW-DESCEND makes is unified on the types U-ROW resolved, either by calling U-TYPE directly when the pair is not deferred or by carrying resolved types on the pair stack; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
