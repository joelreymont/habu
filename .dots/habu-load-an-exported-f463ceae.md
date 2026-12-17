---
title: Load an exported variable inline in tier 0
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T01:31:34.896517+01:00"
---

Problem: a variable a package reaches through EXPORT (e.g. TFM-EPOCH and the C2-*-FAM variables in src/core/type-family.f) compiles in tier 0 to a call, about 4 instructions plus stack spills, where a same-file variable loads inline; in TFAM-CONCRETE-LINEAR? that is about 11 of its 28 instructions (master 77dfc587+), and the checker reaches many variables through EXPORT. Acceptance: an EXPORT alias of a variable compiles as the variable itself does (inline address), on every target; the 9351 programs identical; stage 3 = stage 4; the Zen load's instructions lower. Depends: none.
