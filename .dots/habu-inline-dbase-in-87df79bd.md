---
title: Inline dbase@ in tier 0 as data-base is
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T21:15:25.807367+01:00"
---

Problem: tier 0 inlines data-base but calls dbase@ (src/compiler/t0.f near :2469-2491), so REC>INDEX, REC-AT and XREF-ADDR>INDEX (dictionary index arithmetic called on every bind) are never copied into their callers and each costs a frame and a data-stack round trip (REC>INDEX: 12 instructions plus dbase@'s 3, master dea8612a). Acceptance: dbase@ compiles inline wherever data-base does; the 9351 programs identical; the Zen load's instructions lower; stage 3 = stage 4. Depends: none.
