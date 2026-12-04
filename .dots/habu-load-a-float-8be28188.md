---
title: Load a float literal with fmov or a literal load
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T13:35:55.930539+01:00"
---

Problem: t0-arm64.f LIT (:315-320) builds every float literal in x16 and moves it across with fmov d,x16; in Maki's Horner bench (/tmp/tim-van/fgap/bench.f) that costs 166 of 466 ms against C's 144 (Maki lane/fgap-report.md cause 3, measured by asm variants; fmov #imm plus one literal load gave 147 ms). Acceptance: a float literal that fits fmov #imm8 uses it, else a PC-relative literal load; the bench's loop dump shows no x16-to-d move; the bench result s*1000=216433333247 unchanged; Habu's suite passes. Depends: none. Claim: unassigned.
