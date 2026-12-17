---
title: Mint a type variable in fewer instructions
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T02:18:46.480544+01:00"
---

Problem: TV-MINT (src/core/checker.f) runs 1.80M times on the Zen load at 74 instructions each (133M, 0.93%, master 74ffea22, /tmp/jb-prof27/out), writing a fresh variable's cells across the type-variable planes; no earlier call answers it. Acceptance: minting writes only the planes whose fresh value is not what a zero page or the last reset already holds, so a mint costs a fraction of today's; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
