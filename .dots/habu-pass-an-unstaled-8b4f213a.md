---
title: Pass an unstaled term to the words that unstale it again
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T06:29:06.230306+01:00"
---

Problem: T-UNSTALE (src/core/checker.f) runs 8.31M times on the Zen load at 11.2 instructions, 99.9% finding no stale wrapper, and 4.52M calls (54.4%) repeat the previous argument: HIDDEN-PARAM? 1.93M, LAYOUT-PARAM? 1.23M, ROW-TERM-CELLS 0.68M, and every MUT-VIEW? call right after READ-VIEW? on the same term (233726) (profile /tmp/jb-prof29/out tun-*.tsv, master e62ba273). Acceptance: a caller that holds the unstaled term passes it to the next word that would unstale it again; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
