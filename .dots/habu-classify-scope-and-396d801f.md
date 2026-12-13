---
title: Classify scope and block tokens by table
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T09:35:29.068116+01:00"
---

Problem: STR:=CI is 0.97% of tenderd's self instructions in chains of case-folded compares per token: RETIRED-TOK? (src/core/checker.f near :25490) and BLOCK-OPENER?/BLOCK-CLOSER? (src/lib/source-syntax.f:39,49). Measured on the Zen, tender, tenderd loads, master f3f746e1 (/tmp/jb-real5/out, /tmp/jb-real5/gdb). Acceptance: one lookup per token, as the body-token classification already does; instructions fall by about that share; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
