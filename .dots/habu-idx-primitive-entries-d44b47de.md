---
title: Index primitive entries by symbol
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T09:14:25.475571+01:00"
---

Problem: PRIM-FIRST-SCAN (src/core/checker.f near :19675), 0.85% of tenderd's self instructions, runs 60,901 scans for 55,675 distinct symbols over about 125 primitive entries, almost always answering none. Measured on Zen, tender, tenderd loads, master f3f746e1 (/tmp/jb-real5/out, /tmp/jb-real5/gdb). Acceptance: primitive entries indexed by symbol when registered, so a lookup is constant; instructions fall by about that share; the loads' output and the 9351 programs unchanged; the nine suites pass. Depends: none.
