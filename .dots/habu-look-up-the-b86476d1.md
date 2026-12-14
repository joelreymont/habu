---
title: "Look up the interpreter's word tables with the shared spelling table"
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T20:37:16.648512+01:00"
---

Problem: the interpreter's DEF-*-KEYWORDS tables (src/habu/interpreter.f near :1770-1795, e.g. DEF-P2-KEYWORDS) are scanned linearly by DEF-IN-TABLE? with DEF-KEYWORD-END, a copy of CHECKER-RESOLVE:KEYWORD-END (src/core/checker.f near :20696), while the checker's keyword lists now share one spelling-table mechanism (SPELL-TABLE-*, commit e1949fd1). Acceptance: the duplicate word is gone and the tables use the shared mechanism, if the Zen load's instructions (/tmp/jb-real6/run.sh zen) do not rise (measure DEF-IN-TABLE?'s share first; if it is negligible, only the duplicate goes); every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
