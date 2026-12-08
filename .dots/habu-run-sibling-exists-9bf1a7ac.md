---
title: "Run a level's surplus tables in fenced runs"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T15:01:08.589542+01:00"
---

Problem: PostgreSQL plans one FROM level in memory that grows with the square of its tables: a 254-pattern star plans in 3.1 GB at window 8, 113 columns in 960 MB, where side-by-side fenced runs take 11 to 63 MB with equal rows (/tmp/carl-hxruns/results-table.txt). Acceptance: a level keeps its first 8 tables and the rest go in side-by-side runs of 4, in the form that keeps the rows and is not slower than the whole level; a statement with no level past 8 tables is unchanged; exists-siblings, minus-filters, exists-filters, shared-optionals, opt-nested-spread, met-again-guarded and a 169-triple star compile at master's sizes and plan within 64 MB, measured with KB-ON; no Zen corpus statement slower. Depends: none.
