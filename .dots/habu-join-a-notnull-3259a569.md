---
title: Speed Tender's whole-project Zen query
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T20:46:43.808877+01:00"
---

Problem: the query Tender's main branch sends Zen for a whole project (3,904 characters, Zen corpus tender-now.jsonl line 2) reads 104,840 rows of the knowledge schema where a same-answer form written by hand reads 96,822: its conditions sub-select bitmap-scans all 9,068 zen:when rows (a hash join PostgreSQL estimates at 2 rows, 1,054 actual) where reading the 1,054 the price facts name would do. Acceptance: the cause of that gap is corrected where it is made, not fenced; the query's answer unchanged; it reads no more rows than the hand form and costs at most its backend user-mode instructions plus a tenth; no Zen corpus query slower. Depends: none.
