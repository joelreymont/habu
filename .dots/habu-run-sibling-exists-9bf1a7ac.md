---
title: "Run a level's surplus tables in fenced runs"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T15:01:08.589542+01:00"
---

Problem: PostgreSQL plans one FROM level in memory that grows with the square of its tables: a 254-pattern star plans in 3.1 GB at window 8, 113 columns in 960 MB, where side-by-side fenced runs take 11 to 63 MB with equal rows (/tmp/carl-hxruns/results-table.txt). Side-by-side runs are not enough alone: exists-filters 169 already writes runs of 4 and plans in 113,487 KB, its level 8 reads and 41 runs (lane srun, /tmp/carl-srun); 13 families plan above 64 MB with one level past 8 members (star 169 149,624 KB, exists 169 346,942 KB, exists-filtered 169 729,730 KB, exists-sole 69 734,921 KB, exists-optional-filter 72, own-optionals 126, shared-optionals 168, opt-nested-bind 80, opt-nested-spread 48, opt-sibling 120, const 84, listed 46). Acceptance: no FROM level holds more than 8 members (tables, derived tables or runs), in the form that keeps the rows and is not slower than the whole level; a statement with no level past 8 tables is unchanged; minus-filters, exists-filters, shared-optionals, opt-nested-spread, met-again-guarded and a 169-triple star compile at master's sizes and plan within 64 MB, measured with KB-ON; no Zen corpus statement slower. Depends: none.
