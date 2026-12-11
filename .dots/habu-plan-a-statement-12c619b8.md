---
title: Plan a statement of many small levels within 64 MB
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T04:40:37.146340+01:00"
---

Problem: seven heavy families plan above 64 MB at their accepted sizes with no FROM level past 8 tables, their memory spread over 6 to 168 query levels of at most 3 tables each: exists-optional 83 591,518 KB, exists-early 72 463,174 KB, minus 101 222,585 KB, optional-joins 251 209,586 KB, alt 127 110,778 KB, last-branch 151 83,135 KB, mixed 23 72,750 KB (lane srun, master c49ae685, carl_load36 on neubau, /tmp/carl-srun). Why PostgreSQL 18 spends megabytes per small level is unknown. Acceptance: the cause is found in PostgreSQL's source and plans; each family plans within 64 MB at its accepted size, answers unchanged, no corpus statement slower. Depends: none. Claim: unassigned.
