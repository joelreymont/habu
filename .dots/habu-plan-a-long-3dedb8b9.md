---
title: Plan a long IN list within the planner budget
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T15:01:08.486850+01:00"
---

Problem: a typed digest IN of 8,166 members (master's largest accepted, m.peaks base41 line 281) plans in 126,941 KB, past the 64 MB budget the level count keeps; planning grows with the list's members, which no level counts. Acceptance: the cause found (what PostgreSQL builds per member of d(k) IN (d(c), ...), emit-filter.f) and the statement written so the largest accepted list plans within 64 MB, measured with KB-ON (sparql-test.f). Depends: none.
