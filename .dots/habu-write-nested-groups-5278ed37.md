---
title: Write nested groups and EXISTS as one level
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T23:58:44.330328+01:00"
---

Problem: PostgreSQL copies a nested sub-SELECT at every SELECT around it, so a nest of plain groups or positive EXISTS (src/lib/sparql/emit-fold.f) plans in memory that grows with the square of its depth: 112 nested groups plan in 126,333 KB. Acceptance: a positive EXISTS that is a whole FILTER conjunct of another's group, and a nested plain group, are written in the enclosing level wherever the rows stay the same; groups-nested at 112 plans within 64 MB, measured with KB-ON; no Zen corpus statement slower. Depends: none.
