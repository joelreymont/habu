---
title: "Count a pattern's colours as PostgreSQL does"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T14:46:38.126453+01:00"
---

Problem: under flag i, regex_operand's colour pass (src/lib/sparql/runtime.sql) counts a case-parted character whose cases no other atom parts (ſ, K, ς, ǅ alone or in a run of its own set) as 2 colours where PostgreSQL makes 1, so its arcs are 1 above PostgreSQL's in 57 of the 540 case-component patterns (/home/joel/carl-briefs/zen-load/rgc10-handoff.md section 2, rgc10-scratch/out/step2-table.tsv) and a pattern at the arc bound is rejected that PostgreSQL compiles within it. Acceptance: those 57 count PostgreSQL's arcs; no pattern counts below PostgreSQL; the 1119 cases and the random seeds keep their verdicts or newly accept only what PostgreSQL compiles within the bound. Depends: none.
