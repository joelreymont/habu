---
title: Narrow by a FILTER equality
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T14:24:56.307529+01:00"
closed-at: "2026-12-02T18:58:45.830244+01:00"
---

Problem: FILTER(?v = c) only filters the joined rows, while VALUES and BIND fix the variable and narrow the search (src/lib/sparql/emit-narrow.f); on a cols object the FILTER stays a COALESCE over every object column, which no index serves. Acceptance: a top-level conjunct ?v = c or c = ?v of a group's FILTER, c a constant = finds equal to no other term, fixes ?v as BIND does, the FILTER kept; answers unchanged. Depends: none.
