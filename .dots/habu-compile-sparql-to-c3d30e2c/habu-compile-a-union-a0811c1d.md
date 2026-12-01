---
title: Shrink what a SPARQL union branch makes
status: closed
priority: 2
issue-type: task
created-at: "2026-11-29T17:31:57.753745+01:00"
closed-at: "2026-12-01T09:04:34.359384+01:00"
---

Problem: `SELECT * WHERE{?s?p?o}` over emit-test's 400 sources of one table peaks at 655,360 B, 327,680 B of it the branches src/lib/sparql/emit.f BRANCHES builds: about 760 B of records per branch for about 71 B of text. UNION-TABLE reads every branch while it writes the union, so they cannot end sooner; the records are sized for the general case: five 64 B rels whose with, first, last, copies and digest stay empty (one holds a WHERE that stays empty), three 80 B bindings whose term, spread, key and alias the union never reads, and a 72 B relation of whose nine fields a branch uses three. Acceptance: that peak falls by what a branch makes; statements unchanged. Depends: none.
