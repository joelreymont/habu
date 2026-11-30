---
title: Measure SPARQL EXISTS and nested-group unions
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T12:03:41.385806+01:00"
---

Problem: an EXISTS body, and possibly a nested group or MINUS that becomes a derived table, writes its unions as uncorrelated derived tables, the shape that made an OPTIONAL rescan per row. Acceptance: each shape's plan and time measured on live data against the form with the meet inside each branch; where that form wins, the compiler writes it. Depends: none.
