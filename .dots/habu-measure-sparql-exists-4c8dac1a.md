---
title: Measure SPARQL EXISTS and nested-group unions
status: open
priority: 2
issue-type: task
blocks:
  - habu-plan-a-sparql-6070f476
  - habu-join-a-sparql-5a2ec26f
created-at: "2026-11-30T12:03:41.385806+01:00"
---

Problem: an EXISTS body, and possibly a nested group or MINUS that becomes a derived table, writes its unions as uncorrelated derived tables, the shape that made an OPTIONAL rescan per row. Acceptance: sapd's query's EXISTS, NOT EXISTS, nested-group and MINUS variants plan by index probes or a hash on live data with Zen's `rows`, well under 1 s, answers unchanged. Depends: 6070f476, 5a2ec26f.
