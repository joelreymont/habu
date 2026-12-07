---
title: Draw a volatile EXISTS once per solution
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:52:16.915257+01:00"
blocks:
  - habu-test-a-volatile-d891e868
---

Problem: an EXISTS whose group reads nothing of the enclosing solution is an uncorrelated sub-select, which PostgreSQL runs once per statement, so a RAND, UUID or STRUUID in its FILTER, and by reading in its BIND, draws once for all solutions instead of once for each. Acceptance: over many solutions such an EXISTS keeps some and drops others, as one that reads the solution does; statements without a volatile call unchanged; held by a test. Depends: d891e868.
