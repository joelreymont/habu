---
title: Read two OPTIONAL columns in one join
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:26:59.211124+01:00"
---

Problem: two OPTIONALs that read different columns of one node row write two joins on that row (src/lib/sparql/emit-fold.f ROW-OPTIONAL reuses only a row already kept, and OPTIONAL-STEP keeps none), so Zen corpus query 1627 reads a node's label and key by two hash joins. Acceptance: they read one LEFT JOIN of the row, each column under its own test; answers unchanged. Depends: none.
