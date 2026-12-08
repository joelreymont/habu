---
title: "Write THROUGH-CTE's CTE where no earlier text is copied"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T09:14:52.790379+01:00"
blocks:
  - habu-write-a-walk-d47c8199
---

Problem: THROUGH-CTE and MATERIALIZED (src/lib/sparql/emit-table.f:850-905; callers emit-alias.f:369, emit-item.f:166, emit.f:400) write a WITH inside a derived table around r, two levels deeper per use, so PostgreSQL copies the earlier text once more per use, as WRAP did for walks. Acceptance: their CTEs go where a walk's do; planner memory of a statement with k uses grows additively in k; answers unchanged. Depends: habu-write-a-walk-d47c8199.
