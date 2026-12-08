---
title: "Cast a spread's number columns alike"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T01:21:29.940826+01:00"
blocks:
  - habu-meet-a-native-3d336ace
---

Problem: a union's spread writes a number shape's value and key columns uncast (src/lib/sparql/emit-table.f), so where two branches give them different types PostgreSQL cannot flatten the UNION ALL into an append and plans it as a subquery. Found by reading, not reproduced. Acceptance: a union whose branches bind a number from columns of different types plans as a flat append, or the dot closes with the plan that shows it does already. Depends: 3d336ace.
