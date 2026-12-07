---
title: "Order a union's numbers natively"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:26:59.173043+01:00"
---

Problem: a union column that is native or constant in every branch but unbound in one becomes a term (src/lib/sparql/emit-table.f +KNOWN-FORM), so ORDER BY calls the plpgsql sparql.order twice a row for it. Acceptance: such a column keeps its native kind with NULL for unbound and orders without sparql.order where every branch is of one kind; answers and order unchanged. Depends: none.
