---
title: Order an unbound value without a call
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:22:52.275989+01:00"
---

Problem: ORDER BY's generic key calls the plpgsql sparql.order for an unbound value too, and a spread's key writes ROW(0,...) for it (src/lib/sparql/emit-aggregate.f +ORDER-TERM, +SPREAD-KEY): in Zen corpus query 1627 the node computing the keys of 15,392 rows takes 9.9 ms where skipping the unbound ones takes 4.2. Acceptance: no call for an unbound value, no expression written twice for it, every answer's order and MIN and MAX unchanged. Depends: none.
