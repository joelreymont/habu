---
title: Fence no OPTIONAL PostgreSQL plans apart
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T06:03:19.429892+01:00"
---

Problem: d5feadfa keeps only sub-SELECT OPTIONALs (grouped, distinct, sorted, sliced; ITEM-SUBQUERY, emit-fold.f FENCED-OPTIONAL?) out of a fence. PostgreSQL also plans apart an OPTIONAL whose table is a union with WHERE arms (prepjointree.c is_safe_append_member), a VALUES list, a walk's CTE read or a hoisted CTE read; inside a fence's CROSS JOIN LATERAL such a table may run again for each outer row, as the grouped one did (Tender's whole-project query, 1 s to past 60 s). Acceptance: for each form, an OPTIONAL past WIDEST-WINDOW reads (xs.sh exact counts, uf10) no more rows fenced than joined at its level, or it joins its level; answers equal. Depends: none.
