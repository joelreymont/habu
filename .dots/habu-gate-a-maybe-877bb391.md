---
title: Gate a maybe value met inside a union arm
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T10:23:25.858545+01:00"
---

Problem: a value an OPTIONAL binds, passed into a nested EXISTS, meets a union arm's column as (x IS NULL OR u.s = x), which PostgreSQL never uses as an Index Cond, so each level's subquery scans the arm's whole table once per outer row: src/lib/sparql/emit-binding.f's header gates such meetings in a triple's FROM item, an OPTIONAL's derived table and an EXISTS, but 'A meeting in an ON, an arm or a derived table stays as it is'. Form OV (/home/joel/carl-briefs/zen-load/forms/OV-2.rq and OV-8.rq; uf3-report.txt in that directory) on a 6000-node graph reads 9.43M, 28.37M, 57.17M and 94.73M rows at nesting 2, 4, 6 and 8. Acceptance: OV's rows read grow linearly with nesting, an arm meeting a maybe value reads by index where the value is bound, and statements without such a meeting are unchanged. Depends: none. Claim: unassigned.
