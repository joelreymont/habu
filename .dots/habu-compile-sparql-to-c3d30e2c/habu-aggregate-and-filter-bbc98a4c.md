---
title: Filter SPARQL natively at scale
status: closed
priority: 2
issue-type: task
created-at: "2026-11-26T18:43:18.857485+01:00"
closed-at: "2026-11-29T13:30:30.781989+01:00"
---

Problem: a FILTER comparison of dates or instants is a generic call on jsonb terms (src/lib/sparql/emit-expression.f: sparql.equal, sparql.relation, sparql.in), so no index serves it; Kai asks for date ranges over its largest kinds (~/Work/kai/docs/model.md:893). Zen stores a date as a range of year, month or day precision, so a shape names the SQL function giving a value's day, NULL for a year or month, in the member `day` (Joel 2026-11-29). Acceptance: a date range filter keeping 1% of 5,000,000 rows of a typed column answers within twice the native SQL's time and memory, answers unchanged, and a test per lowered operator on dates and instants compares its answers with the generic call's. Depends: none.
