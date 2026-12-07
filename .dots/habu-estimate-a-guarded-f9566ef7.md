---
title: Estimate a guarded column by its own rows
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:52:16.999857+01:00"
blocks:
  - habu-write-a-guarded-37000839
---

Problem: over Zen's store with rdf:object served from one source, the seed of zq-tender.jsonl line 1263 is estimated at 423 rows for 22, since the distinct count comes from o_ref over the whole table, not the rows the guard keeps; a guarded entry's variable has no key; and a spread narrowed only by FILTER(isIRI(?o)) keeps both CASEs. Acceptance: the estimate is within a factor of three, or the cause is shown to be outside the statement and goes to its owner; a guarded IRI entry joins by its key; the narrowed spread writes one column. Depends: 37000839.
