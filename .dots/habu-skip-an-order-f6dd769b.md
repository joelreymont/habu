---
title: Skip an ORDER BY key a FILTER fixes
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:42:35.532739+01:00"
---

Problem: an ordered document whose FILTER fixes one ORDER BY key to a constant sorts twice: PostgreSQL drops the constant key from the slice's sort and cannot tell, above the derived table, that the rows are in the order string_agg states. Acceptance: a key the query's FILTERs fix to one term is not written as a sort key, as a constant key is not, and such a document sorts once. Depends: 6be5f89f lands first. Claim: unassigned.
