---
title: Meet a digest column per row through its digest
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T02:52:38.951406+01:00"
---

Problem: an EXISTS, OPTIONAL or walk step that meets a digest column per outer row compares it bare where both sides are native of one shape (src/lib/sparql/emit-binding.f SAME-SQL plain case); the store's index is on f(column) (store.f 117-122), so no index serves that meet, the column counts as unindexed and the meet is joined whole, read in full whatever the outer rows. Zen declares digest md5 on key columns and knowledge.sparql_floor on number ids (zen sql/sparql.sql ~1652). Acceptance: a meet of a digest column against a value the outer row gives compares f(column) with f(value) in both the plain and native cases, and such a column counts as index-served there; a test shows an OPTIONAL over a digest slot gated by its index, failing without the change; the corpus criterion. Depends: none. Claim: unassigned.
