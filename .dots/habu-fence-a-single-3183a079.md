---
title: Fence a single-valued link fetch after its binder
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T22:26:53.238534+01:00"
---

Fence a single-valued link fetch after its binder
Problem: PostgreSQL estimates a link read on knowledge.quad (p = P and s or o_ref = an outer row) from quad-wide distinct counts, so at Zen schema 57 tenders-a:171, tenders-a:59, company:99, :100 and :142 start from the wrong side, 1.3 to 15 times slower than at schema 54. Habu fences such a fetch so it is estimated at one row per outer row (src/lib/sparql/emit-fold.f FETCHES, from the predicate's ends in the keys text), but no statement compiled with ends from Zen's counts has run on PostgreSQL. Acceptance: compiled with ends from Zen's counts, the five take their schema-54 join orders; each fenced fetch's estimate is within twice its actual rows; no other corpus statement slower; answers unchanged. Depends: Zen dot zen-estimate-a-link-2f8b8963 (Zen sends the counts). Claim: unassigned.
