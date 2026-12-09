---
title: Fence a single-valued link fetch after its binder
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T22:26:53.238534+01:00"
blocks:
  - habu-read-a-predicate-d83b32ab
---

Problem: PostgreSQL estimates a link read on knowledge.quad (p = P and s or o_ref = an outer row) from quad-wide distinct counts, so at Zen schema 57 tenders-a:171, tenders-a:59, company:99, :100 and :142 start from the wrong side, 1.3 to 15 times slower than at schema 54, and nothing in a managed server corrects the estimate. A fetch (a predicate whose rows are at most twice its subjects, whose subject an earlier item binds, whose object no item outside its fence joins on and no condition tests alone, in a run with a restricted item or a bare LIMIT) written in its own CROSS JOIN LATERAL (... OFFSET 0) after the run's other items, together with the reads that join only on its object, is estimated at one row per outer row; rewritten so by hand, those five took their schema-54 plans (company:100 5.88 against 5.46 ms, company:142 4.93 against 5.29). Acceptance: compiled with ends in the keys text, the five take their schema-54 join orders; each fenced fetch's estimate is within twice its actual rows; no other corpus statement slower; answers unchanged. Depends: habu-read-a-predicate-d83b32ab. Claim: unassigned.
