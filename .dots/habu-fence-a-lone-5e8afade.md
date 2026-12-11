---
title: Run a plain-group EXISTS nest as fast as its sub-SELECT form
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T02:01:48.414333+01:00"
---

Problem: a NOT EXISTS nest written as plain groups (test/sparql/corpus/nsp4.rq, nsp6, nsp8) runs about 10% slower than the same nest written as sub-SELECTs (master's NS-4/6/8): each level's union is fenced by JOIN-LATERAL (src/lib/sparql/emit-table.f:1474-1476, FENCED :1445) because the level has a qual of its own, and a lone union is fenced again by +EXISTS-CALL (emit-fold.f:5078), while the sub-SELECT form writes every level's union unfenced with the nested NOT EXISTS beside it. On uf10, minimum of 12 runs, NS-8: 795 ms as sub-SELECTs, 875 ms as plain groups, 855 ms with only the inner duplicate fence removed; rows and buffers equal (/home/joel/carl-briefs/zen-load/fence1-report.txt). Deciding the inner fence in the union writer alone needs a flag set in EXISTS+ and tested in UNION-SQL. This blocks commit uurmyqrw (Splice a sub-SELECT that only hides variables), which turns NS into the plain form. Acceptance: NS-4..8 written as plain groups run no slower than master's sub-SELECT form with equal rows; a level writes at most one fence; no corpus statement reads more rows or answers differently. Depends: none. Claim: unassigned.
