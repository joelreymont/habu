---
title: Run a plain-group EXISTS nest as fast as its sub-SELECT form
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T02:01:48.414333+01:00"
---

Problem: a NOT EXISTS nest written as plain groups (test/sparql/corpus/nsp4.rq, nsp6, nsp8) costs more than the same nest written as sub-SELECTs (NS-4/6/8): each level fences its union twice, by JOIN-LATERAL's FENCED (src/lib/sparql/emit-table.f:1516) because UNION-SQL (src/lib/sparql/emit-union.f:1556) sees a kept EXISTS level, and by +EXISTS-CALL's OFFSET 0 (src/lib/sparql/emit-fold.f:5251), and meets the union inside its arms, where the sub-SELECT form writes only the second fence and meets the union outside. Taking every NOT EXISTS level as joined, not kept, gives nsp NS's form, but NFC-2, NFC-3, NFC-4, NMX-6, V2-2 and V6-2 then read many times more rows: they need the meet inside the arms. This blocks commit uurmyqrw (Splice a sub-SELECT that only hides variables), which turns NS into the plain form. Acceptance: nsp4..8 cost no more backend instructions than NS-4..8 with equal rows; a level writes at most one fence; no corpus statement reads more rows or answers differently. Depends: none.
