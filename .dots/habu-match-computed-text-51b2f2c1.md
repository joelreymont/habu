---
title: Match computed text through its digest
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:35:37.416354+01:00"
---

Problem: a column whose store gives a `digest` f is compared through f only where the other operand is a constant or a term's value (src/lib/sparql/emit-filter.f +FIXED, CONSTANT?): `?x = LCASE("AB")` over Zen's o_text (digest md5, index quad_pt on md5(o_text), p) scans every row of the predicate. Acceptance: a lowered `=` of such a column and a computed value that reads no variable the filter sees and calls no RAND, UUID or STRUUID also tests f(column) = f(value), the value's SQL written once; on a Zen-shaped store its plan uses the digest's index; answers unchanged; other statements unchanged; no Zen corpus query slower; every compile within 1 MiB. A value that reads a variable keeps its one compare, which PostgreSQL hashes as it does `?x = ?y`. Depends: none.
