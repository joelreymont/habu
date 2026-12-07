---
title: Match computed text through its digest
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:35:37.416354+01:00"
---

Problem: a column whose store gives a `digest` f is compared through f only where the other operand is a constant or a term's value (src/lib/sparql/emit-filter.f +FIXED, CONSTANT?): `?x = LCASE("AB")` and `?x = UCASE(?y)` over Zen's o_text (digest md5, index quad_pt on md5(o_text), p) scan every row of the predicate. Acceptance: such a compare also tests f(column) = f(value), the value's SQL written once; on a Zen-shaped store its plan uses the digest's index; answers unchanged; no Zen corpus query slower; every heavy family within 1 MiB. Depends: none.
