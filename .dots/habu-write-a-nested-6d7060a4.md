---
title: Write a nested bounded text once a level
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:29:57.163769+01:00"
---

Problem: a native LCASE, UCASE or CONCAT writes its argument three times, in its size, its build and its generic call (src/lib/sparql/emit-expression.f TEXT+), and an argument with a bound of its own (a text in an IF's test, in SUBSTR, in an EXISTS group) is written whole each time, so a nest of them triples its SQL a level: on a text column, ?o = LCASE(STR(EXISTS { ... the same filter ... })) writes 788, 2134, 6211 and 18510 bytes at depths 1 to 4 and is rejected from depth 5, a query of a few hundred characters. Acceptance: each level of such a nest adds about the same number of bytes, every depth up to the parser's 256 nested groups is accepted or rejected only by the 1 MiB rule; LIKE and = on a column still read their trigram and digest indexes; answers unchanged; no Zen corpus query slower. Depends: none.
