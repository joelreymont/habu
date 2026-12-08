---
title: Compare a constant without converting it at plan time
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T00:57:17.995707+01:00"
---

Problem: src/lib/sparql/emit-triple.f +CONSTANT and +COLUMN-DIGEST, and emit-filter.f +HELD-TERM, +FIXED-IN, +NOT-IN, +PAIR-MATCH and emit-table.f's in(c), write a constant compared with a native column as col = <in-function>($n), which PostgreSQL converts while planning each statement. For a boolean, plain string or canonical integer shape the in-function is the type's input of the literal's text, which KEEPS? (emit-filter.f) already tells apart at compile time; typed, three corpus statements planned 0.02-0.07 ms faster of 1.1-3.8 ms with plans and answers equal. Acceptance: at each of those sites a constant of those shapes that KEEPS? holds is written col = $k::type with $k the literal's text, an integer only up to numeric's 131,072 digits; a non-canonical constant (`1`^^xsd:boolean, `05`) still matches nothing; answers and rejections unchanged; corpus planning time no higher. Depends: none.
